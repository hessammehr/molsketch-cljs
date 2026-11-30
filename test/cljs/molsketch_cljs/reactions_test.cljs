(ns molsketch-cljs.reactions-test
  (:require [clojure.string :as str]
            [cljs.test :refer-macros [async deftest is]]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.atom-mapping :as mapping]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-groups :as native-groups]
            [molsketch-cljs.formats.cdx-reaction-chords :as chords]
            [molsketch-cljs.formats.cdx-reaction-routes :as route-witness]
            [molsketch-cljs.formats.cdx-reactions :as native-reactions]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.polygon-clip :as polygon]
            [molsketch-cljs.rdkit :as rdkit]
            [molsketch-cljs.reaction-edit :as edit]
            [molsketch-cljs.reaction-extension :as extension]
            [molsketch-cljs.reaction-geometry :as geometry]
            [molsketch-cljs.reaction-layout :as layout]
            [molsketch-cljs.reaction-smiles :as reaction-smiles]
            [molsketch-cljs.reaction-suggestions :as suggestions]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.visual-fixtures :as fixtures]
            [molsketch-cljs.util :as v]
            ["fs" :as fs]))

(deftest a-reaction-scope-includes-mechanisms-with-both-ends-in-its-roles
  (let [node #(hash-map :item [:nodes %])
        bond {:item [:bonds 6] :fraction 0.5}
        curve (arrows/set-handle {:kind :arrow :from [8 20] :to [95 20]} :bend [52 45])
        attached (fn [from to] (m/with-arrow-anchors curve (cond-> {:from from} to (assoc :to to))))
        document (-> m/blank
                     (assoc :nodes {1 {:pos [8 20]} 2 {:pos [85 20]} 3 {:pos [105 20]}
                                    4 {:pos [157 20]} 5 {:pos [198 20]}})
                     (m/connect 2 3)
                     (assoc :objects (merge {10 {:kind :arrow :from [23 20] :to [72 20]}
                                             11 {:kind :arrow :from [119 20] :to [145 20]}}
                                            {12 (attached (node 1) bond)
                                             13 (attached (node 1) (node 4))
                                             14 (attached (node 1) nil)
                                             15 (attached (node 1) (node 5))
                                             16 (attached (node 1) bond)
                                             17 curve})
                            :schemes {20 [{:id 21 :arrows [10] :reactants [[1]] :products [[2 3]]}
                                          {:id 22 :arrows [11] :reactants [[2 3]] :products [[4]]}]
                                      30 [{:id 31 :arrows [16] :reactants [[1]] :products [[2 3]]}]}))
        object-ids (fn [items] (into #{} (keep (fn [[kind id]] (when (= :objects kind) id))) items))
        draft (edit/start document #{[:objects 10]})
        copied-step (edit/copy-drawing draft :step)
        copied-route (edit/copy-drawing draft :route)]
    (is (= #{10 12} (object-ids (reactions/linked-items document 10 :step))))
    (is (= #{11} (object-ids (reactions/linked-items document 11 :step))))
    (is (= #{10 11 12 13} (object-ids (reactions/linked-items document 10 :route))))
    (is (= #{10 12} (set (keys (:objects copied-step)))))
    (is (= #{10 11 12 13} (set (keys (:objects copied-route)))))
    (is (= {:from (node 1) :to bond} (get-in copied-step [:objects 12 :anchors])))
    (is (= #{20} (set (keys (:schemes copied-route)))))
    (let [single-route (update document :schemes dissoc 30)
          route (get-in document [:schemes 20])]
      (is (= {:scheme 20 :route route :active 0 :step [(first route)]}
             (reactions/artwork-scopes single-route [:objects 12])))
      (is (= (reactions/linked-items single-route 10 :step)
             (reactions/linked-items single-route 12 :step)))
      (is (= {:scheme 20 :route route} (reactions/artwork-scopes document [:objects 13])))
      (is (= (reactions/linked-items document 10 :route) (reactions/linked-items document 13 :route)))
      (is (nil? (reactions/linked-items document 13 :step)))
      (is (= {:ambiguous? true} (reactions/artwork-scopes document [:objects 12])))
      (doseq [id [14 15 17]]
        (is (nil? (reactions/artwork-scopes document [:objects id])))))))

(deftest select-a-reaction-from-its-participants-and-conditions
  (let [first-step {:id 21 :reactants [[1 2]] :products [[3]] :arrows [10]
                    :above [{:object 12} {:object 13}] :manual-map [[2 9]]}
        next-step {:id 22 :reactants [[3]] :products [[4]] :arrows [11] :pluses [14]
                   :below [{:object 13} {:atoms [5 6]}]}
        route [first-step next-step]
        document (assoc m/blank :schemes {20 route}
                        :bonds {7 {:nodes #{1 2}} 8 {:nodes #{5 6}}}
                        :objects {10 {:kind :arrow} 11 {:kind :arrow}
                                  12 {:kind :text} 13 {:kind :text} 14 {:kind :plus}})
        scopes #(reactions/artwork-scopes document %)]
    (doseq [item [[:objects 10] [:bonds 7] [:nodes 1] [:objects 12]]]
      (is (= {:scheme 20 :route route :active 0 :step [first-step]} (scopes item))))
    (doseq [item [[:objects 11] [:nodes 4] [:bonds 8] [:objects 14]]]
      (is (= {:scheme 20 :route route :active 1 :step [next-step]} (scopes item)))
      (let [state (editor/create document)
            opened (editor/begin-linked-reaction state item)]
        (is (identical? (:history state) (:history opened)))
        (is (= {:scheme 20 :steps route :active 1 :role :reactants}
               (select-keys (:reaction-edit opened) [:scheme :steps :active :role])))))
    (is (= {:scheme 20 :route route} (scopes [:nodes 3]) (scopes [:objects 13])))
    (is (nil? (scopes [:nodes 9])))
    (is (nil? (reactions/linked-items document 12 :route)))
    (let [two-routes (assoc-in document [:schemes 25]
                               [{:id 26 :reactants [[3]] :products [[17]] :arrows [18] :below [{:object 12}]}])
          state (assoc (editor/create two-routes) :selection #{[:objects 10]})]
      (doseq [item [[:nodes 3] [:objects 12]]]
        (is (= {:ambiguous? true} (reactions/artwork-scopes two-routes item)))
        (let [result (editor/select-reaction-artwork state item :route false)
              opened (editor/begin-linked-reaction state item)]
          (is (= (:selection state) (:selection result)))
          (is (str/includes? (:message result) "several routes"))
          (is (nil? (:reaction-edit opened)))
          (is (str/includes? (:message opened) "several routes")))))))

(deftest formatting-selected-arrows-checks-the-combined-ink-before-applying
  (let [document (assoc m/blank
                        :objects {10 {:kind :arrow :from [0 0] :to [55 0] :head :none
                                      :style {:line-width 0.7}}
                                  11 {:kind :arrow :from [0 1.65] :to [55 1.65] :head :none
                                      :style {:line-width 1}}
                                  12 {:kind :arrow :from [0 40] :to [55 40] :line-type :dash}}
                        :schemes {20 [{:id 21 :arrows [10]}] 30 [{:id 31 :arrows [11]}]})
        state (-> (editor/create document)
                  (assoc :selection #{[:objects 10] [:objects 11]})
                  editor/begin-selected-arrow-edit)
        width #(get-in (editor/document %) [:objects %2 :style :line-width])
        blocked (editor/preview-arrow state :line-width "2")]
    (is (= :mixed (get-in state [:arrow-edit :fields :line-width])))
    (doseq [id [10 11]]
      (let [single (editor/preview-arrow (editor/begin-arrow-edit (editor/create document) id) :line-width "2")]
        (is (= 2 (width single id)))))
    (is (= document (editor/document blocked)))
    (is (str/includes? (get-in blocked [:arrow-edit :error] "") "cross"))
    (is (= blocked (editor/apply-arrow blocked)))
    (let [allowed (editor/toggle-arrow-overlap blocked)
          applied (editor/apply-arrow allowed)]
      (is (= 2 (width applied 10) (width applied 11)))
      (is (= (:schemes document) (:schemes (editor/document applied))))
      (is (= (get-in document [:objects 12]) (get-in (editor/document applied) [:objects 12])))
      (is (= document (editor/document (editor/undo applied)))))))

(deftest a-remote-free-arrow-cannot-take-an-unchanged-recorded-reaction-step
  (let [input (fs/readFileSync "test/fixtures/native/formatted-reaction-arrows.cdx")
        document (chemdraw/read (cdx/read input))
        steps (first (vals (:schemes document)))
        objects (:objects document)
        arrows (sort-by (juxt (comp second :from val) (comp first :from val))
                         (filter #(= :arrow (:kind (val %))) objects))
        [first-arrow last-arrow unlinked] (map key arrows)]
    (is (= [[first-arrow] [last-arrow]] (mapv :arrows steps)))
    (is (= ["Heat" "H2O"] (mapv #(get-in objects [(get-in % [:above 0 :object]) :text]) steps)))
    (is (= (:products (first steps)) (:reactants (second steps))))
    (is (= [:dash :dash :solid] (map #(get-in objects [% :line-type]) [first-arrow last-arrow unlinked])))
    (is (= [1.5 1.5] (mapv #(get-in objects [% :style :line-width]) [first-arrow last-arrow])))
    (is (get-in objects [unlinked :free-reaction-arrow?]))
    (is (= 17 (count (:nodes document)) (count (:bonds document))))
    (is (some #(= :restored-reaction-routes (:kind %)) (:warnings document)))))

(deftest appearance-edits-keep-an-off-axis-molecular-condition-in-place
  (let [arrow {:kind :arrow :from [105 8] :to [148 5]
               :arc {:center [124 -29] :major [163 -15] :minor [111 10] :angle 62.1}}
        document (assoc m/blank :nodes {1 {:elem :O :pos [0 0]}}
                        :objects {2 arrow}
                        :schemes {3 [{:id 4 :arrows [2] :below [{:atoms [1]}]}]})
        styled (arrows/edit-appearance arrow (drawing/style document arrow) {:line-width 0.8 :line-type :dash})
        updated (geometry/update-arrow-appearance document 2 styled)]
    (is (= styled (get-in updated [:objects 2])))
    (is (= document (assoc-in updated [:objects 2] arrow)))))

(deftest reversing-an-arrow-clears-its-molecular-condition
  (let [arrow {:kind :arrow :from [60 90] :to [130 90]
               :style {:head-length 10 :head-center 6 :head-width 14}}
        document (assoc m/blank :nodes {1 {:elem :O :pos [70 102]}}
                        :objects {2 arrow}
                        :schemes {3 [{:id 4 :arrows [2] :below [{:atoms [1]}]}]})
        overlaps? (fn [doc arrow]
                    (let [reagent {:box (drawing/bounds doc [1] [])}]
                      (some #(drawing/ink-contact? reagent %) (drawing/arrow-paint-regions doc arrow))))
        reversed (geometry/reverse-arrow document 2)]
    (is (not (overlaps? document arrow)))
    (is (overlaps? document (arrows/reverse-direction arrow)))
    (is (not (overlaps? reversed (get-in reversed [:objects 2]))))
    (is (= (get-in document [:schemes 3 0 :below]) (get-in reversed [:schemes 3 0 :below])))
    (is (= :O (get-in reversed [:nodes 1 :elem])))))

(deftest reversing-a-route-fits-a-shared-condition-against-the-whole-step
  (let [arrow {:kind :arrow :from [60 90] :to [130 90]
               :style {:head-length 10 :head-center 6 :head-width 14}}
        companion {:kind :arrow :from [60 72] :to [130 72]}
        caption {:kind :text :text "H2O" :pos [70 101] :text-anchor "middle"}
        step {:id 9 :arrows [2 1] :below [{:object 3}]}
        document (assoc m/blank :objects {1 arrow 2 companion 3 caption} :schemes {8 [step]})
        reversed (geometry/reverse-arrows document [2 1])
        overlap (fn [doc arrow]
                  (let [ink {:box (drawing/bounds doc [] [3])}]
                    (some #(drawing/ink-contact? ink %) (drawing/arrow-paint-regions doc arrow))))
        existing (assoc-in document [:objects 2] (assoc companion :from [60 98] :to [130 98]))
        draft-base (assoc-in document [:schemes 8 0 :below] [])
        draft (edit/reverse-route {:base draft-base :scheme 8 :steps [step] :active 0})]
    (is (overlap document (arrows/reverse-direction arrow)))
    (is (not (overlap reversed (get-in reversed [:objects 1]))))
    (is (= 70 (get-in reversed [:objects 3 :pos 0])))
    (is (> (get-in reversed [:objects 3 :pos 1]) 101))
    (is (= reversed (geometry/reverse-arrows document [1 2])))
    (is (= caption (get-in (geometry/reverse-arrow document 1) [:objects 3])))
    (is (overlap existing (get-in existing [:objects 2])))
    (is (= caption (get-in (geometry/reverse-arrows existing [1 2]) [:objects 3])))
    (is (= (:objects reversed) (:objects (edit/preview-artwork draft))))
    (is (= [{:object 3}] (get-in draft [:steps 0 :below])))))

(deftest native-resave-recovers-a-shared-condition-and-its-missing-shaft
  (let [name "reversed-shared-condition.cdxml"
        input (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name) "utf8"))
        raw (fs/readFileSync (str "test/fixtures/native/" name) "utf8")
        saved (cdxml/read raw)
        moved (cdxml/read (str/replace-first raw "Tail3D=\"164.80 96 0\"" "Tail3D=\"164.80 97 0\""))
        natively-claimed (cdxml/read (str/replace-first raw "ReactionStepObjectsBelowArrow=\"51\""
                                                        "ReactionStepObjectsBelowArrow=\"51 49\""))
        steps #(vec (reaction-smiles/steps %))
        shared #(second (steps %))
        cap (fn [doc] (get-in doc [:objects (get-in (shared doc) [:below 0 :object])]))]
    (is (= 1 (count (:schemes saved))))
    (is (= [1 2] (mapv (comp count :arrows) (steps saved))))
    (is (= "H2O" (:text (cap saved))))
    (is (< (v/distance (:pos (cap input)) (:pos (cap saved))) 0.006))
    (is (= [1 1] (mapv (comp count :arrows) (steps moved))))
    (is (empty? (:below (shared moved))))
    (is (= [1 2] (mapv (comp count :arrows) (steps natively-claimed))))
    (is (empty? (:below (shared natively-claimed))))
    (is (some #(= "H2O" (get-in natively-claimed [:objects (:object %) :text])) (:below (first (steps natively-claimed)))))))

(deftest a-route-reversal-previews-each-shaft-and-preserves-linked-separators
  (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/curved-route-separators.cdxml" "utf8"))
        [scheme steps] (first (:schemes source))
        [arrow] (:arrows (first steps))
        second-shaft (m/next-id source)
        document (-> source
                     (assoc-in [:objects second-shaft]
                               (m/transform-object (get-in source [:objects arrow]) #(v/translate % [0 6])))
                     (update-in [:schemes scheme 0 :arrows] conj second-shaft))
        opened (editor/begin-reaction (assoc (editor/create document) :selection #{[:objects arrow]}))
        local (editor/change-reaction opened edit/reverse-current-step)
        other-shaft (first (:arrows (second steps)))
        first-shafts [arrow second-shaft]
        local-artwork (editor/document local)
        mixed (editor/change-reaction local edit/reverse-route)
        reversed (editor/change-reaction opened edit/reverse-route)
        restored (editor/undo reversed)
        redone (editor/redo restored)
        artwork (editor/document reversed)
        committed (editor/finish-reaction reversed true)
        original-steps (get-in document [:schemes scheme])
        reversed-steps (mapv reactions/reverse-step (rseq original-steps))
        arrow-ids (set (mapcat :arrows original-steps))
        foreign-scheme (inc second-shaft)
        claimed (assoc-in document [:schemes foreign-scheme]
                          [(assoc (first original-steps) :id (inc foreign-scheme))])
        rejected (edit/reverse-route {:base claimed :active 0 :steps original-steps})
        shared-step (update-in original-steps [1 :arrows] conj arrow)
        rejected-local (edit/reverse-current-step {:base document :scheme scheme :active 0 :steps shared-step})]
    (is (= (update original-steps 0 reactions/reverse-step) (get-in local [:reaction-edit :steps])))
    (is (= 0 (get-in local [:reaction-edit :active])))
    (is (= (:nodes document) (:nodes local-artwork)))
    (is (= (:bonds document) (:bonds local-artwork)))
    (is (= (get-in document [:objects other-shaft]) (get-in local-artwork [:objects other-shaft])))
    (doseq [id first-shafts]
      (is (= (get-in document [:objects id :to]) (get-in local-artwork [:objects id :from]))))
    (is (= #{other-shaft} (get-in mixed [:reaction-edit :reversed-arrows])))
    (is (= (get-in document [:objects arrow]) (get-in (editor/document mixed) [:objects arrow])))
    (is (= document (editor/document (editor/change-reaction local edit/reverse-current-step))))
    (is (= "An arrow in this step also belongs to another step" (:error rejected-local)))
    (is (= shared-step (:steps rejected-local)))
    (is (= reversed-steps (get-in reversed [:reaction-edit :steps])
           (get-in (editor/document committed) [:schemes scheme])))
    (is (= 1 (get-in reversed [:reaction-edit :active])))
    (is (= (:nodes document) (:nodes artwork)))
    (is (= (:bonds document) (:bonds artwork)))
    (is (= (apply dissoc (:objects document) arrow-ids) (apply dissoc (:objects artwork) arrow-ids)))
    (doseq [id arrow-ids
            :let [original (mapcat identity (curves/reverse-path (arrows/path (get-in document [:objects id]))))
                  preview (mapcat identity (arrows/path (get-in artwork [:objects id])))]]
      (is (= (count original) (count preview)))
      (is (= (first original) (first preview)))
      (is (= (last original) (last preview)))
      ;; CDXML arc controls are quantized to 16.16 points.
      (is (every? #(< % 0.00004) (map v/distance original preview))))
    (is (= document (editor/document (editor/change-reaction reversed edit/reverse-route))))
    (is (identical? (:history opened) (:history restored)))
    (is (identical? (:history opened) (:history redone)))
    (is (= document (editor/document restored)))
    (is (= artwork (editor/document redone)))
    (is (= reversed-steps (get-in redone [:reaction-edit :steps])))
    (is (= document (editor/document (editor/finish-reaction reversed false))))
    (is (= document (editor/document (editor/undo committed))))
    (is (= "An arrow in this route also belongs to a step outside it" (:error rejected)))
    (is (= claimed (edit/preview-artwork rejected)))))

(deftest native-regrouping-keeps-an-individually-reversed-step
  (let [stem "/reversed-single-step"
        xml #(cdxml/read (fs/readFileSync (str "test/fixtures/" % stem ".cdxml") "utf8"))
        browser (xml "transfer")
        native (-> (fs/readFileSync (str "test/fixtures/native" stem ".cdx")) cdx/read chemdraw/read)
        roles (fn [steps]
                (mapv #(select-keys % [:reactants :products :above :below :pluses
                                       :atom-map :manual-map :auto-map :follow-participants?]) steps))
        original (vec (reaction-smiles/steps browser))]
    (is (= 3 (count original)))
    (is (= 1 (count (:manual-map (first original)))))
    (doseq [[reopened tolerance] [[native 0.00004] [(xml "native") 0.008]]]
      (let [steps (vec (reaction-smiles/steps reopened))]
        (is (= 1 (count (:schemes reopened))))
        (is (= (roles original) (roles steps)))
        (is (= 23 (count (:bonds reopened))))
        (doseq [[before after] (map vector original steps)
                [a b] (map vector (:arrows before) (:arrows after))
                end [:from :to]]
          (is (< (v/distance (get-in browser [:objects a end]) (get-in reopened [:objects b end]))
                 tolerance)))
        (doseq [[id {:keys [pos]}] (:nodes browser)]
          (is (< (v/distance pos (get-in reopened [:nodes id :pos])) tolerance)))
        (doseq [[id {:keys [kind text pos]}] (:objects browser) :when (= :text kind)]
          (is (= text (get-in reopened [:objects id :text])))
          (is (< (v/distance pos (get-in reopened [:objects id :pos])) tolerance)))))))

(deftest participant-extents-update-when-cip-labels-become-available
  (let [document (assoc m/blank :nodes {1 {:pos [20 20]} 2 {:pos [40 20]}})
        document (m/connect document 1 2)
        runtime (atom nil)]
    (with-redefs [rdkit/loaded (fn [] @runtime)
                  drawing/cip-label-layouts (fn [_]
                                              (when @runtime
                                                {[:nodes 1] {:box [[11 25] [24 31]]}}))]
      (is (= [20 20 40 20] (get (geometry/participant-boxes document) #{1 2})))
      (reset! runtime (js-obj))
      (is (= [11 20 40 31] (get (geometry/participant-boxes document) #{1 2}))))))

(defn connected [document start edges]
  (update document :bonds into (map-indexed (fn [i [a b order]] [(+ start i) {:nodes #{a b} :order (or order 1)}]) edges)))

(deftest moving-a-branch-between-participants-keeps-roles-with-their-residue
  (let [post-transfer (-> m/blank
                          (assoc :nodes (into {} (map (fn [id] [id {:pos [id 0]}]) (range 1 8)))
                                 :objects {20 {:kind :arrow} 21 {:kind :arrow} 22 {:kind :arrow}
                                           23 {:kind :text :text "Heat"}})
                          (connected 10 [[1 2] [4 5] [4 3] [6 7]])
                          (assoc :schemes
                                 {30 [{:id 31 :arrows [20] :reactants [[1 2 3] [4 5]] :products [[6 7]]
                                       :atom-map [[3 7]] :manual-map [[3 7]]}
                                      {:id 32 :arrows [21] :reactants [[4 5]] :products [[6 7]]
                                       :above [{:atoms [1 2 3]} {:object 23}]}
                                      {:id 33 :arrows [22] :reactants [[1 2 3]] :products [[4 5]]
                                       :atom-map [[3 4] [2 5]] :manual-map [[3 4]] :auto-map [[2 5]]}]}))
        {:keys [document removed-maps?]} (reactions/reconcile-branch-transfer post-transfer 1 #{3})
        [same-side reagent across] (get-in document [:schemes 30])]
    (is removed-maps?)
    (is (= [[1 2] [3 4 5]] (:reactants same-side)))
    (is (= [[3 7]] (:manual-map same-side)))
    (is (= [[3 4 5]] (:reactants reagent)))
    (is (= [{:atoms [1 2]} {:object 23}] (:above reagent)))
    (is (= [[1 2]] (:reactants across)))
    (is (= [[3 4 5]] (:products across)))
    (is (= [[2 5]] (:atom-map across) (:auto-map across)))
    (is (empty? (:manual-map across)))))

(deftest mapped-bond-review-compares-only-this-steps-unambiguous-pairs
  (let [drawing (-> m/blank
                    (connected 10 [[1 2] [2 3] [1 7]])
                    (connected 20 [[4 5 2] [4 6]]))
        step {:reactants [[1 2 3 7]] :products [[4 5 6]] :atom-map [[1 4] [2 5] [3 6]]}
        result (reactions/bond-changes drawing step {})
        reverse (reactions/bond-changes drawing (reactions/reverse-step step) {})
        query (assoc-in drawing [:bonds 10 :query-order] :any)
        unchecked (reactions/bond-changes query step {})
        marked (assoc-in drawing [:bonds 10 :reaction-center] :unchanged)
        ambiguous (reactions/bond-changes drawing (update step :atom-map conj [2 6]) {})]
    (is (= {:compared 3 :unchecked 0
            :changes [{:kind :order-changed :bonds [10 20]} {:kind :formed :bonds [21]} {:kind :broken :bonds [11]}]}
           result))
    (is (= #{[:formed [11]] [:broken [21]] [:order-changed [20 10]]}
           (into #{} (map (juxt :kind :bonds)) (:changes reverse))))
    (is (= {:compared 3 :unchecked 1 :changes [{:kind :formed :bonds [21]} {:kind :broken :bonds [11]}]} unchecked))
    (is (= {11 :made-or-broken 20 :order-changed 21 :made-or-broken}
           (edit/reviewed-centres {:base marked :bond-review {:results {0 result}}})))
    (is (= {11 :made-or-broken 20 :made-or-changed 21 :made-or-broken}
           (edit/reviewed-centres {:base marked :bond-review {:results {0 result
                                                                       1 {:changes [{:kind :broken :bonds [20]}]}}}})))
    (is (zero? (:compared ambiguous)))))

(deftest bond-review-invalidates-only-when-its-steps-change
  (let [step {:atom-map [[1 2] [3 4]]}
        draft {:steps [step (reactions/reverse-step step)] :active 0}
        single (assoc draft :bond-review {:scope :step :results {0 {:changes []}}})
        scheme (assoc-in single [:bond-review :scope] :scheme)
        edit-other #(update-in % [:steps 1 :atom-map] pop)]
    (is (= (:bond-review single) (:bond-review (edit/change single edit-other))))
    (is (nil? (:bond-review (edit/change scheme edit-other))))
    (is (nil? (:bond-review (edit/change single edit/choose-step 1))))
    (is (= (:bond-review scheme) (:bond-review (edit/change scheme edit/choose-step 1))))))

(deftest bond-review-ignores-equivalent-kekule-placements
  (async done
    (let [nodes (into {} (for [i (range 12) :let [[x y] (v/rotate-degrees [14.4 0] (* 60 (mod i 6)))]]
                           [(inc i) {:elem :C :pos [(+ x (if (< i 6) 30 120)) (+ y 30)]}]))
          cycle (fn [ids order]
                  (map (fn [i [a b]] [a b (if (even? i) order (- 3 order))])
                       (range) (partition 2 1 (conj ids (first ids)))))
          a [1 2 3 4 5 6] b [7 8 9 10 11 12]
          drawing (-> (assoc m/blank :nodes nodes) (connected 13 (cycle a 1)) (connected 19 (cycle b 2)))
          step {:reactants [a] :products [b] :atom-map (mapv vector a b)}]
      (is (= 6 (count (:changes (reactions/bond-changes drawing step {})))))
      (-> (chemistry/reaction-bond-changes-for-steps drawing [step (reactions/reverse-step step)])
          (.then #(is (= (repeat 2 {:changes [] :unchecked 0 :compared 6}) (array-seq %))))
          (.catch (fn [error] (is false (str error))))
          (.finally done)))))

(deftest reaction-link-fits-painted-heads-dashes-and-equilibrium-shafts
  (let [boxes {#{1} [0 0 0 0] #{2} [100 0 100 0]}
        arrow {:kind :arrow :from [0 0] :to [100 0]}
        dashed (assoc arrow :line-type :dash)
        equilibrium (assoc arrow :arrow-type :equilibrium)
        fit #(geometry/arrow-between %1 boxes #{1} #{2} %2)
        fitted (:arrow (fit m/blank dashed))
        style (drawing/style m/blank arrow)
        {:keys [head-length head-width]} (arrows/head-style style)
        [tip] (:to (:arrow (fit m/blank arrow)))
        spacing (:hash-spacing style)
        [x y] (-> (arrows/ink-paths fitted style) first :path ffirst)
        equilibrium-y (-> (fit m/blank equilibrium) :arrow (arrows/layout style) :shafts first :path ffirst second)
        graphic (fn [x y]
                  (assoc (shapes/from-corners :rectangle [(- x 0.12) (- y 0.12)] [(+ x 0.12) (+ y 0.12)])
                         :filled? true))
        dash (assoc-in m/blank [:objects 3] (graphic (- x (* 0.5 spacing)) y))
        gap (assoc-in m/blank [:objects 3] (graphic (- x (* 1.5 spacing)) y))
        wing (assoc-in m/blank [:objects 3] (graphic (- tip (* 0.85 head-length)) (* 0.45 head-width)))
        shaft (assoc-in m/blank [:objects 3] (graphic 50 equilibrium-y))
        chord (assoc-in m/blank [:objects 3] (graphic 50 0))]
    (is (= #{3} (:artwork (fit wing arrow))))
    (is (= #{3} (:artwork (fit dash dashed))))
    (is (= fitted (:arrow (fit gap dashed))))
    (is (= fitted (:arrow (fit (assoc-in dash [:objects 3 :layer] -1) dashed))))
    (is (= #{3} (:artwork (fit shaft equilibrium))))
    (is (= (:arrow (fit m/blank equilibrium)) (:arrow (fit chord equilibrium))))))

(deftest directly-linked-arrow-clears-visible-labels-and-keeps-its-axis
  (let [document (assoc m/blank :nodes {1 {:pos [20 30] :elem :N :charge 1 :isotope 15}
                                       2 {:pos [120 75] :elem :Cl}})
        source #{1} product #{2}
        boxes (geometry/participant-boxes document)
        arrow {:kind :arrow :from [20 30] :to [120 75] :arrow-type :equilibrium}
        link (geometry/arrow-between document boxes source product arrow)
        reverse (geometry/arrow-between document boxes product source
                                        (assoc arrow :from (:to arrow) :to (:from arrow)))
        head (:to (:arrow link)) tail (:from (:arrow link))
        near? (fn [a b] (< (v/distance a b) 1e-8))]
    (is (some? (:arrow link)))
    (is (= :equilibrium (get-in link [:arrow :arrow-type])))
    (is (> (first tail) (+ (nth (boxes source) 2) 7)))
    (is (< (first head) (- (first (boxes product)) 7)))
    (is (near? (v/normalize (v/displacement tail head) 1) (v/normalize [100 45] 1)))
    (is (near? tail (get-in reverse [:arrow :to])))
    (is (near? head (get-in reverse [:arrow :from])))
    (let [packed (assoc-in document [:nodes 2 :pos] [48 30])
          failed (geometry/arrow-between packed (geometry/participant-boxes packed) source product
                                         (assoc arrow :to [48 30]))]
      (is (= "Leave more space between the molecules" (:error failed)))
      (is (nil? (:arrow failed))))))

(deftest a-short-link-keeps-both-ends-clear-and-still-rejects-an-obstruction
  (let [source #{1} product #{2}
        boxes {source [10 25 20 35] product [39 25 49 35]}
        arrow {:kind :arrow :from [15 30] :to [44 30]}
        forward (:arrow (geometry/arrow-between m/blank boxes source product arrow))
        backward (:arrow (geometry/arrow-between m/blank boxes product source
                                                 (assoc arrow :from (:to arrow) :to (:from arrow))))
        blocked (geometry/arrow-between m/blank (assoc boxes #{3} [29 27 30 33]) source product arrow)]
    (is (< 22 (first (:from forward)) (first (:to forward)) 37))
    (is (< 9 (v/distance (:from forward) (:to forward)) (get-in m/blank [:style :bond-length])))
    (is (< (v/distance (:from forward) (:to backward)) 1e-8))
    (is (< (v/distance (:to forward) (:from backward)) 1e-8))
    (is (= {:arrow nil :error "Another molecule is between the arrow ends"} blocked))))

(deftest a-linked-curve-checks-its-painted-path-for-obstructions
  (let [source #{1} product #{2}
        boxes {source [10 65 20 75] product [145 65 155 75]}
        straight {:kind :arrow :from [15 70] :to [150 70]}
        curved (arrows/set-handle straight :bend [82.5 35])
        fit #(geometry/arrow-between m/blank %1 source product %2)
        clear (:arrow (fit boxes curved))
        [x y] (curves/point (arrows/path clear) 0.5)
        at-bend (assoc boxes #{3} [(- x 2) (- y 2) (+ x 2) (+ y 2)])
        at-chord (assoc boxes #{3} [(- x 2) 68 (+ x 2) 72])]
    (is (= (get-in curved [:arc :angle]) (get-in clear [:arc :angle])))
    (is (= "The curved arrow would cross a molecule" (:error (fit at-bend curved))))
    (is (some? (:arrow (fit at-bend straight))))
    (is (= "Another molecule is between the arrow ends" (:error (fit at-chord straight))))
    (is (= clear (:arrow (fit at-chord curved))))))

(deftest linked-bend-checks-ink-and-lets-its-own-condition-follow
  (let [arrow {:kind :arrow :from [10 70] :to [90 70]}
        bent (arrows/set-handle arrow :bend [50 50])
        document (-> m/blank
                     (assoc :nodes {1 {:pos [0 70]} 2 {:pos [100 70]}
                                    3 {:pos [30 44]} 4 {:pos [70 44]} 5 {:pos [70 51]}}
                            :objects {8 arrow
                                      9 {:kind :text :pos [50 52] :text "Heat" :text-anchor "middle"}})
                     (connected 6 [[3 4] [4 5]]))
        [document] (reactions/save-scheme document nil
                     [{:reactants [[1]] :products [[2]] :arrows [8] :above [{:object 9}]}])
        clearance (geometry/bend-clearance document 8)
        crossing (assoc-in document [:nodes 5 :pos] [70 58])
        crossed (geometry/bend-clearance crossing 8)]
    (is (nil? (clearance bent true)) "The curve can cross the empty corner of the molecular bounds")
    (is (= #{[:objects 9]} (clearance bent false)) "A caption held in place still blocks the bend")
    (is (= #{[:molecule #{3 4 5}]} (crossed bent true)))
    (is (= #{[:molecule #{3 4 5}] [:objects 9]} (crossed bent false)))
    (is (nil? (crossed arrow true)))))

(deftest a-revised-condition-wraps-between-stationary-obstacles
  (doseq [[from to] [[[0 0] [36 0]] [[36 0] [0 0]]]]
    (let [arrow {:kind :arrow :from from :to to}
          short {:kind :text :text "rt" :text-anchor "middle" :pos [18 14]}
          long (assoc short :text "Room temp.")
          panel (fn [from to] (assoc (shapes/from-corners :rectangle from to) :filled? true))
          document (assoc m/blank :objects {1 arrow 2 short
                                            3 (panel [-90 2] [-3 118])
                                            4 (panel [39 2] [120 118])})
          [document] (reactions/save-scheme document nil [{:arrows [1] :below [{:object 2}]}])
          target (geometry/editable-condition document 2)
          fitted (geometry/refit-caption document 2 long target)
          placed (geometry/place-condition document 1 :below long 2)
          temperature (geometry/place-condition document 1 :below
                        (assoc long :text "H2O, 20 °C" :runs [{:text "H"} {:text "2" :face 32} {:text "O, 20 °C"}]) 2)
          [left top right bottom] (drawing/bounds (assoc-in document [:objects 2] fitted) [] [2])
          authored (geometry/refit-caption document 2 (assoc long :wrap-width 80) target)
          wrapped (assoc-in document [:objects 2] placed)
          moved #(get-in (geometry/move-condition % {:object 2} 1 :above) [:objects 2])
          targets #{[:objects 2]}
          fixed (arrange/wrap-caption wrapped targets (:wrap-width placed))
          revised (geometry/refit-caption wrapped 2 (assoc placed :text "Room")
                                          (geometry/editable-condition wrapped 2))]
      (is (= short (geometry/refit-caption document 2 short target)))
      (is (= "Room temp." (:text fitted)))
      (is (= 36 (:wrap-width fitted)))
      (is (= 36 (:wrap-width placed)))
      (is (:auto-wrap? fitted))
      (is (:auto-wrap? placed))
      (is (< 3 (second (:pos placed)) 28))
      (is (= [0 5] (:line-starts (typography/layout (drawing/style document temperature)
                                                   (:runs temperature) temperature))))
      (is (< -3 left right 39))
      (is (< 4 top 20 bottom 45))
      (is (= 80 (:wrap-width authored)))
      (is (= "Room" (:text revised)))
      (is (= (:pos placed) (:pos revised)))
      (is (nil? (:wrap-width revised)))
      (is (nil? (:wrap-width (moved wrapped))))
      (is (= 36 (:wrap-width (moved fixed))))
      (is (nil? (:auto-wrap? (moved fixed))))
      (let [xml (cdxml/write wrapped)
            read-cdxml #(get-in (cdxml/read %) [:objects 2])]
        (doseq [reopened [(cdxml/read xml) (chemdraw/read (cdx/read (chemdraw/write-binary wrapped)))
                          (svg/read (svg/write wrapped))]]
          (is (true? (get-in reopened [:objects 2 :auto-wrap?])))
          (is (nil? (:wrap-width (moved reopened)))))
        (let [changed-width (read-cdxml (str/replace xml "WordWrapWidth=\"36\"" "WordWrapWidth=\"50\""))
              changed-value (read-cdxml (str/replace xml "Room temp." "Cool down."))]
          (is (= 50 (:wrap-width changed-width)))
          (is (nil? (:auto-wrap? changed-width)))
          (is (= "Cool down." (:text changed-value)))
          (is (nil? (:auto-wrap? changed-value))))))))

(deftest a-diagonal-condition-lane-clears-the-outside-corner-of-a-tall-caption
  (let [caption {:kind :text :text "20 °C" :text-anchor "middle"}
        note {:kind :text :pos [-30 -57] :text (str/join "\n" (repeat 14 "Note"))}]
    (doseq [[from to] [[[0 0] [60 60]] [[60 60] [0 0]]]
            :let [arrow {:kind :arrow :from from :to to}
                  clear (assoc-in m/blank [:objects 1] arrow)
                  document (assoc-in clear [:objects 2] note)
                  original (geometry/place-condition clear 1 :above caption nil)
                  placed (geometry/place-condition document 1 :above caption nil)]]
      (is (< (v/distance (:pos original) (:pos placed)) 1e-8)))))

(deftest following-a-shaft-checks-the-ink-within-a-molecular-box
  (let [arrow {:kind :arrow :from [30 80] :to [70 80]}
        caption {:kind :text :pos [50 74] :text "rt" :text-anchor "middle"}
        base (-> m/blank
                 (assoc :nodes {1 {:pos [35 95]} 2 {:pos [110 95]} 3 {:pos [110 18]}
                                4 {:pos [65 18]} 5 {:pos [65 61] :elem :O}}
                        :objects {10 arrow 11 caption})
                 (connected 6 [[1 2] [2 3] [3 4] [4 5]]))
        [document] (reactions/save-scheme base nil [{:arrows [10] :above [{:object 11}]}])
        moved (geometry/update-arrow document 10 (assoc arrow :from [45 70] :to [85 70]) true)
        label-box (drawing/bounds document [5] [])
        unadjusted-box (drawing/bounds (assoc-in document [:objects 11 :pos] [65 64]) [] [11])
        condition-box (drawing/bounds moved [] [11])
        [_ _ _ bottom] condition-box]
    (is (v/boxes-intersect? label-box unadjusted-box))
    (is (not (v/boxes-intersect? label-box condition-box)))
    (is (not-any? #(drawing/ink-contact? {:box condition-box} %)
                  (mapcat #(drawing/bond-paint-regions moved %) (keys (:bonds moved)))))
    (is (< 0 (- 70 bottom) 14.4))
    (is (= (:nodes document) (:nodes moved)))
    (is (= (:schemes document) (:schemes moved)))))

(deftest an-automatic-condition-does-not-break-a-single-temperature-across-lines
  (let [panel (fn [from to] (assoc (shapes/from-corners :rectangle from to) :filled? true))
        document (assoc m/blank :objects {1 {:kind :arrow :from [0 0] :to [31 0]}
                                          2 (panel [-48 4] [4 54])
                                          3 (panel [27 4] [80 54])})
        caption {:kind :text :text "20 °C" :text-anchor "middle"}
        placed (geometry/place-condition document 1 :below caption nil)
        authored (geometry/place-condition document 1 :below (assoc caption :wrap-width 22) nil)]
    (is (= "20 °C" (:text placed)))
    (is (nil? (:wrap-width placed)))
    (is (= [0] (:line-starts (typography/layout (drawing/style document placed) [{:text "20 °C"}] placed))))
    (is (= 22 (:wrap-width authored)))))

(deftest a-condition-can-use-the-clear-corner-of-a-molecule
  (let [arrow {:kind :arrow :from [0 0] :to [36 0]}
        document (-> m/blank
                     (assoc :nodes {1 {:pos [-20 3]} 2 {:pos [-20 100]}
                                    3 {:pos [56 100]} 4 {:pos [56 3]}}
                            :objects {10 arrow})
                     (connected 5 [[1 2] [2 3] [3 4]]))
        caption {:kind :text :text "Room temp." :text-anchor "middle"}
        placed (geometry/place-condition document 10 :below caption nil)
        [left top right bottom] (drawing/bounds (assoc-in document [:objects 11] placed) [] [11])]
    (is (< 0 top bottom 24))
    (is (< -16 left right 52))
    (is (= "Room temp." (:text placed)))
    (is (nil? (:wrap-width placed)))))

(deftest moving-a-curved-reaction-preserves-its-shape-and-condition
  (let [arrow {:kind :arrow :arrow-type :equilibrium :from [52 80] :to [122 80]
               :beziers [[[52 80] [74 55] [100 94] [122 80]]]
               :shaft-spacing 3.8 :equilibrium-ratio 0.65}
        drawing (-> m/blank
                    (assoc :nodes {1 {:pos [24 80]} 2 {:pos [38 80]}
                                   3 {:pos [136 80]} 4 {:pos [150 80]}}
                           :objects {7 arrow})
                    (connected 5 [[1 2] [3 4]]))
        caption (geometry/place-condition drawing 7 :above {:kind :text :text "EtOH" :text-anchor "middle"} nil)
        [document scheme] (reactions/save-scheme (assoc-in drawing [:objects 8] caption) nil
                            [{:reactants [[1 2]] :products [[3 4]] :arrows [7] :above [{:object 8}]}])
        fitted (:document (geometry/refit-reaction-arrow document 7))
        move #{[:nodes 3] [:nodes 4]}
        shifted (arrange/translate fitted move [20 24])
        bent (geometry/set-arrow-handle shifted 7 [:beziers 0 1] [77 43] true)
        manual (arrange/translate bent #{[:objects 7]} [0 4])
        arrow-in #(get-in % [:objects 7])
        follow? #(get-in % [:schemes scheme 0 :follow-participants?])
        moved (arrow-in shifted)
        above-clearance (fn [document]
                          (let [{:keys [from to] :as arrow} (arrow-in document)
                                up (v/normalize (arrows/normal (v/displacement to from)) 1)
                                [l t r b] (drawing/bounds document [] [8])
                                project #(v/inner-product up %)]
                            (- (apply min (map project [[l t] [l b] [r t] [r b]]))
                               (apply max (map project (arrows/bounds-points arrow (:style document)))))))]
    (is (every? follow? [fitted shifted bent]))
    (is (not (follow? manual)))
    (is (< (second (:from moved)) (second (:to moved))))
    (is (= moved (m/fit-arrow-ends (arrow-in fitted) ((juxt :from :to) moved))))
    (is (= [3.8 0.65] ((juxt :shaft-spacing :equilibrium-ratio) moved)))
    (is (not= (get-in fitted [:objects 8 :pos]) (get-in shifted [:objects 8 :pos])))
    (is (not= (get-in shifted [:objects 8 :pos]) (get-in bent [:objects 8 :pos])))
    (is (every? #(> (above-clearance %) 4) [fitted shifted bent]))
    (is (= [{:object 8}] (get-in bent [:schemes scheme 0 :above])))))

(deftest molecular-edits-move-only-the-neighbouring-separator-or-shaft-end
  (let [drawing (-> m/blank
                    (assoc :nodes {1 {:pos [10 70]} 2 {:pos [25 70]}
                                   3 {:pos [68 70]} 4 {:pos [82 70]}
                                   5 {:pos [137 70]} 6 {:pos [152 70]}}
                           :objects {10 (m/plus-mark m/blank [47 70])
                                     11 {:kind :arrow :from [89 70] :to [130 70]}})
                    (connected 7 [[1 2] [3 4] [5 6]]))
        [drawing] (reactions/save-scheme drawing nil [{:reactants [[1 2] [3 4]] :products [[5 6]]
                                                       :arrows [11] :pluses [10] :follow-participants? true}])
        extend (fn [document atom pos]
                 (->> (-> document (assoc-in [:nodes 20] {:pos pos}) (connected 21 [[atom 20]])
                          m/reconcile-schemes)
                      (geometry/follow-edited-participants document)))
        outer (extend drawing 2 [36 70])
        inner (extend drawing 4 [92 70])]
    (is (= [52.5 70] (get-in outer [:objects 10 :pos])))
    (is (= (get-in drawing [:objects 11]) (get-in outer [:objects 11])))
    (is (= (get-in drawing [:objects 10]) (get-in inner [:objects 10])))
    (is (= [99 70] (get-in inner [:objects 11 :from])))
    (is (= [130 70] (get-in inner [:objects 11 :to])))))

(deftest edits-and-unlinking-use-the-whole-grouped-participant
  (let [base (-> m/blank
                 (assoc :nodes {1 {:pos [15 70]} 2 {:pos [32 70]} 3 {:pos [73 70]}
                                4 {:pos [95 70] :elem :Na :charge 1} 5 {:pos [162 70]}}
                        :objects {10 (m/plus-mark m/blank [51 70])
                                  11 {:kind :arrow :from [109 70] :to [149 70]}})
                 (connected 7 [[1 2]]))
        [document scheme] (reactions/save-scheme base nil [{:reactants [[1 2] [3 4]] :products [[5]]
                                                            :arrows [11] :pluses [10] :follow-participants? true}])
        step #(get-in % [:schemes scheme 0])
        arrow #(get-in % [:objects 11])
        changed (->> (assoc-in document [:nodes 4 :label] "Ammonium")
                     (geometry/follow-edited-participants document))
        target (geometry/reaction-end document 11 :from)
        {unlinked :document detached :detached-boxes} (geometry/unlink-participant document target #{4})]
    (is (< (first (:from (arrow document))) (first (:from (arrow changed)))))
    (is (= (:to (arrow document)) (:to (arrow changed))))
    (is (= (step document) (step changed)))
    (is (= [[1 2]] (:reactants (step unlinked))))
    (is (empty? (:pluses (step unlinked))))
    (is (= #{10} (set (keys detached))))
    (is (= (:nodes document) (:nodes unlinked)))
    (is (= (get-in document [:objects 10]) (get-in unlinked [:objects 10])))))

(deftest a-following-shaft-can-pass-between-disconnected-fragments
  (let [document (assoc m/blank
                        :nodes {1 {:pos [20 65] :elem :N}
                                2 {:pos [76 38] :elem :Na :charge 1}
                                3 {:pos [76 92] :elem :Cl :charge -1}
                                4 {:pos [155 65] :elem :O}}
                        :objects {8 {:kind :arrow :from [38 65] :to [134 65]}})
        step {:reactants [[1] [2 3]] :products [[4]] :arrows [8] :follow-participants? true}
        [document] (reactions/save-scheme document nil [step])
        selected #{[:nodes 4]}
        shifted (m/transform-selection document selected #(v/translate % [12 0]))
        result (geometry/reflow-participants document shifted selected)]
    (is (not (:blocked? result)))
    (is (< (first (get-in document [:objects 8 :to])) (first (get-in result [:document :objects 8 :to]))))
    (is (= (get-in document [:nodes 3]) (get-in result [:document :nodes 3])))))

(deftest reshaping-a-participant-keeps-the-shaft-lane-and-clears-new-contacts
  (doseq [arrow [{:kind :arrow :from [36 60] :to [105 60]}
                 (arrows/set-handle {:kind :arrow :from [36 60] :to [105 60]} :bend [70 41])]]
    (let [drawing (-> m/blank
                      (assoc :nodes {1 {:pos [9 60]} 2 {:pos [24 60]} 3 {:pos [24 44]}
                                     4 {:pos [119 60]} 5 {:pos [133 60]}}
                             :objects {20 arrow})
                      (connected 25 [[1 2] [2 3] [4 5]]))
          [document] (reactions/save-scheme drawing nil
                       [{:arrows [20] :reactants [[1 2 3]] :products [[4 5]] :follow-participants? true}])
          selected #{[:nodes 3]}
          move (fn [pos] (geometry/reflow-participants document (assoc-in document [:nodes 3 :pos] pos) selected true))
          remote (move [33.6 47.2])
          close (move [40 60])
          fitted (get-in close [:document :objects 20])]
      (is (= arrow (get-in remote [:document :objects 20])))
      (is (not (:blocked? close)))
      (is (< 40 (get-in fitted [:from 0])))
      (is (= 60 (get-in fitted [:from 1])))
      (is (= (:to arrow) (:to fitted)))
      (is (= (get-in arrow [:arc :angle]) (get-in fitted [:arc :angle])))
      (is (= (:schemes document) (get-in close [:document :schemes]))))))

(deftest a-separator-uses-the-painted-gap-even-when-its-neighbours-bounds-overlap
  (let [sign (m/plus-mark m/blank [88 80])
        arrow {:kind :arrow :from [134 80] :to [205 80]}
        drawing (-> m/blank
                    (assoc :nodes {1 {:pos [18 80]} 2 {:pos [65 80]} 3 {:pos [18 49]}
                                   4 {:pos [58 49]} 5 {:pos [18 111]} 6 {:pos [112 80]}
                                   7 {:pos [126 80]} 8 {:pos [213 80]} 9 {:pos [228 80]}}
                           :objects {20 sign 21 arrow})
                    (connected 30 [[1 2] [1 3] [3 4] [1 5] [6 7] [8 9]]))
        [document] (reactions/save-scheme drawing nil
                     [{:reactants [[1 2 3 4 5] [6 7]] :products [[8 9]]
                       :arrows [21] :pluses [20] :follow-participants? true}])
        label (fn [doc id elements]
                (update-in doc [:nodes id] assoc :elem :* :label-alignment :left
                           :element-list {:elements elements :exclude? false}))
        high (label document 4 [:F :Cl :Br :I :At :Ts :Sb])
        edge (label high 2 [:N :O :S])
        first-edit (geometry/reflow-edited-participants document high)
        second-edit (geometry/reflow-edited-participants high edge)
        panel (assoc (shapes/from-corners :rectangle [94 75] [112 85]) :filled? true)
        blocked (geometry/reflow-edited-participants (assoc-in high [:objects 40] panel)
                                                    (assoc-in edge [:objects 40] panel))]
    (is (>= (nth (drawing/bounds high [4] []) 2) 112))
    (is (= (geometry/participant-boxes high) (geometry/participant-boxes edge)))
    (is (= sign (get-in first-edit [:document :objects 20])))
    (is (not (:separator-blocked? first-edit)))
    (is (< 88 (get-in second-edit [:document :objects 20 :pos 0]) 112))
    (is (= 80 (get-in second-edit [:document :objects 20 :pos 1])))
    (is (= arrow (get-in second-edit [:document :objects 21])))
    (is (= sign (get-in blocked [:document :objects 20])))
    (is (= #{40} (:separator-artwork blocked)))))

(deftest an-inward-label-refits-the-arrow-even-inside-its-molecules-old-bounds
  (let [arrow {:kind :arrow :from [43 60] :to [107 60]}
        drawing (-> m/blank
                    (assoc :nodes {1 {:pos [20 60]} 2 {:pos [35 60]}
                                   3 {:pos [20 28]} 4 {:pos [86 28]} 5 {:pos [0 82]}
                                   6 {:pos [115 60]} 7 {:pos [131 60]}}
                           :objects {20 arrow})
                    (connected 25 [[1 2] [1 3] [3 4] [1 5] [6 7]]))
        [document] (reactions/save-scheme drawing nil
                     [{:arrows [20] :reactants [[1 2 3 4 5]] :products [[6 7]] :follow-participants? true}])
        edited (assoc-in document [:nodes 2 :label] "SO2CF3")
        result (geometry/reflow-edited-participants document edited)
        fitted (get-in result [:document :objects 20])
        [_ _ label-right] (drawing/bounds edited [2] [])]
    (is (= (geometry/participant-boxes document) (geometry/participant-boxes edited)))
    (is (< (first (:from arrow)) label-right (first (:from fitted))))
    (is (= (:to arrow) (:to fitted)))
    (is (not (:blocked? result)))))

(deftest an-outward-double-stroke-refits-only-the-touched-curve
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/curved-bond-ink-before.cdxml" "utf8"))
        edited (m/edit-bond document 27 {:double-side -1})
        curve #(get-in % [:objects 41])
        contacts? (fn [drawing arrow]
                    (some (fn [region]
                            (some #(drawing/ink-contact? region %) (drawing/bond-paint-regions drawing 27)))
                          (drawing/arrow-paint-regions drawing arrow)))
        {:keys [blocked?] placed :document} (geometry/reflow-edited-participants document edited)
        remote (m/edit-bond document 30 {:display :bold})]
    (is (= (geometry/participant-boxes document) (geometry/participant-boxes edited)))
    (is (not (contacts? document (curve document))))
    (is (contacts? edited (curve document)))
    (is (not blocked?))
    (is (not (contacts? placed (curve placed))))
    (is (< (get-in (curve document) [:from 0]) (get-in (curve placed) [:from 0])))
    (is (= (:to (curve document)) (:to (curve placed))))
    (is (= (get-in (curve document) [:arc :angle]) (get-in (curve placed) [:arc :angle])))
    (is (= (get-in document [:objects 40]) (get-in placed [:objects 40])))
    (is (= (:nodes document) (:nodes placed)))
    (is (= (:schemes document) (:schemes placed)))
    (is (= (:objects document) (:objects (geometry/follow-edited-participants document remote))))))

(deftest a-one-ended-curve-keeps-its-loose-tip-when-a-label-grows-away-from-it
  (let [arrow (arrows/set-handle {:kind :arrow :from [59 80] :to [106 80]} :bend [82.5 99])
        drawing (-> m/blank
                    (assoc :nodes {1 {:pos [20 80]} 2 {:pos [48 80]}
                                   3 {:pos [20 46]} 4 {:pos [48 46]}}
                           :objects {20 arrow})
                    (connected 25 [[1 2] [1 3] [3 4]]))
        [document] (reactions/save-scheme drawing nil
                     [{:arrows [20] :reactants [[1 2 3 4]] :follow-participants? true}])
        edited (update-in document [:nodes 4] assoc :label "OC(CF3)2CH2SO2CF3" :label-alignment :left)
        result (geometry/reflow-edited-participants document edited)]
    (is (> (nth (drawing/bounds edited [4] []) 2) (first (:to arrow))))
    (is (not (:blocked? result)))
    (is (= arrow (get-in result [:document :objects 20])))))

(deftest a-native-resave-restores-the-refitted-curve-and-condition
  (let [read-xml #(cdxml/read (fs/readFileSync (str "test/fixtures/" % "/curved-label-route.cdxml") "utf8"))
        original (read-xml "transfer")
        native (read-xml "native")
        steps #(vec (mapcat val (:schemes %)))
        roles #(mapv (juxt :reactants :products) (steps %))
        curved-step (second (steps native))
        condition (get-in native [:objects (:object (first (:above curved-step)))])
        arrow #(get-in % [:objects (first (:arrows (second (steps %))))])
        positions #(concat ((juxt :from :to) %) ((juxt :center :major :minor) (:arc %)))]
    (is (= [19 19] ((juxt (comp count :nodes) (comp count :bonds)) native)))
    (is (= (roles original) (roles native)))
    (is (= 2 (count (filter #(= :arrow (:kind %)) (vals (:objects native))))))
    (is (= "Heat" (:text condition)))
    (is (= -137.5 (get-in (arrow original) [:arc :angle]) (get-in (arrow native) [:arc :angle])))
    (is (every? #(< % 0.007) (map v/distance (positions (arrow original)) (positions (arrow native)))))))

(deftest native-resaves-keep-the-directly-drawn-route
  (async done
    (let [filename "direct-reaction-route"
          read-xml #(cdxml/read (fs/readFileSync (str "test/fixtures/" % "/" filename ".cdxml") "utf8"))
          original (read-xml "transfer")
          documents [(read-xml "native")
                     (chemdraw/read (cdx/read (fs/readFileSync (str "test/fixtures/native/" filename ".cdx"))))]
          positions #(sort (map :pos (vals (:nodes %))))
          ends #(sort (mapcat (juxt :from :to) (filter (comp #{:arrow} :kind) (vals (:objects %)))))]
      (doseq [document documents
              :let [[steps] (vals (:schemes document))]]
        (is (= 1 (count (:schemes document))))
        (is (= 2 (count steps)))
        (is (= (:products (first steps)) (:reactants (second steps))))
        (is (= [18 18 4] [(count (:nodes document)) (count (:bonds document)) (count (ends document))]))
        (is (every? #(< % 0.003) (map v/distance (positions original) (positions document))))
        (is (every? #(< % 0.003) (map v/distance (ends original) (ends document)))))
      (-> (js/Promise.all (into-array (map reaction-smiles/write (cons original documents))))
          (.then (fn [identities]
                   (is (= (repeat 3 "c1ccccc1>>c1ccccc1\nc1ccccc1>>c1ccccc1") (array-seq identities)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-esterification-resaves-retain-both-separator-links
  (async done
    (let [base "test/fixtures/native/direct-esterification"
          xml (cdxml/read (fs/readFileSync (str base ".cdxml") "utf8"))
          binary (chemdraw/read (cdx/read (fs/readFileSync (str base ".cdx"))))]
      (doseq [document [xml binary]
              :let [[step] (mapcat val (:schemes document))]]
        (is (= [[3 4] [6 1]] (mapv #(mapv count (get step %)) [:reactants :products])))
        (is (= 2 (count (distinct (:pluses step)))))
        (is (every? #(reactions/plus-sign? (get-in document [:objects %])) (:pluses step))))
      (-> (js/Promise.all #js [(reaction-smiles/write xml) (reaction-smiles/write binary)])
          (.then (fn [result]
                   (is (= "CC(=O)O.CCO>>CCOC(C)=O.O" (aget result 0) (aget result 1)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest participant-movement-reflows-the-arrow-and-its-unselected-condition
  (let [drawing (-> m/blank
                    (assoc :nodes {1 {:pos [27 80]} 2 {:pos [41 80]}
                                   3 {:pos [135 80]} 4 {:pos [149 80]}}
                           :objects {7 {:kind :arrow :from [49 80] :to [127 80]}
                                     8 {:kind :text :pos [88 65] :text "Heat" :text-anchor "middle"}})
                    (connected 5 [[1 2] [3 4]]))
        [document scheme] (reactions/save-scheme drawing nil
                            [{:reactants [[1 2]] :products [[3 4]] :arrows [7] :above [{:object 8}] :follow-participants? true}])
        follow? #(get-in % [:schemes scheme 0 :follow-participants?])
        move #{[:nodes 3] [:nodes 4]}
        near? (fn [a b] (< (v/distance a b) 0.001))
        shifted (arrange/translate document move [10 -32])
        moved-arrow (get-in shifted [:objects 7])
        snapped (arrange/translation document move [10 -32] {:snap-reaction-angle? true})
        snapped-arrow (get-in snapped [:document :objects 7])
        separate (arrange/translate shifted #{[:objects 7]} [0 5])
        blocked (arrange/translation document move [-83 0])
        all-molecules (arrange/translate document #{[:nodes 1] [:nodes 2] [:nodes 3] [:nodes 4]} [8 -6])
        carried (arrange/translate document (conj move [:objects 8]) [10 -32])
        mirrors [(cdxml/read (cdxml/write shifted))
                 (chemdraw/read (cdx/read (cdx/write (chemdraw/write shifted))))
                 (svg/read (svg/write shifted))]]
    (is (= (select-keys (:nodes document) [1 2]) (select-keys (:nodes shifted) [1 2])))
    (is (< (second (:to moved-arrow)) (second (:from moved-arrow)) 80))
    (is (:angle-snap? snapped))
    (is (= (:nodes shifted) (get-in snapped [:document :nodes])))
    (is (< (abs (- (v/angle (v/displacement (:from snapped-arrow) (:to snapped-arrow))) 15)) 1e-8))
    (doseq [dy [-36 36]
            :let [far (arrange/translation document move [185 dy] {:snap-reaction-angle? true})
                  {:keys [from to]} (get-in far [:document :objects 7])]]
      (is (not (:blocked? far)))
      (is (< (abs (- (second from) (+ 80 (/ dy 2)))) 1e-8))
      (is (< (abs (- (second from) (second to))) 1e-8))
      (is (> (first from) 41))
      (is (< (first to) 320)))
    (is (> (first (:from moved-arrow)) 47))
    (is (not= (get-in document [:objects 8 :pos]) (get-in shifted [:objects 8 :pos])))
    (is (= [98 33] (get-in carried [:objects 8 :pos])))
    (is (= [57 74] (get-in all-molecules [:objects 7 :from])))
    (is (near? [96 59] (get-in all-molecules [:objects 8 :pos])))
    (let [delta [0.1 -0.07]
          items #{[:nodes 1] [:nodes 2] [:nodes 3] [:nodes 4]}
          moved (arrange/translation shifted items delta {:snap-reaction-angle? true})
          arrow (get-in moved [:document :objects 7])]
      (is (nil? (:angle-snap? moved)))
      (is (near? (v/translate (:from moved-arrow) delta) (:from arrow)))
      (is (near? (v/translate (:to moved-arrow) delta) (:to arrow))))
    (is (nil? (follow? separate)))
    (is (nil? (follow? (geometry/set-arrow-handle shifted 7 :to [132 48] true))))
    (is (:blocked? blocked))
    (is (= (:objects document) (get-in blocked [:document :objects])))
    (is (follow? (:document blocked)))
    (is (every? follow? mirrors))
    (doseq [restored mirrors]
      (let [next (arrange/translate restored move [0 -10])]
        (is (not= (get-in restored [:objects 7 :to]) (get-in next [:objects 7 :to])))))))

(deftest only-automatic-wrap-widths-reflow-with-following-arrows
  (let [arrow {:kind :arrow :from [171.2 100] :to [207.8 100]}
        panel (fn [from to] (assoc (shapes/from-corners :rectangle from to) :filled? true))
        base (-> m/blank
                 (assoc :nodes {1 {:pos [150 100]} 2 {:pos [164 100]}
                                3 {:pos [215 100]} 4 {:pos [229 100]}}
                        :objects {7 arrow 9 (panel [141 103] [169 193])
                                  10 (panel [210 103] [238 193])})
                 (connected 5 [[1 2] [3 4]]))
        text (geometry/place-condition base 7 :below {:kind :text :text "Room temp." :text-anchor "middle"} nil)
        [document] (reactions/save-scheme (assoc-in base [:objects 8] text) nil
                                         [{:reactants [[1 2]] :products [[3 4]] :arrows [7]
                                           :follow-participants? true :below [{:object 8}]}])
        fixed (arrange/wrap-caption document #{[:objects 8]} (:wrap-width text))
        moved #(arrange/translate % #{[:nodes 1] [:nodes 2]} [-160 0] {:snap-reaction-angle? true})
        automatic (moved document)
        authored (moved fixed)
        condition #(get-in % [:objects 8])]
    (is (true? (:auto-wrap? text)))
    (is (not= arrow (get-in automatic [:objects 7])))
    (is (= (get-in authored [:objects 7]) (get-in automatic [:objects 7])))
    (is (= (:schemes document) (:schemes automatic) (:schemes authored)))
    (is (nil? (:wrap-width (condition automatic))))
    (is (= (:wrap-width text) (:wrap-width (condition authored))))
    (is (nil? (:auto-wrap? (condition authored))))
    (is (= (second (:pos text)) (second (:pos (condition automatic)))))))

(deftest a-draft-arrow-keeps-its-free-tip-when-a-neighbouring-ray-fits
  (let [frame (shapes/from-corners :rectangle [54.4 5.2] [58 9.6])
        document (assoc-in m/blank [:objects 7] frame)
        participant #{1}
        boxes {participant [-9.6 14 19.2 39.6]}
        tip [80 0]
        arrow {:kind :arrow :from [21.6 0] :to tip}]
    (doseq [[draft left right free-end angle]
            [[arrow participant nil :to 30]
             [(arrows/reverse-direction arrow) nil participant :from -150]]
            :let [snapped (geometry/fit-open-reaction-arrow document boxes draft left right true)
                  free (geometry/fit-open-reaction-arrow document boxes draft left right false)
                  {:keys [from to] :as fitted} (:arrow snapped)]]
      (is (:angle-snap? snapped))
      (is (= tip (fitted free-end)))
      (is (< (abs (v/signed-angle (- (v/angle (v/displacement from to)) angle))) 1e-8))
      (is (= #{7} (:artwork free))))
    (let [remote {participant [-1 25 1 27]}
          offset-tip [300 0]
          result (geometry/fit-open-reaction-arrow m/blank remote (assoc arrow :to offset-tip) participant nil true)]
      (is (nil? (:angle-snap? result)))
      (is (= offset-tip (get-in result [:arrow :to]))))))

(deftest a-blocked-snapped-arrow-keeps-its-last-pose-and-link
  (let [barrier (assoc (shapes/from-corners :rectangle [112 102] [120 155]) :filled? true)
        arrow {:kind :arrow :from [44 80] :to [143 80]}
        before (-> m/blank
                   (assoc :nodes {1 {:pos [23 80]} 2 {:pos [37 80]}
                                  3 {:pos [150 80]} 4 {:pos [164 80]}}
                          :objects {7 arrow 8 barrier})
                   (connected 5 [[1 2] [3 4]]))
        [document] (reactions/save-scheme before nil
                     [{:reactants [[1 2]] :products [[3 4]] :arrows [7] :follow-participants? true}])
        selection #{[:nodes 3] [:nodes 4]}
        options {:snap-reaction-angle? true}
        clear (arrange/translation (update document :objects dissoc 8) selection [0 70] options)
        blocked (arrange/translation document selection [0 70] options)
        moved (:document blocked)]
    (is (:angle-snap? clear))
    (is (not= arrow (get-in clear [:document :objects 7])))
    (is (:covered-arrow? blocked))
    (is (= arrow (get-in moved [:objects 7])))
    (is (= (:schemes document) (:schemes moved)))
    (is (= [150 150] (get-in moved [:nodes 3 :pos])))
    (is (= barrier (get-in moved [:objects 8])))))

(deftest only-stationary-foreground-captions-block-a-following-arrow
  (let [arrow {:kind :arrow :from [49 80] :to [127 80]}
        base (-> m/blank
                 (assoc :nodes {1 {:pos [27 80]} 2 {:pos [41 80]}
                                3 {:pos [135 80]} 4 {:pos [149 80]}}
                        :objects {7 arrow})
                 (connected 5 [[1 2] [3 4]]))
        step {:reactants [[1 2]] :products [[3 4]] :arrows [7] :follow-participants? true}
        [unobstructed] (reactions/save-scheme base nil [step])
        move #(arrange/translation % #{[:nodes 3] [:nodes 4]} [0 65])
        intended (get-in (move unobstructed) [:document :objects 7])
        midpoint (mapv #(/ (+ %1 %2) 2) (:from intended) (:to intended))
        text {:kind :text :text "Heat" :pos (v/translate midpoint [0 3]) :text-anchor "middle"}
        [linked] (reactions/save-scheme (assoc-in base [:objects 8] text) nil [(assoc step :above [{:object 8}])])
        carried (move linked)
        blocked (move (assoc-in linked [:objects 20] text))
        background (move (assoc-in linked [:objects 20] (assoc text :layer -1)))]
    (is (not= arrow intended))
    (is (= intended (get-in carried [:document :objects 7])))
    (is (not= text (get-in carried [:document :objects 8])))
    (is (:covered-arrow? blocked))
    (is (= #{20} (:arrow-artwork blocked)))
    (is (= arrow (get-in blocked [:document :objects 7])))
    (is (= text (get-in blocked [:document :objects 20])))
    (is (= intended (get-in background [:document :objects 7])))))

(deftest shared-intermediate-refits-ignore-only-captions-that-will-move
  (let [left {:kind :arrow :from [71.2 100] :to [172.8 100]}
        right {:kind :arrow :from [201.2 100] :to [304.8 100]}
        base (-> m/blank
                 (assoc :nodes {1 {:pos [50 100]} 2 {:pos [64 100]}
                                3 {:pos [180 100]} 4 {:pos [194 100]}
                                5 {:pos [312 100]} 6 {:pos [326 100]}}
                        :objects {10 left 11 right})
                 (connected 7 [[1 2] [3 4] [5 6]]))
        condition (-> (geometry/place-condition base 10 :above
                        {:kind :text :text "Pd/C, H2, EtOH" :text-anchor "middle"} nil)
                      (assoc-in [:pos 0] 153))
        [document scheme] (reactions/save-scheme (assoc-in base [:objects 12] condition) nil
                            [{:reactants [[1 2]] :products [[3 4]] :arrows [10] :above [{:object 12}]
                              :follow-participants? true}
                             {:reactants [[3 4]] :products [[5 6]] :arrows [11] :follow-participants? true}])
        translate #(arrange/translation % #{[:nodes 3] [:nodes 4]} [-80 -10])
        result (translate document)
        reversed (translate (update-in document [:schemes scheme] (comp vec reverse)))
        blocked (translate (assoc-in document [:objects 13]
                             (assoc (shapes/from-corners :rectangle [81 94] [85 98]) :filled? true)))]
    (is (nil? (:blocked? result)))
    (is (not= left (get-in result [:document :objects 10])))
    (is (not= right (get-in result [:document :objects 11])))
    (is (= (get-in result [:document :objects]) (get-in reversed [:document :objects])))
    (is (= (:schemes document) (get-in result [:document :schemes])))
    (is (not= (:pos condition) (get-in result [:document :objects 12 :pos])))
    (is (:blocked? blocked))
    (is (= #{12 13} (:arrow-artwork blocked)))
    (is (= left (get-in blocked [:document :objects 10])))
    (is (= right (get-in blocked [:document :objects 11])))
    (is (= condition (get-in blocked [:document :objects 12])))))

(deftest following-shafts-clear-moving-and-stationary-reagents
  (let [incoming {:kind :arrow :from [71.2 100] :to [172.8 100]}
        outgoing {:kind :arrow :from [201.2 100] :to [304.8 100]}
        base (-> m/blank
                 (assoc :nodes {1 {:pos [50 100]} 2 {:pos [64 100]}
                                3 {:pos [180 100]} 4 {:pos [194 100]}
                                5 {:pos [312 100]} 6 {:pos [326 100]}}
                        :objects {10 incoming 11 outgoing})
                 (connected 7 [[1 2] [3 4] [5 6]]))
        first-step {:reactants [[1 2]] :products [[3 4]] :arrows [10] :follow-participants? true}
        next-step {:reactants [[3 4]] :products [[5 6]] :arrows [11] :follow-participants? true}
        start (fn [drawing first-step next-step] (first (reactions/save-scheme drawing nil [first-step next-step])))
        move #(arrange/translation % #{[:nodes 3] [:nodes 4]} [0 52])
        shafts #(get-in % [:document :objects])
        nominal (shafts (move (start base first-step next-step)))
        midpoint (fn [{:keys [from to]}] (v/scale (v/translate from to) 0.5))
        reagent {:elem :O :pos (midpoint (nominal 10))}
        drawing (assoc-in base [:nodes 12] reagent)
        condition [{:atoms [12]}]
        own (assoc first-step :below condition)
        other (assoc next-step :below condition)
        carried (move (start drawing own next-step))
        shared (move (start drawing own other))
        [x y] (midpoint (nominal 11))
        frame (assoc (shapes/from-corners :rectangle [(- x 2) (- y 5)] [(+ x 2) (+ y 5)]) :filled? true)
        parked (move (start (assoc-in drawing [:objects 13] frame) first-step other))]
    (is (not= incoming (nominal 10)))
    (is (not= outgoing (nominal 11)))
    (is (= nominal (shafts carried)))
    (is (nil? (:blocked? carried)))
    (is (not= reagent (get-in carried [:document :nodes 12])))
    (let [{:keys [from to]} (nominal 10)]
      (is (not (v/segment-intersects-box? from to (drawing/bounds (:document carried) #{12} [])))))
    (is (= #{10} (:blocked-arrows shared)))
    (is (= incoming ((shafts shared) 10)))
    (is (= reagent (get-in shared [:document :nodes 12])))
    (is (= #{10 11} (:blocked-arrows parked)))
    (is (= {10 incoming 11 outgoing 13 frame} (shafts parked)))
    (is (= reagent (get-in parked [:document :nodes 12])))))

(deftest refitting-after-a-bond-edit-checks-the-captions-of-parked-shafts
  (let [incoming {:kind :arrow :from [71.2 100] :to [157.8 100]}
        outgoing {:kind :arrow :from [217.2 100] :to [304.8 100]}
        crossing {:kind :arrow :arrow-type :none :from [165 80] :to [165 120]}
        condition {:kind :text :text "Heat" :pos [205 100] :text-anchor "middle"}
        drawing (-> m/blank
                    (assoc :nodes {1 {:pos [50 100]} 2 {:pos [64 100]}
                                   3 {:pos [180 100]} 4 {:pos [194 100]}
                                   5 {:pos [312 100]} 6 {:pos [326 100]}
                                   7 {:pos [165 100]} 8 {:pos [210 100]}}
                           :objects {20 incoming 21 outgoing 22 condition})
                    (connected 30 [[1 2] [3 4] [3 7] [4 8] [5 6]]))
        [document scheme] (reactions/save-scheme drawing nil
                            [{:reactants [[1 2]] :products [[3 4 7 8]]
                              :arrows [20] :above [{:object 22}] :follow-participants? true}
                             {:reactants [[3 4 7 8]] :products [[5 6]]
                              :arrows [21] :follow-participants? true}])
        edit #(geometry/reflow-edited-participants % (m/erase-selection % #{[:bonds 32] [:bonds 33]}))
        clear (edit document)
        objects #(get-in % [:document :objects])
        blocked-input (assoc-in document [:objects 23] crossing)
        blocked (edit blocked-input)
        reversed (edit (update-in blocked-input [:schemes scheme] (comp vec reverse)))
        preexisting (edit (update-in blocked-input [:objects 23] m/transform-object #(v/translate % [-50 0])))]
    (is (nil? (:blocked? clear)))
    (is (= [172.8 100] (get-in (objects clear) [20 :to])))
    (is (= [201.2 100] (get-in (objects clear) [21 :from])))
    (is (not= condition (get (objects clear) 22)))
    (is (:blocked? blocked))
    (is (:covered-arrow? blocked))
    (is (= #{22 23} (:arrow-artwork blocked)))
    (is (= (:objects blocked-input) (objects blocked) (objects reversed)))
    (is (= (dissoc (objects preexisting) 23) (objects clear)))
    (is (= #{1 2 3 4 5 6} (set (keys (get-in blocked [:document :nodes])))))))

(deftest following-a-molecule-avoids-new-crossings-with-stationary-arrows
  (let [shaft {:kind :arrow :from [44 80] :to [143 80]}
        stationary {:kind :arrow :from [82 90] :to [82 137]}
        base (-> m/blank
                 (assoc :nodes {1 {:pos [23 80]} 2 {:pos [37 80]}
                                3 {:pos [150 80]} 4 {:pos [164 80]}}
                        :objects {7 shaft 8 stationary})
                 (connected 5 [[1 2] [3 4]]))
        [document] (reactions/save-scheme base nil
                     [{:reactants [[1 2]] :products [[3 4]] :arrows [7] :follow-participants? true}])
        move #(arrange/translation % #{[:nodes 3] [:nodes 4]} [0 60])
        blocked (move document)
        clear (move (update document :objects dissoc 8))
        drawn-crossing (assoc-in document [:objects 8 :from] [82 74])
        kept (move drawn-crossing)]
    (is (= #{8} (:arrow-artwork blocked)))
    (is (= shaft (get-in blocked [:document :objects 7])))
    (is (not= shaft (get-in clear [:document :objects 7])))
    (is (= (get-in clear [:document :objects 7]) (get-in kept [:document :objects 7])))
    (is (= (get-in drawn-crossing [:objects 8]) (get-in kept [:document :objects 8])))
    (is (= (:schemes document) (get-in kept [:document :schemes])))))

(deftest native-resaves-preserve-live-reaction-linkage
  (async done
    (let [file "test/fixtures/native/follow-reaction-molecules"
          xml (cdxml/read (fs/readFileSync (str file ".cdxml") "utf8"))
          binary (chemdraw/read (cdx/read (fs/readFileSync (str file ".cdx"))))]
      (doseq [document [xml binary]
              :let [[incoming outgoing] (first (vals (:schemes document)))
                    caption (get-in incoming [:above 0 :object])
                    items (m/molecular-items document (set (first (:products incoming))))
                    moved (arrange/translate document items [0 -8])]]
        (is (= (:products incoming) (:reactants outgoing)))
        (is (= [true true] (mapv :follow-participants? [incoming outgoing])))
        (is (= "Heat" (get-in document [:objects caption :text])))
        (is (every? #(not= (get-in document [:objects %]) (get-in moved [:objects %]))
                    (concat (:arrows incoming) (:arrows outgoing) [caption]))))
      (-> (js/Promise.all #js [(reaction-smiles/write xml) (reaction-smiles/write binary)])
          (.then (fn [values]
                   (is (= "c1ccccc1>>c1ccc2c(c1)CCC2\nc1ccc2c(c1)CCC2>>c1ccccc1" (aget values 0) (aget values 1)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest chem-draw-resave-keeps-the-edited-intermediate-and-arrow-clearances
  (async done
    (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/intermediate-edit.cdxml" "utf8"))
          restored (-> (fs/readFileSync "test/fixtures/native/intermediate-edit.cdx") cdx/read chemdraw/read)
          artwork (fn [document]
                    (let [[incoming outgoing] (first (vals (:schemes document)))
                          objects (:objects document)
                          arrows (map objects (concat (:arrows incoming) (:arrows outgoing)))
                          caption (objects (get-in incoming [:above 0 :object]))]
                      (is (= (:products incoming) (:reactants outgoing)))
                      (is (= [true true] (mapv :follow-participants? [incoming outgoing])))
                      (is (= "Heat" (:text caption)))
                      (conj (vec (mapcat (juxt :from :to) arrows)) (:pos caption))))]
      (is (every? #(< % 0.01) (map v/distance (artwork source) (artwork restored))))
      (-> (js/Promise.all #js [(reaction-smiles/write source) (reaction-smiles/write restored)])
          (.then (fn [values]
                   (is (= "c1ccccc1>>Oc1ccccc1\nOc1ccccc1>>c1ccccc1" (aget values 0) (aget values 1)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-resave-keeps-a-condition-moved-to-another-arrow
  (async done
    (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/moved-reaction-condition.cdxml" "utf8"))
          native (-> (fs/readFileSync "test/fixtures/native/moved-reaction-condition.cdx") cdx/read chemdraw/read)
          placements (fn [document]
                       (let [[first-step second-step] (first (vals (:schemes document)))
                             captions (mapv (comp (:objects document) :object) (:below second-step))]
                         (is (every? empty? [(:above first-step) (:below first-step) (:above second-step)]))
                         (is (= (:products first-step) (:reactants second-step)))
                         (is (= ["H2O" "Heat"] (mapv :text captions)))
                         (mapv :pos captions)))]
      (is (every? #(< % 0.01) (map v/distance (placements source) (placements native))))
      (-> (js/Promise.all #js [(reaction-smiles/write source) (reaction-smiles/write native)])
          (.then (fn [values]
                   (is (= "c1ccccc1>>C1CCCCC1\nC1CCCCC1>>C1CCCC1" (aget values 0) (aget values 1)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-resave-keeps-the-caption-rows-on-a-transformed-route
  (async done
    (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/transformed-reaction-route.cdxml" "utf8"))
          native (-> (fs/readFileSync "test/fixtures/native/transformed-reaction-route.cdx") cdx/read chemdraw/read)
          rows (fn [document]
                 (mapv (fn [step] (mapv #(mapv (comp (:objects document) :object) (get step %)) [:above :below]))
                       (reaction-smiles/steps document)))
          placements (fn [drawing] (mapv #(mapv (partial mapv :pos) %) (rows drawing)))]
      (is (= [[[] ["H2, Pd/C" "EtOH, 25 °C"]] [["Heat"] []]]
             (mapv #(mapv (partial mapv :text) %) (rows native))))
      (is (= (placements source) (placements native)))
      (-> (js/Promise.all #js [(reaction-smiles/write source) (reaction-smiles/write native)])
          (.then (fn [values]
                   (is (= "c1ccccc1>>C1CCCCC1\nC1CCCCC1>>C1CCCC1" (aget values 0) (aget values 1)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-resave-keeps-a-moved-plus-separated-step
  (async done
    (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/moved-esterification.cdxml" "utf8"))
          native (-> (fs/readFileSync "test/fixtures/native/moved-esterification.cdx") cdx/read)
          raw-step (first (filter #(= 0x800e (:tag %)) (source/objects native)))
          restored (chemdraw/read native)
          artwork (fn [document]
                    (let [step (first (mapcat val (:schemes document)))
                          {:keys [from to]} (get-in document [:objects (first (:arrows step))])]
                      (is (:follow-participants? step))
                      (is (= [2 2 2] (mapv #(count (% step)) [:reactants :products :pluses])))
                      {:ends [from to]
                       :pluses (mapv #(v/box-center (drawing/bounds document [] [%])) (:pluses step))}))
          before (artwork source)
          after (artwork restored)]
      (is (= [4 4] (mapv #(count (get-in raw-step [:properties %])) [0xc01 0xc02])))
      (is (every? #(< % 0.01) (map v/distance (:ends before) (:ends after))))
      (is (every? #(< % 0.5) (map v/distance (:pluses before) (:pluses after))))
      (-> (js/Promise.all #js [(reaction-smiles/write source) (reaction-smiles/write restored)])
          (.then (fn [values]
                   (is (= "CC(=O)O.CCO>>CCOC(C)=O.O" (aget values 0) (aget values 1)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest dragging-a-coproduct-separator-retains-the-native-roles-and-style
  (async done
    (let [drawn (cdxml/read (fs/readFileSync "test/fixtures/transfer/dragged-coproduct.cdxml" "utf8"))
          saved (-> (fs/readFileSync "test/fixtures/native/dragged-coproduct.cdx") cdx/read chemdraw/read)
          coordinates #(sort (map :pos (vals (:nodes %))))
          separator (fn [document]
                      (let [[incoming outgoing] (first (vals (:schemes document)))
                            [sign] (:pluses outgoing)
                            object (get-in document [:objects sign])]
                        (is (empty? (:pluses incoming)))
                        (is (= 1 (count (:pluses outgoing))))
                        (is (= (:products incoming) (:reactants outgoing)))
                        (is (= "+" (:text object)))
                        (is (= [12] (mapv :size (:runs object))))
                        (:pos object)))]
      (is (= (coordinates drawn) (coordinates saved)))
      (is (= (separator drawn) (separator saved)))
      (-> (js/Promise.all #js [(reaction-smiles/write drawn) (reaction-smiles/write saved)])
          (.then (fn [values]
                   (is (= "c1ccccc1>>C1CCCCC1\nC1CCCCC1>>C1CCCC1.c1ccccc1"
                          (aget values 0) (aget values 1)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest a-cut-splits-connected-reaction-assignments-and-keeps-imported-groups
  (let [document (assoc m/blank
                        :nodes (into {} (for [id (range 1 11)] [id {:pos [(* 14 id) 0]}]))
                        :objects {11 {:kind :arrow :from [68 0] :to [72 0]}}
                        :schemes {12 [{:id 13 :reactants [[1 2 3 4]] :products [[5 6]] :arrows [11]
                                       :above [{:atoms [7 8 9 10]}] :manual-map [[2 5] [3 6]]}]})
        connected (reduce (fn [doc [a b]] (m/connect doc a b)) document
                          [[1 2] [2 3] [3 4] [7 8] [8 9] [9 10]])
        cuts (into #{} (for [[id bond] (:bonds connected) :when (#{#{2 3} #{8 9}} (:nodes bond))] [:bonds id]))
        step (get-in (m/erase-selection connected cuts) [:schemes 12 0])]
    (is (= [[1 2] [3 4]] (:reactants step)))
    (is (= [[5 6]] (:products step)))
    (is (= [{:atoms [7 8]} {:atoms [9 10]}] (:above step)))
    (is (= [[2 5] [3 6]] (:manual-map step)))))

(deftest deleting-a-participant-keeps-the-opposite-side-and-remaining-step-assignments
  (let [document (assoc m/blank
                        :nodes {1 {:pos [30 40]} 2 {:pos [120 40]}
                                3 {:pos [210 40]} 4 {:pos [210 110]}}
                        :objects {5 {:kind :arrow :from [48 40] :to [102 40]}
                                  6 {:kind :arrow :from [138 40] :to [192 40]}
                                  7 {:kind :arrow :from [132 50] :to [194 100]}
                                  8 {:kind :text :pos [170 65] :text "Heat"}}
                        :schemes {9 [{:id 10 :reactants [[1]] :products [[2]] :arrows [5] :manual-map [[1 2]]}
                                     {:id 11 :reactants [[2]] :products [[3]] :arrows [6] :auto-map [[2 3]]}
                                     {:id 12 :reactants [[2]] :products [[4]] :arrows [7] :manual-map [[2 4]]
                                      :above [{:object 8}] :follow-participants? true}]})
        without-product (m/delete-selection document #{[:nodes 4]})
        without-intermediate (m/delete-selection document #{[:nodes 2]})
        [incoming outgoing branch] (get-in without-product [:schemes 9])
        open-steps (get-in without-intermediate [:schemes 9])]
    (is (= [10 11 12] (mapv :id [incoming outgoing branch])))
    (is (= [[1 2]] (:manual-map incoming)))
    (is (= [[2 3]] (:auto-map outgoing)))
    (is (= {:reactants [[2]] :products [] :arrows [7] :above [{:object 8}]
            :manual-map [] :follow-participants? true}
           (select-keys branch [:reactants :products :arrows :above :manual-map :follow-participants?])))
    (is (= [[[[1]] []] [[] [[3]]] [[] [[4]]]]
           (mapv (juxt :reactants :products) open-steps)))
    (is (every? #(empty? (reactions/mapped-pairs %)) open-steps))
    (is (= (:objects document) (:objects without-intermediate)))
    (is (= [10 11] (mapv :id (get-in (m/delete-selection without-product #{[:objects 7]}) [:schemes 9]))))))

(deftest transfer-restores-missing-and-duplicated-native-arrow-owners
  (let [arrow (fn [x y] {:kind :arrow :from [x y] :to [(+ 38 x) y] :arrow-type :normal})
        step (fn [id arrow left right]
               (reactions/normalize-step {:id id :arrows [arrow] :reactants left :products right}))
        input (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [60 0]} 3 {:pos [120 0]} 4 {:pos [180 0]}}
                     :objects {5 (arrow 11 0) 6 (arrow 71 0) 7 (arrow 131 0) 8 (arrow 131 5)
                               9 {:kind :text :pos [145 -12] :text "Heat"}
                               17 (arrow 131 9)}
                     :schemes {10 [(step 11 5 [[1]] [[2]]) (step 12 6 [[2]] [[3]])]
                               13 [(assoc (step 14 7 [] [[4]]) :above [{:object 9}])]
                               15 [(step 16 8 [] [[3] [4]])]})
        tree (chemdraw/write-for-transfer input)
        native (into {} (map (juxt :id identity)) (filter #(= 0x800e (:tag %)) (source/objects tree)))
        merged (fn merged [object children]
                 (if (= 0x8001 (:tag object))
                   (update object :children (fn [subtrees]
                                               (conj (filterv #(not= 0x800d (:tag %)) subtrees)
                                                     {:tag 0x800d :id 80 :properties {} :children children})))
                   (update object :children #(mapv (fn [child] (merged child children)) %))))
        summary (fn [document] (mapv #(mapv (fn [step] (dissoc step :id :follow-participants?)) (val %))
                                      (sort-by key (:schemes document))))
        saved (summary input)
        duplicate (assoc (native 14) :id 81)
        missing (merged tree (mapv native [11 12 14]))
        reassigned (merged tree (conj (mapv native [11 12 14])
                                     (-> (native 16)
                                         (assoc-in [:properties 0xc04] [17 0 0 0])
                                         (update-in [:properties 0xc02] subvec 4))))
        damaged (merged tree [(native 12) (native 11) duplicate (native 14)])
        recovered (chemdraw/read damaged)
        typed (merged tree (mapv #(cond-> (native %) (= % 11) (assoc-in [:properties 0xc00] [1 0 0 0 2 0 0 0]))
                                  [11 12 14 16]))
        shifted (fn shifted [{:keys [id] :as item}]
                  (if (= 4 id)
                    (assoc-in item [:properties 0x200] (cdx/point [181 0]))
                    (update item :children #(mapv shifted %))))]
    (is (= saved (summary (chemdraw/read tree))))
    (is (= saved (summary (cdxml/read (cdxml/write-for-transfer input)))))
    (is (= saved (summary recovered)))
    (is (= saved (summary (chemdraw/read reassigned))))
    (is (= saved (summary (chemdraw/read (cdx/read (chemdraw/write-binary recovered))))))
    (is (= 1 (count (:schemes (chemdraw/read missing)))) "A deleted link alone does not justify recovery")
    (is (= 1 (count (:schemes (chemdraw/read (shifted damaged))))) "Preserve point edits in the native drawing")
    (is (= [[1 2]] (-> (summary (chemdraw/read typed)) first first :atom-map))
        "Native atom-map edits survive where each arrow has one owner")))

(deftest chem-draw-re-saves-recover-a-molecular-reagent-assignment
  (let [path #(str "test/fixtures/" % "/ring-face-reaction-roles." %2)
        authored (cdxml/read (fs/readFileSync (path "transfer" "cdxml") "utf8"))
        tree (cdx/read (fs/readFileSync (path "native" "cdx")))
        binary (chemdraw/read tree)
        xml (cdxml/read (fs/readFileSync (path "native" "cdxml") "utf8"))
        steps #(first (vals (:schemes %)))
        roles #(mapv (fn [step] (select-keys step [:reactants :products :above :below])) (steps %))
        reagent (get-in (first (steps authored)) [:above 0 :atoms])
        [atom] reagent
        step-id (:id (first (steps binary)))
        fragment (some (fn [[id {:keys [atoms]}]] (when (= reagent atoms) id))
                       (:molecules (native-reactions/project tree binary)))
        change (fn change [object id edit]
                 (if (= id (:id object)) (edit object)
                     (update object :children #(mapv (fn [child] (change child id edit)) %))))
        moved (change tree atom #(assoc-in % [:properties 0x200]
                                          (cdx/point (update (get-in binary [:nodes atom :pos]) 1 + 4))))
        reassigned (change tree step-id #(assoc-in % [:properties 0xc06] (cdx/bytes fragment 4)))]
    (is (= [35 36 37 38 39 40] reagent))
    (doseq [document [binary xml (chemdraw/read (cdx/read (chemdraw/write-binary binary)))]]
      (is (= (roles authored) (roles document)))
      (is (= 23 (count (:nodes document)) (count (:bonds document)))))
    (is (= (set (map #(vector :nodes %) reagent))
           (:items (some #(when (= :restored-reaction-reagents (:kind %)) %) (:warnings binary)))))
    (is (empty? (:above (first (steps (chemdraw/read moved))))) "A moved reagent loses its saved placement witness")
    (let [step (first (steps (chemdraw/read reassigned)))]
      (is (empty? (:above step)) "A native side assignment takes precedence")
      (is (= [{:atoms reagent}] (:below step))))))

(deftest chem-draw-split-schemes-reopen-as-one-ordered-route
  (async done
    (let [original (cdxml/read (fs/readFileSync "test/fixtures/transfer/split-intermediate.cdxml" "utf8"))
          native (cdx/read (fs/readFileSync "test/fixtures/native/split-intermediate.cdx"))
          saved (chemdraw/read native)
          edited (update-in saved [:objects 44 :pos 1] - 1)
          binary (cdx/read (chemdraw/write-binary edited))
          reexported [(cdxml/read (cdxml/write saved))
                      (chemdraw/read binary)]
          documents (into [original saved] reexported)]
      (let [scheme-sizes (fn [tree] (sort (for [object (source/objects tree) :when (= 0x800d (:tag object))]
                                          (count (:children object)))))]
        (is (= [1 1] (scheme-sizes native)))
        (is (= [2] (scheme-sizes binary))))
      (doseq [document documents]
        (is (= 1 (count (:schemes document))))
        (let [[incoming outgoing :as steps] (first (vals (:schemes document)))]
          (is (= 2 (count steps)))
          (is (= [2 6] (sort (map count (:products incoming)))))
          (is (= (:products incoming) (:reactants outgoing)))
          (is (= [true true] (mapv :follow-participants? steps)))
          (is (= ["Heat" "Workup"] (mapv #(get-in document [:objects (get-in % [:above 0 :object]) :text]) steps)))))
      (-> (js/Promise.all (into-array (map reaction-smiles/write documents)))
          (.then (fn [values]
                   (is (= (repeat 4 "c1ccccc1>>CC.c1ccccc1\nCC.c1ccccc1>>C1CCCC1") (array-seq values)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest conflicting-route-ranks-keep-native-schemes-separate
  (let [tree (cdx/read (fs/readFileSync "test/fixtures/native/split-intermediate.cdx"))
        ambiguous (fn rewrite [object]
                    (let [tag (when (= 0x8011 (:tag object)) (apply str (map char (get-in object [:properties 0x8]))))]
                      (cond-> (update object :children #(mapv rewrite %))
                        (and (some-> tag (str/starts-with? native-reactions/step-order-tag-prefix))
                             (str/ends-with? tag "/1"))
                        (assoc-in [:properties 0x8] (text/utf8 (str/replace tag #"/1$" "/0"))))))
        document (chemdraw/read (ambiguous tree))]
    (is (= [1 1] (sort (map count (vals (:schemes document))))))))

(deftest compact-reaction-retains-its-shaft-and-links-in-a-native-resave
  (async done
    (let [source (-> (fs/readFileSync "test/fixtures/transfer/compact-reaction.cdx") cdx/read chemdraw/read)
          restored (cdxml/read (fs/readFileSync "test/fixtures/native/compact-reaction.cdxml" "utf8"))
          arrow (fn [document]
                  (let [step (first (mapcat val (:schemes document)))]
                    (is (:follow-participants? step))
                    (get-in document [:objects (first (:arrows step))])))
          before (arrow source)
          after (arrow restored)]
      (is (< 8 (v/distance (:from after) (:to after)) 11))
      (is (every? #(< (v/distance (before %) (after %)) 0.01) [:from :to]))
      (-> (js/Promise.all #js [(reaction-smiles/write source) (reaction-smiles/write restored)])
          (.then (fn [values]
                   (is (= "c1ccccc1>>Oc1ccccc1" (aget values 0) (aget values 1)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-resaves-preserve-directly-placed-conditions
  (async done
    (let [fixture "test/fixtures/native/condition-linked-route"
          source (cdxml/read (fs/readFileSync "test/fixtures/transfer/condition-linked-route.cdxml" "utf8"))
          xml (cdxml/read (fs/readFileSync (str fixture ".cdxml") "utf8"))
          binary (chemdraw/read (cdx/read (fs/readFileSync (str fixture ".cdx"))))
          conditions (fn [document]
                       (for [step (first (vals (:schemes document)))
                             role m/reaction-condition-roles
                             {:keys [object]} (role step)]
                         [role (get-in document [:objects object])]))
          baseline (map (comp :pos second) (conditions source))]
      (doseq [[document carbonate] [[xml "K₂CO₃"] [binary "K2CO3"]]]
        (let [[incoming outgoing] (first (vals (:schemes document)))
              placed (conditions document)
              caption (get-in outgoing [:below 0 :object])
              arrow (first (:arrows outgoing))
              edited (-> (assoc (editor/create document) :selection #{[:objects arrow]})
                         editor/begin-selected-condition (editor/change-caption-text "Stir") editor/apply-caption)]
          (is (= [[:above "Oxidation"] [:below carbonate]] (mapv (fn [[role caption]] [role (:text caption)]) placed)))
          (is (every? #(< % 0.006) (map v/distance baseline (map (comp :pos second) placed))))
          (is (= (:products incoming) (:reactants outgoing)))
          (is (= 3 (count (conditions (editor/document edited)))))
          (is (= (get-in document [:objects caption]) (get-in (editor/document edited) [:objects caption])))))
      (is (= [0 32 0 32] (mapv :face (:runs (second (second (conditions binary)))))))
      (-> (js/Promise.all #js [(reaction-smiles/write xml) (reaction-smiles/write binary)])
          (.then (fn [values]
                   (is (= "c1ccccc1>>Oc1ccccc1\nOc1ccccc1>>COc1ccccc1" (aget values 0) (aget values 1)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest suggests-oxidation-maps-without-replacing-manual-pairs
  (let [document (-> m/blank
                     (assoc :nodes {1 {:pos [20 40]} 2 {:pos [33 33]} 3 {:pos [46 40]} 4 {:pos [59 33] :isotope 13}
                                    5 {:pos [46 54] :elem :O} 6 {:pos [20 70] :elem :Br}
                                    22 {:pos [210 40]} 18 {:pos [197 33]} 30 {:pos [184 40]} 25 {:pos [171 33] :isotope 13}
                                    17 {:pos [184 54] :elem :O}}
                            :objects {45 {:kind :arrow :from [85 40] :to [140 40]}})
                     (connected 32 [[1 2] [2 3] [3 4] [3 5] [22 18] [18 30] [30 25] [30 17 2]]))
        step {:reactants [[1 2 3 4 5] [6]] :products [[17 18 22 25 30]] :arrows [45] :manual-map [[2 18]] :atom-map [[2 18]]}
        [document scheme] (reactions/save-scheme document nil [step])
        original (-> (editor/create document) (assoc :selection #{[:objects 45]}) editor/begin-reaction)
        draft (update original :reaction-edit edit/change edit/suggest-maps)
        updated (edit/current-step (:reaction-edit draft))
        saved (editor/finish-reaction draft true)
        drawing (editor/document saved)
        mirrors (map #(get-in % [:schemes scheme]) [(cdxml/read (cdxml/write drawing))
                                                    (chemdraw/read (cdx/read (cdx/write (chemdraw/write drawing))))
                                                    (svg/read (svg/write drawing))])]
    (is (= [[1 22] [3 30] [4 25] [5 17]] (:auto-map updated)))
    (is (= [[1 22] [2 18] [3 30] [4 25] [5 17]] (mapping/suggest document (dissoc step :manual-map :atom-map))))
    (is (= [[2 18]] (:manual-map updated)))
    (is (= (into #{[2 18]} (:auto-map updated)) (set (:atom-map updated))))
    (is (= [] (mapping/suggest document updated)))
    (is (= :atom-map (get-in draft [:reaction-edit :role])))
    (is (= "Review 4 suggested pairs. Unmapped atoms · 1 in reactants, 0 in products." (get-in draft [:reaction-edit :suggestion])))
    (is (= (dissoc document :schemes) (dissoc drawing :schemes)))
    (is (= document (editor/document (editor/finish-reaction draft false)) (editor/document (editor/undo saved))))
    (is (every? #(= (get-in drawing [:schemes scheme]) %) mirrors))))

(deftest symmetric-atoms-stay-unmapped-until-manual-pairs-disambiguate-them
  (let [left [1 2 3 4 5 6] right [16 14 12 17 13 15]
        ring #(mapv vector % (conj (subvec % 1) (first %)) (cycle [1 2]))
        document (-> m/blank
                     (assoc :nodes (zipmap (concat left right) (repeat {:elem :C})))
                     (connected 20 (concat (ring left) (ring right))))
        step {:reactants [left] :products [right]}
        anchored (assoc step :manual-map [[1 16] [2 14]])]
    (is (empty? (mapping/suggest document step)))
    (is (= [[4 17]] (mapping/suggest document (assoc step :manual-map [[1 16]]))))
    (is (= [[3 12] [4 17] [5 13] [6 15]] (mapping/suggest document anchored)))
    (is (thrown-with-msg? js/Error #"conflicting atom pairs"
                          (mapping/suggest document (assoc anchored :auto-map [[3 14]]))))))

(deftest distinct-isotopes-and-unresolved-atom-labels-stay-unmapped
  (let [document (assoc m/blank :nodes {1 {:elem :C :isotope 13} 2 {:elem :C :label "R"} 3 {:elem :Cl}
                                        4 {:elem :C :isotope 14} 5 {:elem :C} 6 {:elem :Cl}}
                        :warnings [{:feature :atom-query :items #{[:nodes 3]}}])]
    (is (empty? (mapping/suggest document {:reactants [[1] [2] [3]] :products [[4] [5] [6]]})))))

(def suggestion-document
  (assoc m/blank
         :nodes {1 {:pos [21 90] :elem :O} 2 {:pos [64 90] :elem :N}
                 3 {:pos [189 90] :elem :S} 4 {:pos [308 91] :elem :Cl}
                 5 {:pos [36 130] :elem :P} 6 {:pos [128 123] :elem :Br}}
         :objects {7 {:kind :arrow :from [215 90] :to [279 90] :arrow-type :equilibrium}
                   8 {:kind :arrow :from [90 90] :to [157 90]}
                   9 (m/plus-mark m/blank [43 90])
                   10 {:kind :text :pos [124 66] :text "Heat" :text-anchor "middle"}
                   11 {:kind :text :pos [244 64] :text "Filter" :text-anchor "middle"}
                   12 {:kind :text :pos [246 169] :text "Workup note" :text-anchor "middle"}}))

(deftest direct-role-reading-keeps-the-picked-molecules-and-requires-clear-separators
  (let [arrow (get-in suggestion-document [:objects 8])
        read (fn [document source product]
               (let [document (update document :objects dissoc 8)
                     context (suggestions/direct-context document (geometry/participant-boxes document))]
                 (suggestions/direct-roles context 8 (reactions/endpoint-roles arrow) arrow source product)))
        three (-> suggestion-document
                  (assoc-in [:nodes 13] {:pos [-34 90] :elem :Cl})
                  (assoc-in [:objects 14] (m/plus-mark m/blank [-5 90])))
        direct {:reactants [[2]] :products [[3]] :pluses []}]
    (is (= {:reactants [[1] [2]] :products [[3]] :pluses [9]}
           (read suggestion-document #{2} #{3})))
    (is (= (assoc direct :reactants [[1]]) (read suggestion-document #{1} #{3})))
    (is (= direct (read (assoc-in suggestion-document [:nodes 13] {:pos [22 91] :elem :F}) #{2} #{3})))
    (is (= {:reactants [[13] [1] [2]] :products [[3]] :pluses [14 9]} (read three #{2} #{3})))
    (is (= direct (read (assoc-in suggestion-document [:objects 9 :pos] [63 90]) #{2} #{3})))
    (is (= direct (read (assoc-in suggestion-document [:objects 9 :pos] [43 119]) #{2} #{3})))
    (is (= direct (read (assoc-in suggestion-document [:objects 13] {:kind :arrow :from [46 90] :to [60 90]}) #{2} #{3})))))

(deftest read-a-plus-beside-a-grouped-arrow-end
  (let [document (-> suggestion-document
                     (update :objects dissoc 8)
                     (assoc-in [:nodes 13] {:pos [77 90] :elem :Na :charge 1}))
        arrow (get-in suggestion-document [:objects 8])
        context (edit/direct-link-context document)
        preview (edit/preview-direct-link document context 8 arrow #{2 13} #{3})]
    (is (nil? (:error preview)))
    (is (= {:reactants [[1] [2 13]] :products [[3]] :pluses [9]}
           (select-keys (:roles preview) [:reactants :products :pluses])))
    (is (= "Choose a different participant at each arrow end"
           (:error (edit/preview-direct-link document context 8 arrow #{2 13} #{13}))))))

(deftest suggested-conditions-follow-the-curved-shaft
  (let [arrow (arrows/set-handle {:kind :arrow :from [60 90] :to [150 90]} :bend [105 114])
        document (assoc m/blank
                        :nodes {1 {:pos [40 90] :elem :O} 2 {:pos [170 90] :elem :N}}
                        :objects {3 arrow
                                  4 {:kind :text :pos [105 107] :text "Heat" :text-anchor "middle"}
                                  5 {:kind :text :pos [105 133] :text "Cool" :text-anchor "middle"}
                                  6 {:kind :text :pos [105 117] :text "Crosses the shaft" :text-anchor "middle"}})
        propose (fn [doc scope] (first (suggestions/propose doc scope [{:arrows [3]}])))
        expected {:reactants [[1]] :products [[2]] :pluses [] :above [{:object 4}] :below [{:object 5}]}]
    (is (= expected (propose document (m/all-items document))))
    (is (= (assoc expected :below [])
           (propose document #{[:nodes 1] [:nodes 2] [:objects 3] [:objects 4]})))
    (is (nil? (propose (assoc-in document [:objects 3 :anchors :from] {:item [:nodes 1]}) (m/all-items document))))))

(deftest retrosynthetic-roles-follow-the-chevron-through-linking-and-layout
  (let [document (assoc-in suggestion-document [:objects 8 :arrow-type] :retrosynthetic)
        arrow (get-in document [:objects 8])
        step {:arrows [8] :reactants [[3]] :products [[1] [2]] :pluses [9] :above [{:object 10}] :below [{:atoms [6]}]}
        reading (first (suggestions/propose document (m/all-items document) [{:arrows [8]}]))
        direct (suggestions/direct-context (update document :objects dissoc 8) (geometry/participant-boxes document))
        linked (first (reactions/save-scheme document 15 [(assoc step :follow-participants? true)]))
        arranged (layout/arrange-reaction linked (get-in linked [:schemes 15]))
        poses (fn [doc id] (mapv first ((juxt :from :to) (get-in doc [:objects id]))))
        extension (extension/prepare linked #{[:objects 8]} :precursor)
        preview (extension/preview extension nil false)
        extended (extension/place extension preview)]
    (is (= (dissoc step :arrows) reading))
    (is (= (select-keys step [:reactants :products :pluses])
           (suggestions/direct-roles direct 8 (reactions/endpoint-roles arrow) arrow #{2} #{3})))
    (is (= step (geometry/selected-reaction-step document #{[:objects 8] [:objects 9] [:objects 10]
                                                    [:nodes 1] [:nodes 2] [:nodes 3] [:nodes 6]})))
    (is (apply < (poses arranged 8)))
    (is (= (:schemes linked) (:schemes arranged)))
    (is (< (first (get-in arranged [:nodes 2 :pos])) (first (poses arranged 8))))
    (is (> (first (get-in arranged [:nodes 3 :pos])) (second (poses arranged 8))))
    (is (= :retrosynthetic (get-in preview [:arrow :arrow-type])))
    (is (= [[3]] (get-in extended [:document :schemes 15 0 :products])))
    (is (= [(:copy extended)] (get-in extended [:document :schemes 15 0 :reactants])))
    (let [mixed (layout/arrange-reaction linked [{:arrows [7] :reactants [[4]] :products [[3]]}
                                                step])]
      (is (apply < (poses mixed 7)))
      (is (apply > (poses mixed 8)))
      (is (< (first (get-in mixed [:nodes 3 :pos])) (second (poses mixed 8))))
      (is (> (first (get-in mixed [:nodes 2 :pos])) (first (poses mixed 8)))))))

(deftest editing-the-chevron-end-replaces-the-precursor-and-retains-the-bend
  (let [arrow (arrows/set-handle {:kind :arrow :arrow-type :retrosynthetic :from [35 48] :to [117 48]}
                                 :bend [75 32])
        document (assoc m/blank :nodes {1 {:pos [10 48] :elem :O}
                                       2 {:pos [140 48] :elem :N}
                                       3 {:pos [140 135] :elem :S}}
                                :objects {4 arrow})
        [document id] (reactions/save-scheme document nil [{:arrows [4] :reactants [[2]] :products [[1]]
                                                           :follow-participants? true}])
        {:keys [document highlights error]} (geometry/retarget-end document (geometry/reaction-end document 4 :to) #{3})
        step #(first (get-in % [:schemes id]))
        reopened (cdxml/read (cdxml/write document))
        reopened-arrow (get-in reopened [:objects (first (:arrows (step reopened)))])]
    (is (nil? error))
    (is (= [[1]] (:products (step document))))
    (is (= [[3]] (:reactants (step document))))
    (is (= [:product :reactant] (mapv :kind highlights)))
    (is (= (select-keys (step document) [:reactants :products :follow-participants?])
           (select-keys (step reopened) [:reactants :products :follow-participants?])))
    (is (= :retrosynthetic (:arrow-type reopened-arrow)))
    (is (not (zero? (get-in reopened-arrow [:arc :angle]))))))

(deftest carrying-atom-pairs-through-an-intermediate-keeps-the-original-correspondence
  (let [isotope {:elem :O :isotope 18}
        oxygen {:elem :O}
        document (assoc m/blank :nodes {1 isotope 2 oxygen 3 isotope 4 oxygen 5 isotope 6 oxygen})
        upstream {:reactants [[1] [2]] :products [[3 4]]}
        downstream {:reactants [[3 4]] :products [[5] [6]]}
        split #(mapping/through-intermediate document % upstream downstream)
        lost {:upstream [] :downstream [] :unresolved 2}]
    (is (= {:upstream [[1 3] [2 4]] :downstream [[3 5] [4 6]] :unresolved 0}
           (split {:atom-map [[1 5] [2 6]] :manual-map [[1 5]]})))
    (is (= lost (split {:manual-map [[1 6] [2 5]]})))
    (is (= lost (split {:atom-map [[1 5]] :manual-map [[2 5]]})))
    (is (nil? (split {})))))

(deftest inserting-an-intermediate-keeps-separators-roles-and-later-steps
  (doseq [type [:normal :retrosynthetic]]
    (let [[from to] (if (= type :retrosynthetic) [[221 60] [99 60]] [[99 60] [221 60]])
          style {:line-width 1.05 :color "#784F86"}
          drawing (assoc m/blank
                         :nodes {1 {:pos [20 60]} 2 {:pos [82 60]} 3 {:pos [238 60]}
                                 4 {:pos [310 60]} 5 {:pos [149 130]} 6 {:pos [400 60]}}
                         :objects {10 {:kind :arrow :arrow-type type :from from :to to :style style}
                                   11 {:kind :arrow :from [327 60] :to [383 60]}
                                   12 (m/plus-mark m/blank [51 60])
                                   13 (m/plus-mark m/blank [274 60])
                                   14 {:kind :text :text "First stage" :pos [159 48]}})
          [base scheme] (reactions/save-scheme drawing nil
                           [{:arrows [10] :reactants [[1] [2]] :products [[3] [4]]
                             :above [{:object 14}] :pluses [12 13] :atom-map [[1 3] [2 4]]}
                            {:arrows [11] :reactants [[4]] :products [[6]] :atom-map [[4 6]]}])
          [before later] (get-in base [:schemes scheme])
          target (geometry/prepare-step-edit base 10)
          {updated :document new-arrow :arrow error :error notice :mapping-notice}
          (geometry/insert-intermediate base target #{5})
          [first-step inserted final-step] (get-in updated [:schemes scheme])
          obstructed (assoc-in base [:nodes 7] {:elem :Cl :pos [194 95]})
          blocked (geometry/insert-intermediate obstructed (geometry/prepare-step-edit obstructed 10) #{5})
          ambiguous (assoc-in base [:objects 12 :pos] [162 60])
          unplaced (geometry/insert-intermediate ambiguous (geometry/prepare-step-edit ambiguous 10) #{5})]
      (is (nil? error))
      (is (= (:id before) (:id first-step)))
      (is (= [[1] [2]] (:reactants first-step)))
      (is (= [[5]] (:products first-step) (:reactants inserted)))
      (is (= [[3] [4]] (:products inserted)))
      (is (= [12] (:pluses first-step)))
      (is (= [13] (:pluses inserted)))
      (is (= [{:object 14}] (:above first-step)))
      (is (empty? (:above inserted)))
      (is (empty? (mapcat reactions/mapped-pairs [first-step inserted])))
      (is (= "2 atom pairs to remap" notice))
      (is (= later final-step))
      (is (= (:nodes base) (:nodes updated)))
      (doseq [id [11 12 13]]
        (is (= (get-in base [:objects id]) (get-in updated [:objects id]))))
      (is (= type (get-in updated [:objects new-arrow :arrow-type])))
      (is (= style (get-in updated [:objects new-arrow :style])))
      (is (re-find #"Another molecule" (:error blocked)))
      (is (nil? (:document blocked)))
      (is (re-find #"each linked plus sign" (:error unplaced)))
      (is (nil? (:document unplaced))))))

(deftest unlinking-a-participant-keeps-artwork-and-other-steps
  (let [document (assoc m/blank
                        :nodes {1 {:pos [20 60]} 2 {:pos [82 60]} 3 {:pos [238 60]}
                                4 {:pos [310 60]} 5 {:pos [400 60]}}
                        :objects {10 {:kind :arrow :from [99 60] :to [221 60]}
                                  11 {:kind :arrow :from [327 60] :to [383 60]}
                                  12 (m/plus-mark m/blank [51 60])
                                  13 (m/plus-mark m/blank [274 60])
                                  14 {:kind :text :text "Heat" :pos [160 46]}})
        [base scheme] (reactions/save-scheme document nil
                         [{:arrows [10] :reactants [[1] [2]] :products [[3] [4]]
                           :above [{:object 14}] :pluses [12 13]
                           :manual-map [[1 4]] :auto-map [[2 3]] :follow-participants? true}
                          {:arrows [11] :reactants [[4]] :products [[5]] :atom-map [[4 5]] :follow-participants? true}])
        unlink (fn [id atom]
                 (geometry/unlink-participant base (geometry/prepare-step-edit base id :unlink-participant) #{atom}))
        path [:schemes scheme]
        cases [[1 :reactants 2 12 13 [2 3] false]
               [2 :reactants 1 12 13 [1 4] true]
               [4 :products 3 13 12 [2 3] false]
               [3 :products 4 13 12 [1 4] true]]]
    (doseq [[removed lane kept detached attached pair manual?] cases]
      (let [{:keys [document role detached-boxes] manual :manual?} (unlink 10 removed)
            [step later] (get-in document path)]
        (is (= lane role))
        (is (= [[kept]] (step lane)))
        (is (= [detached] (keys detached-boxes)))
        (is (= [attached] (:pluses step)))
        (is (= [pair] (reactions/mapped-pairs step)))
        (is (= manual? manual))
        (is (= (not manual?) (boolean (:follow-participants? step))))
        (is (= [{:object 14}] (:above step)))
        (is (= (get-in base (conj path 1)) later))
        (is (= (:nodes base) (:nodes document)))
        (is (= (:objects base) (:objects document)))))
    (let [{:keys [document error]} (unlink 10 5)]
      (is (nil? document))
      (is (= "Choose a reactant or product assigned to this step" error)))
    (doseq [[removed role remaining] [[4 :reactants 5] [5 :products 4]]]
      (let [{:keys [document open-end?]} (unlink 11 removed)
            [earlier step] (get-in document path)
            opposite (if (= role :reactants) :products :reactants)
            target (geometry/prepare-step-edit document 11 :unlink-participant)
            rejected (geometry/unlink-participant document target #{remaining})]
        (is open-end?)
        (is (= {:role role :atoms [removed]} (:detached-participant step)))
        (is (empty? (step role)))
        (is (= [[remaining]] (step opposite)))
        (is (empty? (reactions/mapped-pairs step)))
        (is (:follow-participants? step))
        (is (= (get-in base (conj path 0)) earlier))
        (is (= (:nodes base) (:nodes document)))
        (is (= (:objects base) (:objects document)))
        (is (= "Keep at least one reactant or product in the step" (:error rejected)))
        (is (nil? (:document rejected)))))))

(deftest reconnecting-a-shared-intermediate-keeps-other-maps-and-is-atomic
  (let [drawing (assoc m/blank
                       :nodes {1 {:pos [20 60]} 2 {:pos [100 60]} 3 {:pos [190 60]}
                               4 {:pos [100 150]} 5 {:pos [280 60]}}
                       :objects {10 {:kind :arrow :from [36 60] :to [85 60]}
                                 11 {:kind :arrow :arrow-type :retrosynthetic :from [174 60] :to [116 60]}
                                 12 {:kind :arrow :from [207 60] :to [265 60]}
                                 13 {:kind :text :text "Heat" :pos [55 48]}
                                 14 {:kind :text :text "Cool" :pos [142 48]}})
        [base scheme] (reactions/save-scheme drawing nil
                         [{:arrows [10] :reactants [[1]] :products [[2]]
                           :above [{:object 13}] :atom-map [[1 2]] :manual-map [[1 2]]}
                          {:arrows [11] :reactants [[2]] :products [[3]]
                           :above [{:object 14}] :atom-map [[2 3]] :auto-map [[2 3]]}
                          {:arrows [12] :reactants [[3]] :products [[5]]
                           :atom-map [[3 5]] :manual-map [[3 5]]}])
        path [:schemes scheme]
        target (geometry/reaction-end base 10 :to)
        {changed :document :keys [route-count error cleared-pairs]} (geometry/retarget-end base target #{4} :route)
        [first-step second-step third-step] (get-in changed path)
        blocked (assoc-in base [:nodes 6] {:elem :Cl :pos [143 107]})
        failed (geometry/retarget-end blocked (geometry/reaction-end blocked 10 :to) #{4} :route)
        single (geometry/retarget-end blocked (geometry/reaction-end blocked 10 :to) #{4})]
    (is (nil? error))
    (is (= 2 route-count))
    (is (= 2 cleared-pairs))
    (is (= (:nodes base) (:nodes changed)))
    (is (= (get-in base (conj path 2)) third-step))
    (is (= [[4]] (:products first-step) (:reactants second-step)))
    (is (= [[1]] (:reactants first-step)))
    (is (= [[3]] (:products second-step)))
    (is (= (:id (get-in base (conj path 1))) (:id second-step)))
    (is (empty? (mapcat reactions/mapped-pairs [first-step second-step])))
    (is (= [[3 5]] (reactions/mapped-pairs third-step)))
    (is (= :retrosynthetic (get-in changed [:objects 11 :arrow-type])))
    (is (= (get-in base [:objects 12]) (get-in changed [:objects 12])))
    (doseq [id [10 11 13 14]] (is (not= (get-in base [:objects id]) (get-in changed [:objects id]))))
    (is (= (get-in base (conj path 0 :above)) (:above first-step)))
    (is (= (get-in base (conj path 1 :above)) (:above second-step)))
    (is (nil? (:error single)))
    (is (= 1 (:cleared-pairs single)))
    (is (re-find #"Another molecule is between" (:error failed)))
    (is (identical? blocked (:document failed)))))

(deftest reconnecting-by-a-counterion-keeps-each-steps-other-groups
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/retarget-grouped-start.cdxml" "utf8"))
        [[scheme [incoming outgoing]] [supply [supplier]]] (sort-by key (:schemes document))
        old (first (:products incoming))
        replacement (first (:products supplier))
        ion (fn [element] (some (fn [[id node]] (when (= element (:elem node)) id)) (:nodes document)))
        sodium (ion :Na)
        lithium (ion :Li)
        extra (m/next-id document)
        ;; The other end of the outgoing shaft is also a disconnected participant.
        ester (conj (first (:products outgoing)) extra)
        document (-> document
                     (assoc-in [:nodes extra] {:elem :Cl :charge -1 :pos [395 75]})
                     (assoc-in [:schemes scheme 1 :products] [ester]))
        incoming-id (first (:arrows incoming))
        outgoing-id (first (:arrows outgoing))
        retarget #(geometry/retarget-end %1 (geometry/reaction-end %1 incoming-id :to) %2 %3)
        kept (retarget document #{sodium} :step)
        {updated :document :keys [error route-count]} (retarget document #{lithium} :route)
        [first-step second-step] (get-in updated [:schemes scheme])
        shaft (get-in updated [:objects outgoing-id])
        blocked (assoc-in document [:nodes (inc extra)]
                          {:elem :Cl :pos (curves/interpolate (:from shaft) (:to shaft) 0.5)})
        failed (retarget blocked #{lithium} :route)]
    (is (some #{sodium} old))
    (is (some #{lithium} replacement))
    (is (:unchanged? kept))
    (is (= document (:document kept)))
    (is (nil? error))
    (is (= 2 route-count))
    (is (= [replacement] (:products first-step)))
    (is (some #{replacement} (:reactants second-step)))
    (is (= [ester] (:products second-step)))
    (is (= [supplier] (get-in updated [:schemes supply])))
    (is (= (:nodes document) (:nodes updated)))
    (is (re-find #"Could not reconnect the route" (:error failed)))
    (is (identical? blocked (:document failed)))))

(deftest reconnecting-an-outer-role-respaces-its-plus-sign
  (let [drawing (assoc m/blank
                       :nodes {1 {:pos [20 62]} 2 {:pos [98 62]} 3 {:pos [230 62]}
                               4 {:pos [98 142]} 5 {:pos [151 62]}}
                       :objects {10 {:kind :arrow :from [36 62] :to [83 62]}
                                 11 {:kind :arrow :from [166 62] :to [215 62]}
                                 12 (m/plus-mark m/blank [124.5 62])
                                 13 {:kind :text :text "Cool" :pos [187 54]}})
        [base scheme] (reactions/save-scheme drawing nil
                         [{:arrows [10] :reactants [[1]] :products [[2]]}
                          {:arrows [11] :reactants [[2] [5]] :products [[3]]
                           :above [{:object 13}] :pluses [12] :atom-map [[5 3]]}])
        {changed :document :keys [route-count error]} (geometry/retarget-end base (geometry/reaction-end base 10 :to) #{4} :route)
        second-step (get-in changed [:schemes scheme 1])
        outgoing (geometry/reaction-end base 11 :from)
        co-reactant (geometry/replacement-target base outgoing #{2})
        from-co-reactant (geometry/retarget-end base co-reactant #{4} :route)
        local (geometry/retarget-end base co-reactant #{4})
        same (geometry/retarget-end base co-reactant #{2})]
    (is (nil? error))
    (is (= 2 route-count))
    (is (= [[4] [5]] (:reactants second-step)))
    (is (= [[5 3]] (:atom-map second-step)))
    (is (= [12] (:pluses second-step)))
    (is (= (get-in base [:objects 11]) (get-in changed [:objects 11])))
    (is (= (get-in base [:objects 13]) (get-in changed [:objects 13])))
    (is (> (get-in changed [:objects 12 :pos 1]) 90))
    (is (= #{#{2} #{5}} (set (keys (geometry/replacement-sources outgoing)))))
    (is (nil? (geometry/replacement-target base outgoing #{3})))
    (is (= changed (:document from-co-reactant)))
    (is (= #{#{4} #{5}} (into #{} (map :item) (filter #(= :reactant (:kind %)) (:highlights local)))))
    (is (= second-step (get-in (:document local) [:schemes scheme 1])))
    (is (= (get-in base [:schemes scheme 0]) (get-in (:document local) [:schemes scheme 0])))
    (is (:unchanged? same))
    (is (identical? base (:document same)))))

(deftest native-resaves-keep-the-chemical-order-of-a-retrosynthetic-route
  (async done
    (let [root "test/fixtures/"
          name "linked-retrosynthetic-route"
          filename (fn [folder extension] (str root folder "/" name "." extension))
          read-xml #(cdxml/read (fs/readFileSync (filename % "cdxml") "utf8"))
          [original & restored :as documents]
          [(read-xml "transfer") (read-xml "native")
           (-> (fs/readFileSync (filename "native" "cdx")) cdx/read chemdraw/read)]
          roles (fn [document] (mapv #(select-keys % [:reactants :products :follow-participants?])
                                    (reaction-smiles/steps document)))
          shafts (fn [document] (mapv #(get-in document [:objects (first (:arrows %))])
                                      (reaction-smiles/steps document)))
          chemistry "C1CCCC1>>C1CCCCC1\nC1CCCCC1>>c1ccccc1"]
      (doseq [document restored]
        (is (= (roles original) (roles document)))
        (doseq [[before after] (map vector (shafts original) (shafts document))]
          (is (= :retrosynthetic (:arrow-type after)))
          (doseq [end [:from :to]]
            (is (< (v/distance (end before) (end after)) 0.005)))))
      (-> (js/Promise.all (into-array (map reaction-smiles/write documents)))
          (.then (fn [results] (is (= (repeat 3 chemistry) (seq results))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest gap-ends-pick-nearby-unambiguous-molecules-along-the-shaft
  (let [boxes {#{1} [10 10 24 24] #{2} [60 10 74 24]}
        near (fn [boxes endpoint opposite] (geometry/participant-beyond boxes 14 endpoint opposite))]
    (is (= #{1} (near (assoc boxes #{3} [31 20 44 31]) [40 17] [51 17])))
    (is (= #{2} (near boxes [51 17] [40 17])))
    (is (= #{1} (near boxes [40 33] [60 53])))
    (is (nil? (near boxes [52 17] [65 17])))
    (is (nil? (near boxes [40 17] [51 29])))
    (is (nil? (near (assoc boxes #{3} [10 8 25 21]) [40 17] [51 17])))
    (is (= #{1} (near (assoc boxes #{3} [2 10 18 24]) [40 17] [51 17])))))

(deftest a-long-gap-drag-needs-two-clear-outward-matches
  (let [boxes {#{1} [10 10 24 24] #{2} [160 10 174 24]}
        tail [55 17]
        head [125 17]
        pick (fn [boxes from to]
               (geometry/participants-across-gap boxes 14 from to (constantly true)))]
    (is (= [#{1} #{2}] (pick boxes tail head)))
    (is (= [#{2} #{1}] (pick boxes head tail)))
    (is (nil? (pick {#{1} (boxes #{1})} tail head)))
    (is (nil? (pick boxes [72 17] [108 17])))
    (is (nil? (pick boxes [55 27] [125 27])))
    (is (nil? (pick (assoc boxes #{3} [162 11 170 22]) tail head)))
    (is (nil? (pick (assoc boxes #{2} [172 10 186 24]) tail head)))
    (is (nil? (geometry/participants-across-gap boxes 14 tail head
                 (fn [atoms _ _] (= atoms #{2})))))))

(deftest native-resave-of-a-route-drawn-in-the-gaps-keeps-both-shafts
  (doseq [[name format] [["arrows-in-gaps" :cdxml] ["arrows-in-wide-gaps" :cdx]]
          :let [browser (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
                stem (str "test/fixtures/native/" name)
                native (if (= :cdx format)
                         (-> (fs/readFileSync (str stem ".cdx")) cdx/read chemdraw/read)
                         (cdxml/read (fs/readFileSync (str stem ".cdxml") "utf8")))
                endpoints (fn [document]
                            (mapv (fn [step]
                                    (mapv (juxt :from :to) (map (:objects document) (:arrows step))))
                                  (reaction-smiles/steps document)))]]
    (doseq [document [browser native]
            :let [[first-step second-step & rest] (reaction-smiles/steps document)]]
      (is (empty? rest))
      (is (= [6 6 5] (mapv #(count (first %)) [(:reactants first-step) (:products first-step) (:products second-step)])))
      (is (= (:products first-step) (:reactants second-step)))
      (is (empty? (:above first-step)))
      (is (= ["EtOH"] (mapv #(get-in document [:objects (:object %) :text]) (:above second-step)))))
    (is (= (endpoints browser) (endpoints native)))
    (is (= (set (keys (:nodes browser))) (set (keys (:nodes native)))))
    (is (every? (fn [[id node]] (< (v/distance (:pos node) (get-in native [:nodes id :pos])) 0.006))
                (:nodes browser)))))

(deftest direct-curved-reaction-reopens-with-the-two-authored-steps
  (let [stem "test/fixtures/native/direct-curved-reaction"
        browser (cdxml/read (fs/readFileSync "test/fixtures/transfer/direct-curved-reaction.cdxml" "utf8"))
        reopened [(-> (fs/readFileSync (str stem ".cdx")) cdx/read chemdraw/read)
                  (cdxml/read (fs/readFileSync (str stem ".cdxml") "utf8"))]
        arrow-of (fn [document step] (get-in document [:objects (first (:arrows step))]))
        authored (reaction-smiles/steps browser)
        roles #(select-keys % [:reactants :products :follow-participants?])]
    (doseq [document reopened
            :let [[a b :as steps] (reaction-smiles/steps document)]]
      (is (= 2 (count steps) (count (:objects document))))
      (is (= (:products a) (:reactants b)))
      (is (= (mapv roles authored) (mapv roles steps)))
      (is (= 17 (count (:nodes document)) (count (:bonds document))))
      (doseq [[expected actual] (map vector authored steps)
              :let [before (arrow-of browser expected) after (arrow-of document actual)]]
        (is (= 87.2 (get-in before [:arc :angle]) (get-in after [:arc :angle])))
        (doseq [end [:from :to]]
          (is (< (v/distance (end before) (end after)) 0.008)))))))

(deftest drawing-an-arrow-only-adopts-clear-unclaimed-conditions
  (let [document (assoc m/blank
                        :nodes {1 {:pos [10 55]} 2 {:pos [144 55]} 3 {:pos [103 42] :elem :N}
                                4 {:pos [10 25]} 5 {:pos [144 25]}}
                        :objects {6 {:kind :text :pos [54 49] :text "EtOH"}
                                  7 {:kind :text :pos [52 75] :text "Heat"}
                                  8 {:kind :text :pos [86 44] :text "Both"}
                                  9 {:kind :text :pos [87 49] :text "Owned"}
                                  10 {:kind :text :pos [55 58] :text "On shaft"}
                                  11 {:kind :text :pos [116 49] :text "Outside"}
                                  12 {:kind :arrow :from [30 25] :to [126 25]}}
                        :schemes {13 [{:id 14 :arrows [12] :reactants [[4]] :products [[5]] :above [{:object 9}]}]})
        arrow {:kind :arrow :from [30 55] :to [126 55]}
        expected #{{:role :above :entry {:object 6}} {:role :above :entry {:atoms [3]}} {:role :below :entry {:object 7}}}
        read (fn [document arrow roles]
               (into #{} (map #(select-keys % [:role :entry]))
                     (geometry/new-arrow-conditions document
                                                    (geometry/new-arrow-condition-context document (geometry/participant-boxes document))
                                                    arrow roles)))]
    (is (= expected (read document arrow {:reactants [[1]] :products [[2]]})))
    (is (= expected (read document (assoc arrow :from (:to arrow) :to (:from arrow)) {:reactants [[2]] :products [[1]]})))
    (is (= (disj expected {:role :above :entry {:atoms [3]}})
           (read document arrow {:reactants [[1] [3]] :products [[2]]})))
    (is (= (conj expected {:role :above :entry {:object 8}} {:role :above :entry {:object 9}})
           (read (dissoc document :schemes) arrow {:reactants [[1]] :products [[2]]})))))

(deftest a-new-curved-shaft-adopts-clear-entries-on-their-local-side
  (let [arrow (arrows/set-handle {:kind :arrow :from [24 40] :to [144 40]} :bend [84 76])
        path (curves/samples (arrows/path arrow))
        [x y] (apply min-key #(abs (- (first %) 44)) path)
        shoulder [(- x 2) (+ y 8) (+ x 2) (+ y 13)]
        document (assoc m/blank :style m/reference-style)
        context {:conditions [{:entry {:object 1} :box [78 58 89 64]}
                              {:entry {:atoms [2]} :box shoulder}
                              {:entry {:object 3} :box [80 72 88 77]}
                              {:entry {:object 4} :box [16 45 28 52]}]}
        roles #(into #{} (map (juxt :role :entry)) (geometry/new-arrow-conditions document context % {}))]
    (is (= #{[:above {:object 1}] [:below {:atoms [2]}]} (roles arrow)))
    (is (= (roles arrow) (roles (arrows/reverse-direction arrow))))))

(deftest a-condition-drop-uses-the-clear-row-inside-a-bow
  (let [arrow (arrows/set-handle {:kind :arrow :from [24 65] :to [136 65]} :bend [80 27])
        document (assoc m/blank :style m/reference-style
                        :nodes {3 {:pos [80 110] :elem :O}}
                        :objects {1 arrow 2 {:kind :text :pos [20 110] :text "Heat"}}
                        :schemes {4 [{:id 5 :arrows [1]}]})
        barrier (assoc (shapes/from-corners :rectangle [64 39] [96 72]) :filled? true)
        blocked (assoc-in document [:objects 6] barrier)
        drop-at (fn [document entry point]
                  (let [drag (geometry/condition-drag document entry)]
                    (geometry/condition-drop document drag (v/displacement (:center drag) point) point 4)))
        caption {:object 2}
        reagent {:atoms #{3}}
        caption-drop (drop-at document caption [86 35])
        reagent-drop (drop-at document reagent [86 35])
        around (drop-at blocked caption [80 35])
        caption-box (drawing/bounds (:document caption-drop) [] [2])
        reagent-box (drawing/bounds (:document reagent-drop) [3] [])
        fallback-box (drawing/bounds (:document around) [] [2])]
    (is (= [1 :below] ((juxt :arrow :role) caption-drop) ((juxt :arrow :role) reagent-drop)))
    (doseq [[_ top _ bottom :as bounds] [caption-box reagent-box]]
      (is (< 27 top bottom 65))
      (is (< 83 (first (v/box-center bounds)) 91)))
    (is (= [{:object 2}] (get-in caption-drop [:document :schemes 4 0 :below])))
    (is (= [{:atoms [3]}] (get-in reagent-drop [:document :schemes 4 0 :below])))
    (is (> (second fallback-box) 72))
    (is (= barrier (get-in around [:document :objects 6])))))

(deftest a-revised-condition-clears-the-local-shaft-or-uses-the-standard-row
  (let [arrow (arrows/set-handle {:kind :arrow :from [24 65] :to [136 65]} :bend [80 27])
        base (assoc m/blank :style m/reference-style :objects {1 arrow})
        short (geometry/place-condition base 1 :below {:kind :text :text "Heat" :text-anchor "middle"} nil [80 27])
        document (assoc-in base [:objects 2] short)
        [document] (reactions/save-scheme document nil [{:arrows [1] :below [{:object 2}]}])
        target (geometry/editable-condition document 2)
        refit #(geometry/refit-caption document 2 (assoc short :text %) target)
        wide (refit "Warm in EtOH")
        spanning (refit "Warm in EtOH and add H2O before workup")
        bounds #(drawing/bounds (assoc-in document [:objects 2] %) [] [2])
        [_ top _ bottom :as box] (bounds wide)
        intersects? (fn [box] (some #(drawing/ink-contact? % {:box box}) (drawing/arrow-paint-regions document arrow)))]
    (is (= short (refit "Heat")))
    (is (< (second (bounds short)) top bottom 65))
    (is (= (first (:pos short)) (first (:pos wide))))
    (is (not (intersects? box)))
    (is (> (second (bounds spanning)) 65))
    (is (not (intersects? (bounds spanning))))))

(deftest transformation-keeps-conditions-on-the-local-side-of-a-curved-shaft
  (let [pivot [88 65]
        arrow (arrows/set-handle {:kind :arrow :from [24 65] :to [152 65]} :bend [88 23])
        base (assoc m/blank :style m/reference-style :objects {1 arrow})
        caption (geometry/place-condition base 1 :below {:kind :text :text "Heat in EtOH" :text-anchor "middle"} nil [88 23])
        artwork (assoc-in base [:objects 2] caption)
        [document scheme] (reactions/save-scheme artwork nil [{:arrows [1] :below [{:object 2}]}])
        items (m/all-items document)
        box #(drawing/bounds % [] [2])
        ink (fn [doc] (drawing/arrow-paint-regions doc (get-in doc [:objects 1])))
        touches? (fn [doc] (some #(drawing/ink-contact? % {:box (box doc)}) (ink doc)))
        roles #(get-in % [:schemes scheme 0])
        scaled (arrange/scale document items 0.65 pivot)
        small (arrange/scale document items 0.25 pivot)
        reflected (arrange/reflect document items :y)]
    (is (not (touches? document)))
    (is (< (nth (box scaled) 3) 65))
    (is (not (touches? scaled)))
    (is (= [{:object 2}] (:below (roles scaled))))
    (is (> (second (box small)) 65))
    (is (not (touches? small)))
    (is (= [{:object 2}] (:above (roles reflected))))
    (is (not (touches? reflected)))
    (is (< (second (get-in reflected [:objects 1 :from])) (second (box reflected))))))

(deftest bending-a-shaft-keeps-separate-contacts-for-a-caption-and-reagent
  (let [arrow (arrows/set-handle {:kind :arrow :from [24 65] :to [152 65]} :bend [88 23])
        site (fn [curve x]
               (apply min-key #(abs (- x (first %))) (curves/samples (arrows/path curve))))
        base (assoc m/blank :style m/reference-style :objects {1 arrow}
                     :nodes {3 {:pos [94 110]} 4 {:pos [108.4 110] :elem :O}}
                     :bonds {5 {:nodes [3 4] :order 1}})
        text {:kind :text :text "Δ" :text-anchor "middle"}
        caption (geometry/place-condition base 1 :below text nil (site arrow 49))
        [doc scheme] (reactions/save-scheme (assoc-in base [:objects 2] caption) nil
                                            [{:arrows [1] :below [{:object 2}]}])
        document (geometry/place-imported-reagent doc {:arrow 1 :role :below :path [:schemes scheme 0]
                                                       :contact (site arrow 93)} #{3 4})
        updated (arrows/set-handle arrow :bend [88 7])
        bent (geometry/update-arrow document 1 updated true)
        paint (drawing/arrow-paint-regions bent updated)
        role #(get-in % [:schemes scheme 0 :below])
        position (fn [doc id] (get-in doc [:nodes id :pos]))]
    (is (= [{:object 2} {:atoms [3 4]}] (role document) (role bent)))
    (is (= (get-in document [:bonds 5]) (get-in bent [:bonds 5])))
    (is (< (v/distance (v/displacement (position document 3) (position document 4))
                       (v/displacement (position bent 3) (position bent 4))) 1e-8))
    (doseq [[atoms objects] [[[] [2]] [[3 4] []]]
            :let [old (drawing/bounds document atoms objects)
                  box (drawing/bounds bent atoms objects)
                  [x y] (v/box-center old)
                  [a b] (v/box-center box)
                  delta (- (second (site updated x)) (second (site arrow x)))]]
      (is (< (abs (- x a)) 1e-8))
      (is (< (abs (- b y delta)) 1.5))
      (is (not-any? #(drawing/ink-contact? % {:box box}) paint)))))

(deftest completing-an-open-arrow-excludes-only-its-own-shaft-from-condition-competition
  (let [document (assoc m/blank
                        :nodes {1 {:pos [8 55]} 2 {:pos [150 55]}}
                        :objects {3 {:kind :text :pos [52 49] :text "EtOH"}
                                  4 {:kind :arrow :from [24 55] :to [118 55]}}
                        :schemes {5 [{:id 6 :arrows [4] :reactants [[1]]}]})
        competing (-> document
                      (assoc-in [:objects 7] {:kind :arrow :from [26 40] :to [116 40]})
                      (assoc-in [:schemes 8] [{:id 9 :arrows [7] :above [{:object 10}]}])
                      (assoc-in [:objects 10] {:kind :text :pos [54 30] :text "MeOH"}))
        finish #(edit/preview-existing-link % (edit/direct-link-context %) 4 nil #{2})
        result (finish document)
        blocked (finish competing)]
    (is (nil? (:error result)))
    (is (= [{:object 3}] (get-in result [:roles :above])))
    (is (= (get-in document [:objects 3]) (get-in result [:document :objects 3])))
    (is (nil? (:error blocked)))
    (is (empty? (get-in blocked [:roles :above])))))

(deftest chem-draw-resave-keeps-local-curve-condition-roles
  (let [labels (fn [document]
                 (mapv (fn [step]
                         (mapv (fn [side]
                                 (mapv (fn [{:keys [atoms object]}]
                                         (if object (get-in document [:objects object :text])
                                           (mapv #(get-in document [:nodes % :elem]) atoms)))
                                       (step side)))
                               m/reaction-condition-roles))
                       (reaction-smiles/steps document)))
        positions (fn [document]
                    (into {} (keep (fn [[_ {:keys [text pos]}]] (when text [text pos])))
                          (:objects document)))
        atoms #(update-vals (:nodes %) (fn [node] (select-keys node [:pos :elem :label :charge])))]
    (doseq [[name expected] [["curved-local-condition-roles" [[["Heat" [:O]] []] [["Cool"] []]]]
                             ["turned-local-curve-conditions" [[["Heat in EtOH"] ["12 h"]] [[] []]]]
                             ["re-bent-reaction-conditions" [[[] ["Δ" "MeOH"]] [[] []]]]]
            :let [before (cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" name ".cdxml") "utf8"))
                  native (-> (fs/readFileSync (str "test/fixtures/native/" name ".cdx")) cdx/read chemdraw/read)]]
      (is (= expected (labels before) (labels native)) name)
      (is (= (positions before) (positions native)) name)
      (is (= (atoms before) (atoms native)) name)
      (is (get-in native [:cdx-source :restored-reaction-roles?]) name)
      (is (= 17 (count (:bonds before)) (count (:bonds native))) name))))

(deftest keep-a-native-condition-change-when-the-caption-was-moved
  (let [arrow (arrows/set-handle {:kind :arrow :from [24 40] :to [144 40]} :bend [84 76])
        step (reactions/normalize-step {:id 7 :arrows [3] :reactants [[1]] :products [[2]] :above [{:object 4}]})
        authored (assoc m/blank :nodes {1 {:pos [12 40]} 2 {:pos [156 40]}}
                        :objects {3 arrow 4 {:kind :text :pos [78 64] :text "Heat"}} :schemes {6 [step]})
        marks (map (fn [[id tag]] [id (route-witness/decode (subs tag (count route-witness/tag-prefix)))])
                   (route-witness/tags authored))
        native (assoc step :above [] :below [{:object 4}] :manual-map [[1 2]])
        reopen #(or (get-in (route-witness/restore % {6 [native]} marks (delay #{}) []) [:schemes 6 0]) native)
        moved (assoc-in authored [:objects 4 :pos] [78 100])]
    (is (= (assoc step :manual-map [[1 2]]) (reopen authored)))
    (is (= native (reopen moved)))))

(deftest a-covered-reaction-shaft-does-not-compete-with-an-exposed-one
  (let [box (assoc (shapes/from-corners :rectangle [35 28] [95 32]) :filled? true)
        document (assoc m/blank
                        :nodes {1 {:pos [10 30]} 2 {:pos [123 30]} 3 {:pos [10 50]} 4 {:pos [123 50]}}
                        :objects {5 {:kind :arrow :from [25 30] :to [108 30]}
                                  6 {:kind :arrow :from [25 50] :to [108 50]}
                                  7 box}
                        :schemes {8 [{:id 9 :arrows [5] :reactants [[1]] :products [[2]]}
                                     {:id 10 :arrows [6] :reactants [[3]] :products [[4]]}]})
        cover (fn [document] (geometry/imported-reagent-target document [60 36]))
        result (cover document)
        visible (cover (update document :objects dissoc 7))]
    (is (= [6 :above] ((juxt :arrow :role) result)))
    (is (< (v/distance [60 50] (:contact result)) 0.001))
    (is (= [5 :below] ((juxt :arrow :role) visible)))
    (is (< (v/distance [60 30] (:contact visible)) 0.001))))

(deftest condition-first-native-resave-retains-placements-and-intended-roles
  (let [load-drawing #(cdxml/read (fs/readFileSync (str "test/fixtures/" % "/condition-first-step.cdxml") "utf8"))
        browser (load-drawing "transfer")
        native (load-drawing "native")
        tagged [(cdxml/read (fs/readFileSync "test/fixtures/native/condition-first-tagged.cdxml" "utf8"))
                (chemdraw/read (cdx/read (fs/readFileSync "test/fixtures/native/condition-first-tagged.cdx")))]
        expected-above #{"EtOH" [:N]}
        condition-values (fn [document role]
                           (let [[step] (reaction-smiles/steps document)]
                             (into #{} (map (fn [{:keys [atoms object]}]
                                             (if atoms
                                               (mapv #(get-in document [:nodes % :elem]) atoms)
                                               (get-in document [:objects object :text])))) (step role))))
        positions (fn [document]
                    (into (into {} (map (fn [[id node]] [id (:pos node)])) (:nodes document))
                          (keep (fn [[_ object]] (when (= :text (:kind object)) [(:text object) (:pos object)])))
                          (:objects document)))
        before (positions browser)
        after (positions native)]
    (is (= expected-above (condition-values browser :above)))
    (is (= (conj expected-above "Notebook") (condition-values native :above)))
    (is (= #{"Heat"} (condition-values browser :below) (condition-values native :below)))
    (is (= (set (keys before)) (set (keys after))))
    (is (every? (fn [[id point]] (< (v/distance point (after id)) 0.002)) before))
    (doseq [reopened tagged
            :let [raw-step (some #(when (= 0x800e (:tag %)) %) (source/objects (get-in reopened [:cdx-source :tree])))
                  [note] (for [[id object] (:objects reopened) :when (= "Notebook" (:text object))] id)
                  reopened-positions (positions reopened)]]
      (is (some #{note} (native-reactions/native-ids raw-step :above)))
      (is (= expected-above (condition-values reopened :above)))
      (is (= #{"Heat"} (condition-values reopened :below)))
      (is (= #{[:objects note]}
             (some #(when (= :restored-free-captions (:kind %)) (:items %)) (:warnings reopened))))
      (is (every? (fn [[id point]] (< (v/distance point (reopened-positions id)) 0.002)) before)))))

(deftest separators-treat-each-steps-grouped-participants-as-units
  (let [step {:id 21 :reactants [[2 13]] :products [[3]] :arrows [8]}
        base (-> suggestion-document
                 (update :objects dissoc 9)
                 (assoc-in [:nodes 13] {:pos [82 90] :elem :Na :charge 1})
                 (assoc :schemes {20 [step]
                                  22 [{:id 23 :arrows [7] :reactants [[13 5]] :products [[4]]}]}))
        link (fn [document point]
               (let [context (suggestions/separator-context document (geometry/participant-boxes document))]
                 (suggestions/separator-link context 40 (into [] cat (drawing/plus-corners (m/plus-mark document point))))))
        found (link base [43 90])]
    (is (= {:path [:schemes 20 0] :arrow 8 :role :reactants :molecule [1]}
           (select-keys found [:path :arrow :role :molecule])))
    (is (some #{(drawing/bounds base [2 13] [])} (:gap found)))
    (is (nil? (link base [73 90])))
    (let [already (link (assoc-in base [:schemes 20 0 :reactants] [[1] [2 13]]) [43 90])]
      (is (= (:gap found) (:gap already)))
      (is (nil? (:molecule already))))
    (is (nil? (link (assoc-in base [:schemes 20 0 :below] [{:atoms [1]}]) [43 90])))))

(deftest placing-a-separator-keeps-existing-reaction-roles
  (let [step {:id 21 :reactants [[2]] :products [[3]] :arrows [8] :above [{:object 10}]}
        base (-> suggestion-document
                 (update :objects dissoc 9)
                 (assoc :schemes {20 [step]}))
        link (fn [document point]
               (suggestions/separator-link (suggestions/separator-context document (geometry/participant-boxes document))
                                            40 (into [] cat (drawing/plus-corners (m/plus-mark document point)))))
        opposite (-> base
                     (assoc-in [:schemes 20 0] (reactions/reverse-step step))
                     (assoc-in [:objects 8 :from] [157 90])
                     (assoc-in [:objects 8 :to] [90 90]))
        curved (update-in base [:objects 8] #(arrows/set-handle % :bend [124 57]))
        bezier (update-in curved [:objects 8] #(arrows/editable-bezier % false))
        with-free-sign (assoc-in base [:objects 9] (m/plus-mark base [63 90]))
        two-shafts (-> base
                       (assoc-in [:objects 23] (get-in base [:objects 8]))
                       (update-in [:schemes 20] conj (assoc step :id 22 :arrows [23])))]
    (is (= {:path [:schemes 20 0] :arrow 8 :role :reactants :molecule [1]}
           (select-keys (link base [43 90]) [:path :arrow :role :molecule])))
    (doseq [document [curved bezier]]
      (is (nil? (suggestions/shaft (get-in document [:objects 8]))))
      (is (= (link base [43 90]) (link document [43 90])))
      (is (nil? (link (assoc document :schemes {}) [43 90]))))
    (is (nil? (link (assoc-in curved [:objects 8 :no-go] :cross) [43 90])))
    (is (= [1] (:molecule (link opposite [43 90]))))
    (is (= :products (:role (link opposite [43 90]))))
    (is (= [1] (:molecule (suggestions/separator-link
                            (suggestions/separator-context with-free-sign (geometry/participant-boxes with-free-sign))
                            9 (into [] cat (drawing/plus-corners (m/plus-mark base [43 90])))))))
    (is (= :reactants (:role (link (assoc-in base [:schemes 20 0 :reactants] [[1] [2]]) [43 90]))))
    (is (nil? (:molecule (link (assoc-in base [:schemes 20 0 :reactants] [[1] [2]]) [43 90]))))
    (is (nil? (link two-shafts [43 90])))
    (is (nil? (link (assoc-in base [:schemes 20 0 :below] [{:atoms [1]}]) [43 90])))
    (is (nil? (link base [43 119])))))

(deftest suggests-a-sequence-in-chemical-order-with-a-shared-intermediate
  (let [document suggestion-document
        initial (assoc (editor/create document) :selection (m/all-items document))
        draft (editor/begin-reaction initial)
        [first second] (get-in draft [:reaction-edit :steps])
        applied (editor/finish-reaction draft true)
        saved (editor/document applied)
        binary (chemdraw/read (cdx/read (cdx/write (chemdraw/write saved))))]
    (is (= [[8] [7]] (mapv :arrows [first second])))
    (is (= [[1] [2]] (:reactants first)))
    (is (= [[3]] (:products first) (:reactants second)))
    (is (= [[4]] (:products second)))
    (is (= [9] (:pluses first)))
    (is (= [{:object 10}] (:above first)))
    (is (= [{:atoms [6]}] (:below first)))
    (is (= [{:object 11}] (:above second)))
    (is (empty? (:below second)))
    (is (= document (editor/document draft) (editor/document (editor/finish-reaction draft false))
           (editor/document (editor/undo applied)) (dissoc saved :schemes)))
    (is (= (:schemes saved) (:schemes binary) (:schemes (cdxml/read (cdxml/write saved)))))))

(deftest uses-arrow-direction-and-selection-without-replacing-existing-roles
  (let [document (m/transform-selection suggestion-document (m/all-items suggestion-document) (fn [[x y]] [(- y) x]))
        arrow #{[:objects 8]}
        scope (into arrow #{[:nodes 2] [:nodes 3]})
        scoped (edit/start document scope)
        global (edit/suggest-roles (edit/start document arrow))
        picked (-> (edit/start document #{[:objects 10]}) (edit/pick [:objects 8]) edit/suggest-roles)
        [linked _] (reactions/save-scheme document nil [(assoc (edit/current-step scoped) :reactants [[1]] :manual-map [[1 3]])])
        reopened (edit/start linked (m/all-items linked))]
    (is (= [[2]] (:reactants (edit/current-step scoped))))
    (is (= [[1] [2]] (:reactants (edit/current-step global)) (:reactants (edit/current-step picked))))
    (is (= [[3]] (:products (edit/current-step scoped)) (:products (edit/current-step global))))
    (is (= [[1 3]] (get-in reopened [:steps 0 :manual-map])))
    (is (= [[1]] (get-in reopened [:steps 0 :reactants])))
    (is (= [[3]] (get-in reopened [:steps 1 :reactants])))))

(deftest suggests-an-open-participant-only-on-request
  (let [document suggestion-document
        step (assoc (edit/blank-step 8) :id 21 :reactants [[2]]
                    :above [{:object 10}] :below [{:atoms [6]}])
        propose (fn [document step]
                  (let [draft {:base document :steps [step] :active 0}]
                    (edit/suggest-roles draft {:include-open-steps? true})))
        current #(edit/current-step (propose %1 %2))
        accepted (assoc step :products [[3]])
        ambiguous (assoc-in document [:nodes 13] {:pos [190 92] :elem :F})]
    (is (= step (edit/current-step (edit/suggest-roles {:base document :steps [step] :active 0}))))
    (is (= accepted (current document step)))
    (is (= accepted (current (assoc-in document [:nodes 2 :pos] [64 35]) step)))
    (is (= step (current ambiguous step)))
    (is (re-find #"No clear assignments" (:suggestion (propose ambiguous step))))
    (is (= [[1] [2]] (:reactants (current document (assoc accepted :reactants [])))))
    (is (= [9] (:pluses (current document (assoc accepted :reactants [])))))
    (is (= accepted (current document accepted)))
    (doseq [claimed [(assoc step :reactants [[3]])
                     (assoc step :below [{:atoms [3]}])]]
      (is (= claimed (current document claimed))))
    (let [second (assoc (edit/blank-step 7) :id 22 :reactants [[3]])
          draft {:base document :steps [step second] :active 1}
          suggested (edit/suggest-roles draft {:include-open-steps? true})]
      (is (= [accepted (assoc second :products [[4]])] (:steps suggested)))
      (is (= 1 (:active suggested))))
    (let [retro (assoc-in document [:objects 8 :arrow-type] :retrosynthetic)
          known (assoc step :reactants [] :products [[2]])]
      (is (= (assoc known :reactants [[3]]) (current retro known))))))

(deftest leaves-ambiguous-and-unrelated-artwork-unassigned
  (let [ambiguous (-> suggestion-document
                      (assoc-in [:nodes 13] {:pos [64 96] :elem :F})
                      (assoc-in [:objects 14] {:kind :arrow :from [90 97] :to [157 97]}))
        scope (m/all-items ambiguous)
        many (edit/start ambiguous scope)
        second-only (edit/start ambiguous (disj scope [:objects 8] [:objects 14]))
        distant (update ambiguous :nodes dissoc 4)
        unrelated (assoc-in distant [:nodes 15] {:pos [457 87] :elem :Cl})
        offset-competitor (assoc-in suggestion-document [:nodes 13] {:pos [72 105] :elem :C})
        manual (edit/pick (edit/start ambiguous #{[:objects 8]}) [:nodes 2])]
    (is (every? #(empty? (:reactants %)) (filter #(not= [7] (:arrows %)) (:steps many))))
    (is (= [[4]] (:products (edit/current-step second-only))))
    (is (= [nil] (suggestions/propose unrelated (m/all-items unrelated) [{:arrows [7]}])))
    (is (= [nil] (suggestions/propose offset-competitor (m/all-items offset-competitor) [{:arrows [8]}])))
    (is (= manual (edit/suggest-roles manual)))))

(deftest a-mixed-artwork-selection-keeps-mechanism-arrows-out-of-the-inferred-route
  (let [document (assoc-in suggestion-document [:objects 13]
                           {:kind :arrow :from [88 145] :control [119 181] :to [150 145]})
        artwork (m/all-items document)
        inferred (edit/start document artwork)
        explicit (edit/start document #{[:objects 13]})
        linked (editor/link-reaction (assoc (editor/create document) :selection artwork))
        final (editor/document linked)
        [manual _] (reactions/save-scheme document nil [{:arrows [13] :reactants [[2]] :products [[3]]}])]
    (is (= [[8] [7]] (mapv :arrows (:steps inferred))))
    (is (= [[13]] (mapv :arrows (:steps explicit))))
    (is (= #{7 8 13} (set (edit/step-arrows (assoc-in document [:objects 13 :arrow-type] :equilibrium) artwork))))
    (is (= #{7 8 13} (set (edit/step-arrows manual (m/all-items manual)))))
    (is (= [[8] [7]] (mapv :arrows (first (vals (:schemes final))))))
    (is (= (get-in document [:objects 13]) (get-in final [:objects 13])))
    (is (= document (editor/document (editor/undo linked))))))

(deftest lassoed-curves-fill-a-gap-in-an-existing-route
  (let [document (-> suggestion-document
                     (update-in [:objects 8] arrows/set-handle :bend [124 114])
                     (assoc-in [:objects 10 :pos] [124 104]))
        curve (get-in document [:objects 8])
        document (-> document
                     (assoc-in [:objects 13] (assoc curve :anchors {:from {:item [:nodes 2]}}))
                     (assoc-in [:objects 14] (m/fit-arrow-ends curve [[107 141] [145 141]])))
        [linked scheme] (reactions/save-scheme document nil [{:arrows [7] :reactants [[3]] :products [[4]]}])
        artwork (m/all-items linked)
        draft (edit/start linked artwork)
        result (editor/link-reaction (assoc (editor/create linked) :selection artwork))
        saved (editor/document result)]
    (is (= #{7 8} (set (edit/step-arrows linked artwork))))
    (is (= [7] (vec (edit/step-arrows linked (disj artwork [:nodes 3])))))
    (is (= [[8] [7]] (mapv :arrows (:steps draft))))
    (is (= [8] (:arrows (edit/current-step draft))))
    (is (= [{:object 10}] (:above (first (:steps draft)))))
    (is (= [[8] [7]] (mapv :arrows (get-in saved [:schemes scheme]))))
    (is (= (:objects linked) (:objects saved)))
    (is (= linked (editor/document (editor/undo result))))))

(deftest links-and-maps-selected-steps-with-one-undo
  (let [document (-> suggestion-document
                     (assoc-in [:nodes 3 :elem] :N)
                     (assoc-in [:nodes 4 :elem] :N))
        state (assoc (editor/create document) :selection (m/all-items document))
        linked (editor/link-reaction state)
        [a b] (first (vals (:schemes (editor/document linked))))
        hovered (assoc (editor/create document) :hover [:objects 8])
        [pointed] (first (vals (:schemes (editor/document (editor/link-reaction hovered)))))
        ambiguous (assoc-in document [:nodes 13] {:pos [64 96] :elem :F})
        unresolved (editor/link-reaction (assoc (editor/create ambiguous) :selection (m/all-items ambiguous)))]
    (is (= [[8] [7]] (mapv :arrows [a b])))
    (is (= [[3]] (:products a) (:reactants b)))
    (is (= [[2 3]] (:auto-map a) (:auto-map pointed)))
    (is (= [[3 4]] (:auto-map b)))
    (is (= [{:object 10}] (:above a) (:above pointed)))
    (is (= document (editor/document (editor/undo linked))))
    (is (= (editor/document linked) (editor/document (editor/redo (editor/undo linked)))))
    (is (= ambiguous (editor/document unresolved)))
    (is (= 2 (count (get-in unresolved [:reaction-edit :steps]))))
    (is (= "Review unresolved roles before applying the scheme." (get-in unresolved [:reaction-edit :suggestion])))))

(deftest suggests-maps-for-the-whole-scheme-and-preserves-manual-pairs
  (let [document (-> suggestion-document
                     (assoc-in [:nodes 3 :elem] :N)
                     (assoc-in [:nodes 4 :elem] :N))
        draft (-> (edit/start document (m/all-items document))
                  (update-in [:steps 0] reactions/manual-pair [2 3])
                  (update :steps conj {:arrows [99]}))
        mapped (edit/suggest-all-maps draft)
        malformed (assoc-in draft [:steps 1 :manual-map] [[1 4]])
        rejected (edit/suggest-all-maps malformed)]
    (is (= :atom-map (:role mapped)))
    (is (= [[2 3]] (get-in mapped [:steps 0 :manual-map])))
    (is (= [[3 4]] (get-in mapped [:steps 1 :auto-map])))
    (is (= (get-in draft [:steps 2]) (get-in mapped [:steps 2])))
    (is (= (:steps malformed) (:steps rejected)))
    (is (re-find #"Step 2 · .*conflicting atom pairs" (:error rejected)))))

(deftest attaches-new-arrows-to-one-existing-scheme
  (let [document (-> suggestion-document
                     (assoc-in [:nodes 3 :elem] :N)
                     (assoc-in [:nodes 4 :elem] :N))
        first-step (-> (edit/suggest-roles (edit/start document #{[:objects 8]})) edit/current-step
                       (reactions/manual-pair [2 3]))
        [base id] (reactions/save-scheme document nil [first-step])
        original (first (get-in base [:schemes id]))
        focused (assoc (editor/create base) :hover [:objects 7])
        review (editor/begin-reaction focused)
        applied (editor/link-reaction focused)
        final (editor/document applied)
        [old new] (get-in final [:schemes id])
        picked (edit/step-items new)
        explicit (editor/link-reaction (assoc (editor/create base) :selection picked))
        [selected-old selected-new] (get-in (editor/document explicit) [:schemes id])
        restored (cdxml/read (cdxml/write final))]
    (is (= base (editor/document review) (editor/document (editor/undo applied))))
    (is (= id (get-in review [:reaction-edit :scheme])))
    (is (= [7] (:arrows (edit/current-step (:reaction-edit review)))))
    (is (= original old))
    (is (= (:products old) (:reactants new)))
    (is (= [[3 4]] (:auto-map new)))
    (is (nil? (:reaction-edit explicit)))
    (is (= [id] (keys (:schemes (editor/document explicit)))))
    (is (= selected-old original))
    (is (= (select-keys new [:arrows :reactants :products])
           (select-keys selected-new [:arrows :reactants :products])))
    (is (= base (editor/document (editor/undo explicit))))
    (is (= (:schemes final) (:schemes restored)))
    (is (= [id] (keys (:schemes final))))))

(deftest attaches-preceding-steps-without-reordering-authored-steps
  (let [old [{:id 30 :arrows [12] :reactants [[3 2]] :products [[4]]}
             {:id 31 :arrows [13] :reactants [[8]] :products [[9]]}
             {:id 32 :arrows [14] :reactants [[4]] :products [[5]]}]
        before {:arrows [11] :reactants [[1]] :products [[2 3]]}
        after {:arrows [15] :reactants [[5]] :products [[6]]}
        base {:schemes {29 old}}
        result (edit/attach-inferred {:base base :steps [after before] :active 0})]
    (is (= 29 (:scheme result)))
    (is (= [before (old 0) (old 1) (old 2) after] (:steps result)))
    (is (= after (edit/current-step result)))))

(deftest direct-open-steps-join-a-unique-route
  (let [old {:id 30 :arrows [12] :reactants [[2 3]] :products [[4]]}
        base {:schemes {29 [old]}}
        infer (fn [base step] (edit/attach-inferred {:base base :steps [step] :active 0} {:join-open? true}))
        precursor {:arrows [11] :products [[2 3]]}
        branch {:arrows [13] :reactants [[4]]}
        ambiguous (assoc-in base [:schemes 40] [{:id 41 :arrows [14] :reactants [[4]] :products [[5]]}])]
    (doseq [[step order] [[precursor [precursor old]] [branch [old branch]]]
            :let [result (infer base step)]]
      (is (= 29 (:scheme result)))
      (is (= order (:steps result)))
      (is (= step (edit/current-step result))))
    (let [result (infer ambiguous branch)]
      (is (nil? (:scheme result)))
      (is (nil? (:candidate-schemes result)))
      (is (= [branch] (:steps result))))))

(deftest a-connecting-step-can-join-two-distinct-schemes
  (let [shaft (fn [x] {:kind :arrow :from [x 0] :to [(+ x 24) 0]})
        document (assoc m/blank :nodes (into {} (map (fn [id] [id {:pos [(* 35 id) 0]}])) (range 1 7))
                        :objects {11 (shaft 40) 12 (shaft 75) 13 (shaft 110) 14 (shaft 145)
                                  15 {:kind :text :pos [48 -12] :text "Heat"}})
        [document source] (reactions/save-scheme document nil
                            [{:arrows [11] :reactants [[1]] :products [[2]]
                              :above [{:object 15}] :atom-map [[1 2]] :manual-map [[1 2]]}])
        [document target] (reactions/save-scheme document nil [{:arrows [13] :reactants [[3]] :products [[4]]}])
        left (get-in document [:schemes source 0])
        right (get-in document [:schemes target 0])
        link {:arrow (get-in document [:objects 12]) :roles {:reactants [[2]] :products [[3]]}}
        draft {:base document :steps [(assoc (:roles link) :arrows [12])]}
        staged (assoc (editor/create document) :reaction-edit draft)
        authored (editor/document (editor/finish-reaction staged true))
        separate (editor/document (editor/finish-reaction staged true nil :separate))
        offered (edit/apply-direct-link document 12 link)
        joined (:document (edit/apply-direct-link document 12 link :merge))
        [a connector c] (get-in joined [:schemes source])
        partial (:document (edit/apply-direct-link document 12 (assoc-in link [:roles :products] [])))
        pending (get-in partial [:schemes source 1])
        completed (edit/apply-direct-link partial 12 link)
        all (:document (edit/apply-direct-link partial 12 link :merge))]
    (is (= [source target] (:merge-schemes offered) (:merge-schemes completed)))
    (is (= [source target] (edit/draft-merge-schemes draft)))
    (is (= [source] (keys (:schemes authored))))
    (is (= [11 12 13] (mapv (comp first :arrows) (get-in authored [:schemes source]))))
    (is (= (:objects document) (:objects authored) (:objects separate)))
    (is (= 3 (count (:schemes separate))))
    (is (= [source target] (:candidate-schemes offered)))
    (is (nil? (:candidate-schemes completed)))
    (is (= [source] (keys (:schemes joined))))
    (is (= left a))
    (is (= right c))
    (is (= [[2]] (:reactants connector)))
    (is (= [[3]] (:products connector)))
    (is (= (:id pending) (get-in all [:schemes source 1 :id])))
    (is (= [11 12 13] (mapv (comp first :arrows) (get-in all [:schemes source]))))
    (is (= (select-keys document [:nodes :objects]) (select-keys all [:nodes :objects])))
    (let [[ambiguous third] (reactions/save-scheme document nil [{:arrows [14] :reactants [[2]] :products [[5]]}])
          result (edit/apply-direct-link ambiguous 12 link)]
      (is (= [source target third] (:candidate-schemes result)))
      (is (nil? (:merge-schemes result)))
      (is (nil? (edit/draft-merge-schemes (assoc draft :base ambiguous))))
      (is (string? (:error (edit/apply-direct-link ambiguous 12 link :merge)))))))

(deftest requires-review-before-attaching-ambiguous-or-disconnected-steps
  (let [document (assoc-in suggestion-document [:objects 14] {:kind :arrow :from [300 160] :to [370 180]})
        [base a] (reactions/save-scheme document nil [{:arrows [8] :reactants [[2]] :products [[3]]}])
        [base b] (reactions/save-scheme base nil [{:arrows [14] :reactants [[3]] :products [[5]]}])
        review (editor/link-reaction (assoc (editor/create base) :hover [:objects 7]))
        chosen (editor/link-reaction (assoc (editor/create base) :selection #{[:objects 7] [:objects 8]}))
        choosing (editor/finish-reaction review true)
        pick (editor/cycle-reaction-destination choosing -1)
        joined (editor/finish-reaction pick true)
        independent (editor/document (editor/finish-reaction-destination choosing :separate))
        disconnected (edit/attach-inferred {:base (update base :schemes dissoc b)
                                            :steps [{:arrows [7] :reactants [[3]] :products [[4]]}
                                                    {:arrows [14] :reactants [[5]] :products [[6]]}]
                                            :active 0})]
    (is (= base (editor/document review)))
    (is (= "Several schemes share a participant."
           (get-in review [:reaction-edit :attachment-warning])))
    (is (= [[a [8]] [b [14]]] (get-in choosing [:reaction-edit :destination-choice :choices])))
    (is (= base (editor/document (editor/finish-reaction choosing true))))
    (is (= (:reaction-edit review) (:reaction-edit (editor/finish-reaction choosing false))))
    (is (= (get-in base [:schemes a]) (get-in (editor/document joined) [:schemes a])))
    (is (= #{[14] [7]} (set (map :arrows (get-in (editor/document joined) [:schemes b])))))
    (is (= base (editor/document (editor/undo joined))))
    (is (= 3 (count (:schemes independent))))
    (is (= (:schemes base) (select-keys (:schemes independent) [a b])))
    (is (= [[8] [7]] (mapv :arrows (get-in (editor/document chosen) [:schemes a]))))
    (is (= (get-in base [:schemes b]) (get-in (editor/document chosen) [:schemes b])))
    (is (nil? (:scheme disconnected)))
    (is (some? (:attachment-warning disconnected)))))

(deftest a-shaft-shared-by-two-destination-schemes-needs-an-explicit-choice
  (let [document (assoc m/blank :objects
                        {7 {:kind :arrow :from [22 44] :to [104 44]}
                         8 {:kind :arrow :from [22 80] :to [104 80]}})
        original (assoc (editor/create document) :reaction-edit
                        {:base document :return-tool :select
                         :destination-choice {:choices [[31 [7 8]] [40 [7]]]}})
        picked (editor/pointer-down original [63 44] {})
        next (editor/cycle-reaction-destination picked 1)
        previous (editor/cycle-reaction-destination next -1)
        previewed (editor/pointer-move previous [63 80] {})
        candidate (comp edit/destination-candidate :destination-choice :reaction-edit)
        cancelled (editor/undo picked)]
    (is (re-find #"belongs to several schemes" (get-in picked [:reaction-edit :error])))
    (is (= document (get-in picked [:history :present])))
    (is (nil? (get-in next [:reaction-edit :error])))
    (is (= 31 (candidate next)))
    (is (= 40 (candidate previous)))
    (is (= 31 (candidate previewed)))
    (is (= 40 (candidate (editor/pointer-leave previewed))))
    (is (= 40 (candidate (editor/pointer-move previewed [200 180] {}))))
    (is (= (:history original) (:history cancelled)))
    (is (= "Reaction link cancelled" (:message cancelled)))))

(def layout-document
  (assoc m/blank
         :nodes {1 {:pos [20 25] :elem :O} 2 {:pos [34 18]} 3 {:pos [66 33] :elem :N}
                 4 {:pos [135 53] :elem :S} 5 {:pos [148 45]} 6 {:pos [235 30] :elem :Br}
                 7 {:pos [55 111] :elem :Cl}}
         :bonds {8 {:nodes #{1 2}} 9 {:nodes #{4 5}}}
         :objects {10 {:kind :arrow :from [78 27] :to [122 52] :head-type :open}
                   11 {:kind :arrow :from [166 47] :to [213 29] :arrow-type :equilibrium}
                   12 (m/plus-mark m/blank [46 30])
                   13 {:kind :text :text "Long reaction conditions with H₂O" :pos [108 16] :text-anchor "middle"}
                   14 {:kind :text :text "Cold" :pos [118 77]}
                   15 {:kind :text :text "Off-route note" :pos [12 130]}}
         :schemes {16 [{:id 17 :reactants [[1 2] [3]] :products [[4 5]] :arrows [10]
                        :pluses [12] :above [{:object 13}] :below [{:object 14}] :manual-map [[2 5]]}
                       {:id 18 :reactants [[4 5]] :products [[6]] :arrows [11]}]}))

(deftest a-horizontal-preview-preserves-chemistry-and-spacing
  (let [document layout-document
        initial (assoc (editor/create document) :selection #{[:objects 10]})
        editor (editor/begin-reaction initial)
        draft (update editor :reaction-edit edit/change edit/toggle-layout)
        quick (editor/begin-reaction-layout initial)
        applied-layout (editor/finish-structure-preview quick true)
        drawing (editor/document draft)
        applied (editor/finish-reaction draft true)
        box #(arrange/bounds drawing %)
        node-box #(box (into #{} (map (fn [id] [:nodes id])) %))
        object-box #(box #{[:objects %]})
        left first
        top second
        right #(nth % 2)
        bottom last
        arrow (object-box 10)
        next-arrow (object-box 11)
        intermediate (node-box [4 5])
        [start end] ((juxt :from :to) (get-in drawing [:objects 10]))
        restored (cdxml/read (cdxml/write (editor/document applied)))]
    (is (nil? (get-in draft [:reaction-edit :layout-error])))
    (is (empty? (get-in draft [:history :past])))
    (is (= drawing (editor/document quick) (editor/document applied-layout)))
    (is (= document (editor/document (editor/finish-structure-preview quick false))))
    (is (= (:view initial) (:view (editor/finish-structure-preview quick false))))
    (is (= (:view initial) (:view (editor/cancel quick))))
    (is (= document (editor/document (editor/undo applied-layout))))
    (is (= 1 (count (get-in applied-layout [:history :past]))))
    (is (= (:schemes document) (:schemes drawing)))
    (is (= document (editor/document (editor/finish-reaction draft false))))
    (is (= document (editor/document (editor/undo applied))))
    (is (= 1 (count (get-in applied [:history :past]))))
    (is (= (:bonds document) (:bonds drawing)))
    (is (= (get-in document [:nodes 7]) (get-in drawing [:nodes 7])))
    (is (= (get-in document [:objects 15]) (get-in drawing [:objects 15])))
    (is (< (right (node-box [1 2])) (left (object-box 12)) (right (object-box 12))
           (left (node-box [3])) (right (node-box [3])) (left arrow)))
    (is (< (right arrow) (left intermediate) (right intermediate) (left next-arrow)))
    (is (< (right next-arrow) (left (node-box [6]))))
    (is (< (bottom (object-box 13)) (top arrow) (bottom arrow) (top (object-box 14))))
    (is (<= (first start) (left (object-box 13)) (right (object-box 13)) (first end)))
    (is (= (second start) (second end)))
    (is (= :open (get-in drawing [:objects 10 :head-type])))
    (is (= :equilibrium (get-in restored [:objects 11 :arrow-type])))
    (is (= [[4 5]] (get-in restored [:schemes 16 0 :products]) (get-in restored [:schemes 16 1 :reactants])))
    (is (= [[2 5]] (get-in restored [:schemes 16 0 :manual-map])))))

(deftest arrangement-uses-the-authored-scale-of-the-participating-molecules
  (let [document (-> layout-document
                     (assoc-in [:bonds 8 :style :bond-length] 20)
                     (assoc-in [:bonds 9 :style :bond-length] 24)
                     (assoc-in [:nodes 19] {:pos [172 88]})
                     (assoc-in [:nodes 20] {:pos [182 94]})
                     (assoc-in [:bonds 21] {:nodes #{19 20} :style {:bond-length 90}})
                     (assoc-in [:schemes 16 1 :above] [{:atoms [19 20]}]))
        arranged (layout/arrange-reaction document (get-in document [:schemes 16]))
        shaft (fn [drawing id] (let [{:keys [from to]} (get-in drawing [:objects id])] (v/distance from to)))]
    (is (= 66 (shaft arranged 11)))
    (is (= (:bonds document) (:bonds arranged)))
    (is (= (:schemes document) (:schemes arranged)))
    (let [isolated (assoc-in document [:objects 11 :style :bond-length] 19)
          single [{:reactants [[3]] :products [[6]] :arrows [11]}]]
      (is (= 57 (shaft (layout/arrange-reaction isolated single) 11))))))

(deftest an-arrangement-shortcut-requires-one-unambiguous-selected-route
  (let [document (-> layout-document
                     (assoc-in [:objects 21] {:kind :arrow :from [45 185] :to [98 185]})
                     (assoc-in [:objects 22] {:kind :arrow :from [45 220] :to [98 220]})
                     (assoc-in [:schemes 23] [{:id 24 :reactants [[7]] :products [[3]] :arrows [22]}]))
        initial (editor/create document)
        choose #(assoc initial :selection (into #{} (map (partial vector :objects)) %))]
    (is (= [16 (get-in document [:schemes 16])] (edit/selected-scheme document (:selection (choose [10 11])))))
    (doseq [ids [[] [21] [10 21] [10 22]]
            :let [state (choose ids)]]
      (is (= state (editor/begin-reaction-layout state))))
    (let [shared (update-in document [:schemes 23 0 :arrows] conj 10)
          state (assoc (editor/create shared) :selection #{[:objects 10]})]
      (is (= state (editor/begin-reaction-layout state))))
    (let [invalid (assoc-in document [:objects 10 :to] (get-in document [:objects 10 :from]))
          state (assoc (editor/create invalid) :selection #{[:objects 10]})
          draft (editor/begin-reaction-layout state)]
      (is (= "Give each arrow a tail and head before arranging the reaction" (get-in draft [:structure-preview :error])))
      (is (= invalid (editor/document (editor/finish-structure-preview draft true)))))))

(deftest arrangement-leaves-a-reagent-shared-with-another-scheme-in-place
  (let [reagent {:atoms [7]}
        source (-> layout-document
                   (update-in [:schemes 16 0 :above] conj reagent)
                   (assoc-in [:nodes 21] {:pos [40 200] :elem :Br})
                   (assoc-in [:nodes 22] {:pos [160 200] :elem :F})
                   (assoc-in [:objects 23] {:kind :arrow :from [60 200] :to [140 200]})
                   (assoc-in [:schemes 24] [{:id 25 :reactants [[21]] :products [[22]]
                                            :arrows [23] :above [reagent]}]))
        arranged (layout/arrange-reaction source (get-in source [:schemes 16]))]
    (is (= (:schemes source) (:schemes arranged)))
    (is (= (select-keys (:nodes source) [7 21 22]) (select-keys (:nodes arranged) [7 21 22])))
    (is (= (get-in source [:objects 23]) (get-in arranged [:objects 23])))
    (is (not= (get-in source [:objects 13 :pos]) (get-in arranged [:objects 13 :pos])))
    (is (not= (get-in source [:objects 10]) (get-in arranged [:objects 10])))))

(deftest arrangement-carries-only-artwork-grouped-with-one-participant
  (let [source (-> layout-document
                   (assoc-in [:objects 26] {:kind :text :text "Intermediate" :pos [129 87]})
                   (assoc-in [:objects 27] (shapes/from-corners :rectangle [127 91] [145 96]))
                   (assoc-in [:objects 28] {:kind :text :text "Route title" :pos [20 5]})
                   (assoc :groups {31 #{[:bonds 9] [:objects 26] [:objects 27]}
                                   32 #{[:groups 31] [:nodes 6] [:objects 28]}}))
        branched (-> source
                     (assoc-in [:objects 29] {:kind :arrow :from [160 55] :to [180 101]})
                     (update-in [:schemes 16] conj {:id 30 :reactants [[4 5]] :products [[7]] :arrows [29]}))
        point #(get-in %1 [:nodes %2 :pos])]
    (doseq [before [source branched]
            :let [{after :document :keys [items]} (layout/preview-reaction before (get-in before [:schemes 16]))
                  delta (v/displacement (point before 4) (point after 4))]]
      (is (> (v/len delta) 1))
      (is (= (:groups before) (:groups after)))
      (is (= (:schemes before) (:schemes after)))
      (is (every? items [[:objects 26] [:objects 27]]))
      (is (not (items [:objects 28])))
      (is (= (get-in before [:objects 28]) (get-in after [:objects 28])))
      (doseq [id [26 27]
              :let [old (get-in before [:objects id])]]
        (is (= (m/transform-object old #(v/translate % delta))
               (get-in after [:objects id])))))
    (let [draft (edit/change (edit/start source #{[:objects 10]}) edit/toggle-layout)
          copied (edit/copy-drawing draft :route)]
      (is (every? (:objects copied) [26 27]))
      (is (nil? (get-in copied [:objects 28]))))))

(deftest the-route-reserves-width-only-when-grouped-artwork-blocks-the-layout
  (let [steps [{:id 11 :arrows [4] :reactants [[1]] :products [[2]]}
               {:id 12 :arrows [5] :reactants [[2]] :products [[3]] :below [{:object 6}]}]
        source (assoc m/blank :nodes {1 {:elem :O :pos [35 104]}
                                      2 {:elem :N :pos [160 158]}
                                      3 {:elem :S :pos [280 110]}}
                              :objects {4 {:kind :arrow :from [65 104] :to [143 153]}
                                        5 {:kind :arrow :from [173 153] :to [251 110]}
                                        6 {:kind :text :text "Heat" :pos [220 165]}}
                              :schemes {10 steps})
        nominal (layout/arrange-reaction source steps)
        attachment #(get-in % [:nodes 2 :pos])
        to-source (v/displacement (attachment nominal) (attachment source))
        [x y] (get-in nominal [:objects 5 :from])
        [label-x label-y] (get-in nominal [:objects 6 :pos])
        arrange-panel (fn [from to]
                        (let [panel (assoc (shapes/from-corners :rectangle (v/translate from to-source)
                                                              (v/translate to to-source))
                                           :filled? true)
                              document (-> source
                                           (assoc-in [:objects 7] panel)
                                           (assoc :groups {15 #{[:nodes 2] [:objects 7]}}))]
                          (layout/arrange-reaction document steps)))
        clear (arrange-panel [(+ x 2) (+ y 30)] [(+ x 32) (+ y 39)])
        behind-shaft (arrange-panel [(+ x 2) (- y 4)] [(+ x 32) (+ y 5)])
        behind-condition (arrange-panel [(- label-x 2) (- label-y 7)] [(+ label-x 25) (+ label-y 2)])]
    (is (= (get-in nominal [:objects 5]) (get-in clear [:objects 5])))
    (is (= (:nodes nominal) (:nodes clear)))
    (doseq [document [behind-shaft behind-condition]]
      (let [panel (drawing/object-ink-regions document 7)]
        (is (> (get-in document [:objects 5 :from 0]) (+ x 20)))
        (is (not-any? true? (for [p panel
                                  mark (concat (drawing/arrow-paint-regions document (get-in document [:objects 5]))
                                               (drawing/object-ink-regions document 6))]
                              (drawing/ink-contact? p mark))))
        (is (= (:schemes clear) (:schemes document)))))))

(deftest a-crowded-route-keeps-its-layout-and-mapping-through-native-saves
  (let [xml #(cdxml/read (fs/readFileSync (str "test/fixtures/" % ".cdxml") "utf8"))
        original (xml "transfer/crowded-route-unarranged")
        authored (xml "transfer/crowded-route")
        resaved-xml (xml "native/crowded-route-resaved")
        resaved-cdx (-> (fs/readFileSync "test/fixtures/native/crowded-route-resaved.cdx") cdx/read chemdraw/read)
        steps #(into [] (mapcat val) (:schemes %))
        roles #(mapv (fn [step] (select-keys step [:reactants :products :above :manual-map :follow-participants?]))
                     (steps %))
        nearby #{48 49 50 51 52 53}
        position-drift (fn [document key fields]
                         (let [saved-ids (when (= key :objects)
                                           (zipmap (mapcat :arrows (steps authored)) (mapcat :arrows (steps document))))]
                           (for [[id item] (key authored) field fields :when (contains? item field)
                                 :let [saved (get-in document [key (get saved-ids id id) field])]]
                             (if saved (v/distance (item field) saved) js/Infinity))))]
    (is (= (select-keys (:nodes original) nearby) (select-keys (:nodes authored) nearby)))
    (is (= (get-in original [:objects 60 :pos]) (get-in authored [:objects 60 :pos])))
    (is (= (roles original) (roles authored) (roles resaved-cdx) (roles resaved-xml)))
    (is (every? zero? (concat (position-drift resaved-cdx :nodes [:pos])
                              (position-drift resaved-cdx :objects [:pos :from :to]))))
    (is (every? #(< % 0.007) (concat (position-drift resaved-xml :nodes [:pos])
                                    (position-drift resaved-xml :objects [:pos :from :to]))))))

(deftest a-route-can-stay-inside-an-unfilled-frame
  (let [steps (get-in layout-document [:schemes 16])
        selected (into #{} (mapcat reactions/step-items) steps)
        original (m/selected-document layout-document selected)
        expected (layout/arrange-reaction original steps)
        [l t r b] (arrange/bounds expected selected)
        frame (shapes/from-corners :rectangle [(- l 20) (- t 20)] [(+ r 20) (+ b 20)])
        {:keys [document offset]} (layout/preview-reaction (assoc-in original [:objects 25] frame) steps)]
    (is (= [0 0] offset))
    (is (= expected (update document :objects dissoc 25)))
    (is (= frame (get-in document [:objects 25])))))

(deftest a-route-takes-the-shortest-shift-into-an-oblique-gap
  (let [steps [{:arrows [3] :reactants [[1]] :products [[2]] :above [{:object 4}]}]
        before (assoc m/blank :nodes {1 {:elem :O :pos [45 60]} 2 {:elem :N :pos [180 95]}}
                              :objects {3 {:kind :arrow :from [64 60] :to [154 95]}
                                        4 {:kind :text :pos [107 50] :text "Heat" :text-anchor "middle"}})
        nominal (layout/arrange-reaction before steps)
        [l t r b] (drawing/bounds nominal)
        gap (* 0.32 (get-in before [:style :bond-length]))
        left (assoc (shapes/from-corners :rectangle [(- l 200) (- t 200)] [(+ l 3 (- gap)) (+ b 200)]) :filled? true)
        above (assoc (shapes/from-corners :rectangle [(- l 200) (- t 200)] [(+ r 200) (+ t 7 (- gap))]) :filled? true)
        source (update before :objects assoc 5 left 6 above)
        {:keys [document offset]} (layout/preview-reaction source steps)]
    (is (< (v/distance [3.035 7.035] offset) 1e-7))
    (is (= left (get-in document [:objects 5])))
    (is (= above (get-in document [:objects 6])))
    (is (< (v/distance (v/translate (get-in nominal [:nodes 1 :pos]) offset) (get-in document [:nodes 1 :pos])) 1e-7))))

(deftest route-offset-outlines-preserve-holes-and-oblique-clearance
  (let [outer (v/box-corners [-50 -50 50 50])
        outline (fn [hole] [outer (vec (reverse (v/box-corners hole)))])
        moving [-2 -1 2 1]
        window [(outline [3 7 40 40]) moving]
        triangle [[-40 -30] [40 -30] [40 50]]]
    (is (= [0 0] (polygon/nearest-clear-offset [] [[(outline [-15 -15 15 15]) moving]])))
    (is (= [5 8] (polygon/nearest-clear-offset [] [window])))
    (is (= [7 8] (polygon/nearest-clear-offset [[4 7 7 10]] [window])))
    (is (< (v/distance [-6.5 6.5] (polygon/nearest-clear-offset [] [[[triangle] moving]])) 1e-4))))

(deftest route-clearance-between-two-outlines-preserves-the-moving-window
  (let [window [(v/box-corners [-12 -14 12 14])
                (vec (reverse (v/box-corners [-5 -8 5 8])))]
        note [[[-2 -2] [3 0] [-2 2] [-3 0]]]
        shifted (mapv #(mapv (fn [p] (v/translate p [4 0])) %) note)
        reflected (mapv #(mapv (fn [p] (v/scale p -1)) %) window)]
    (is (not (polygon/padded-overlap? window note 1)))
    (is (polygon/padded-overlap? window shifted 1))
    (is (= [0 0] (polygon/nearest-clear-offset [] [] [[note reflected 1]])))
    (is (= [3 0] (polygon/nearest-clear-offset [] [] [[shifted reflected 1]])))
    (is (= [3 0] (polygon/nearest-clear-offset [] [] [[shifted (mapv reverse reflected) 1]])))
    (let [[x y] (polygon/nearest-clear-offset [[2 -1 4 1]] [] [[shifted reflected 1]])]
      (is (= 3 x))
      (is (= 1 (abs y))))))

(deftest a-caption-can-stay-in-an-oblique-slice-through-an-svg-opening
  (let [outer (v/box-corners [-4 -4 4 4])
        hole (vec (reverse (v/box-corners [-3 -3 3 3])))
        ranges (polygon/offset-ranges-along [outer hole] [-2 -2 2 2] [0 0] [0.6 -0.8])]
    (is (= 2 (count ranges)))
    (is (every? #(< % 1e-4) (map v/distance ranges [[-7.5 -1.25] [1.25 7.5]])))))

(deftest an-outline-remains-occupied-when-it-fits-entirely-inside-the-moving-box
  (let [contours [(v/box-corners [-3 -2 3 2])]
        box [-5 -4 5 4]]
    (is (= [[-6 6]] (mapv vec (polygon/offset-ranges-along contours box [0 0] [0 -1]))))
    (is (= 6 (v/len (polygon/nearest-clear-offset [] [[contours box]]))))))

(deftest a-route-can-use-the-empty-corner-of-a-rotated-graphic
  (let [steps (get-in layout-document [:schemes 16])
        items (into #{} (mapcat reactions/step-items) steps)
        before (m/selected-document layout-document items)
        expected (layout/arrange-reaction before steps)
        [l t r b :as route] (arrange/bounds expected items)
        center [(+ r 28) (+ b 28)]
        turned {:kind :svg-artwork :center center :major (v/translate center [18 18])
                :minor (v/translate center [-18 18])}
        backdrop (assoc (shapes/from-corners :rectangle [(- l 10) (- t 10)] [(+ r 10) (+ b 10)])
                        :kind :svg-artwork :layer -1)
        source (update before :objects assoc 25 turned 26 backdrop)
        {:keys [document offset]} (layout/preview-reaction source steps)]
    (is (v/boxes-intersect? route (drawing/bounds source [] [25])))
    (is (= [0 0] offset))
    (is (= expected (update document :objects dissoc 25 26)))
    (is (= turned (get-in document [:objects 25])))
    (is (= backdrop (get-in document [:objects 26])))))

(deftest embedded-artwork-arrangement-matches-the-browser-preview
  (let [read-drawing #(svg/read (fs/readFileSync (str "test/fixtures/transfer/" % ".svg") "utf8"))
        before (read-drawing "mixed-artwork-before-arrangement")
        expected (read-drawing "reaction-around-embedded-artwork")
        steps (val (first (:schemes before)))
        {:keys [document offset]} (layout/preview-reaction before steps)
        untouched (fn [doc] (filter (fn [[_ object]] (#{:svg-artwork :raster-artwork :math-formula} (:kind object)))
                                    (:objects doc)))
        figure #(select-keys % [:nodes :bonds :objects :schemes])]
    (is (pos? (v/len offset)))
    (is (= 3 (count (untouched before))))
    (is (= (into {} (untouched before)) (into {} (untouched document))))
    (is (= (figure expected) (figure document)))))

(deftest relocating-arranged-participants-fits-a-mechanism-curve-from-both-final-positions
  (let [steps (get-in layout-document [:schemes 16])
        intermediate [:nodes 4 :pos]
        product [:nodes 6 :pos]
        nominal (layout/arrange-reaction layout-document steps)
        ;; The intermediate passes through the product's old position during
        ;; layout. The final pair is far apart and the original bend can fit.
        start (v/translate (get-in layout-document intermediate) [0 -5])
        end (v/translate (get-in nominal intermediate) [0 -5])
        middle (v/translate (v/box-center (v/points-box [start end])) [0 -18])
        anchors {:from {:item [:nodes 4]} :to {:item [:nodes 6]}}
        arrow {:kind :arrow :from start :to end :arc (arrows/arc-through start middle end) :anchors anchors}
        original (-> layout-document
                     (assoc-in product (get-in nominal intermediate))
                     (assoc-in [:objects 25] arrow))
        document (layout/arrange-reaction original steps)
        placed (get-in document [:objects 25])]
    (is (some? (:arc arrow)))
    (is (= anchors (:anchors placed)))
    (is (some? (:arc placed)))
    (is (< 20 (v/distance (:from placed) (:to placed))))
    (is (= (:schemes original) (:schemes document)))))

(deftest a-preview-is-recomputed-or-removed-after-a-role-change
  (let [document (assoc-in layout-document [:objects 25] (m/plus-mark layout-document [159 48]))
        draft (edit/start document #{[:objects 10]})
        preview (edit/change draft edit/toggle-layout)
        branched (edit/change preview update-in [:steps 1] #(-> % (update :reactants conj [7]) (assoc :pluses [25])))
        placed (:layout-preview branched)
        head (get-in placed [:objects 10 :to])
        tail (get-in placed [:objects 11 :from])
        [intermediate-left _ intermediate-right _] (arrange/bounds placed #{[:nodes 4] [:nodes 5]})
        [reagent-left _ reagent-right _] (arrange/bounds placed #{[:nodes 7]})
        plus-x (first (get-in placed [:objects 25 :pos]))
        reset (edit/change branched edit/toggle-layout)]
    (is (some? (:layout-preview preview)))
    (is (nil? (:layout-error branched)))
    (is (< (first head) intermediate-left intermediate-right plus-x reagent-left reagent-right (first tail)))
    (is (= [[4 5] [7]] (get-in branched [:steps 1 :reactants])))
    (is (= (:schemes document) (:schemes placed)))
    (is (nil? (:layout-error reset)))
    (is (nil? (:layout-preview reset)))
    (is (= document (:base reset)))))

(deftest arranges-a-fork-and-join-with-single-shared-molecules
  (async done
    (-> (fixtures/load-document (first (filter #(= "branched-reaction-layout" (:id %)) (fixtures/cases))))
        (.then (fn [document]
                 (let [[_ steps] (first (:schemes document))
                       [a b c d] steps
                       [upper-in lower-in upper-out lower-out] (map #(get-in document [:objects (first (:arrows %))]) steps)
                       twice (layout/arrange-reaction document steps)
                       ids (keys (:objects document))
                       position (fn [doc id] (or (get-in doc [:objects id :pos]) (get-in doc [:objects id :to])))
                       restored (cdxml/read (cdxml/write document))]
                   (is (= (:reactants a) (:reactants b)))
                   (is (= (:products c) (:products d)))
                   (is (= (:products a) (:reactants c)))
                   (is (= (:products b) (:reactants d)))
                   (is (< (second (:from upper-in)) (second (:from lower-in))))
                   (is (< (second (:to upper-out)) (second (:to lower-out))))
                   (is (= (set ids) (set (keys (:objects twice)))))
                   (is (every? #(every? (fn [delta] (< (abs delta) 1e-8))
                                        (map - (position document %) (position twice %))) ids))
                   (is (= (:schemes document) (:schemes restored))))
                 (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(defn- shaft-crossings [document steps]
  (let [chords (mapv #(mapv (get-in document [:objects %]) [:from :to]) (mapcat :arrows steps))]
    (count (for [i (range (count chords)) j (range (inc i) (count chords))
                 :when (crossings/crossing-point [(chords i) (chords j)])]
             [i j]))))

(deftest orders-parallel-branches-and-steps-that-span-columns
  (let [read-drawing #(cdxml/read (fs/readFileSync (str "test/fixtures/transfer/" % ".cdxml") "utf8"))
        source (read-drawing "crossed-reaction-before-layout")
        expected (read-drawing "uncrossed-reaction-branches")
        [scheme steps] (first (:schemes source))
        placed (layout/arrange-reaction source steps)
        twice (layout/arrange-reaction placed steps)
        id (m/next-id source)
        shortcut (assoc source :objects (assoc (:objects source) id {:kind :arrow :from [170 54] :to [377 107]}))
        extended-steps (conj steps {:id (inc id) :arrows [id] :reactants (:reactants (steps 2)) :products (:products (peek steps))})
        shortcut (assoc-in shortcut [:schemes scheme] extended-steps)
        extended (layout/arrange-reaction shortcut extended-steps)
        anchors (concat (for [id (keys (:nodes expected))] [:nodes id :pos])
                        (for [step steps id (:arrows step) end [:from :to]] [:objects id end])
                        [[:objects (get-in steps [2 :above 0 :object]) :pos]])
        offset (v/displacement (get-in expected (first anchors)) (get-in placed (first anchors)))
        delta #(v/displacement (v/translate (get-in expected %) offset) (get-in placed %))]
    (is (= 1 (shaft-crossings source steps)))
    (is (= 2 (shaft-crossings shortcut extended-steps)))
    (is (every? zero? [(shaft-crossings placed steps) (shaft-crossings twice steps)
                       (shaft-crossings extended extended-steps)]))
    (is (= (:schemes source) (:schemes placed) (:schemes twice)))
    (is (= extended-steps (get-in extended [:schemes scheme])))
    (is (= (:bonds source) (:bonds placed) (:bonds extended)))
    ;; The carbonyl ink adds 0.393 pt to the column width and the amine adds
    ;; 0.764 pt to the next. Captions follow the midpoint of their shaft.
    (doseq [[path dx] [[[:objects 74 :from] 0]
                       [[:objects 74 :to] 0.393066]
                       [[:nodes 45 :pos] 0.393066]
                       [[:nodes 35 :pos] 1.157227]
                       [[:objects 78 :from] 1.157227]
                       [[:objects 82 :pos] 0.196533]]]
      (is (< (v/distance [dx 0] (delta path)) 0.001)))
    (doseq [path anchors
            :let [[dx dy] (delta path)]]
      (is (< (abs dy) 0.001))
      (is (<= -0.001 dx 1.158))
      (is (< (v/distance (get-in placed path) (get-in twice path)) 1e-8)))))

(deftest a-direct-step-can-leave-two-intermediates-on-their-original-side
  (doseq [side [-1 1]]
    (let [positions {1 [40 90] 2 [145 (+ 90 (* side 52))]
                     3 [245 (+ 90 (* side 52))] 4 [345 90]}
          links [[1 2] [2 3] [3 4] [1 4]]
          arrows (into {} (map-indexed (fn [i [a b]]
                                         [(+ 10 i) {:kind :arrow :from (v/translate (positions a) [15 0])
                                                    :to (v/translate (positions b) [-15 0])}])) links)
          steps (mapv (fn [i [a b]] {:id (+ 20 i) :arrows [(+ 10 i)] :reactants [[a]] :products [[b]]}) (range) links)
          steps (assoc-in steps [3 :above] [{:object 14}])
          original (assoc m/blank :nodes (update-vals positions #(hash-map :pos % :elem :N))
                          :objects (assoc arrows 14 {:kind :text :pos [175 69] :text "H₂, Pt"}) :schemes {25 steps})
          arranged (layout/arrange-reaction original steps)
          again (layout/arrange-reaction arranged steps)
          column-y #(get-in arranged [:nodes % :pos 1])
          shaft-y (get-in arranged [:objects 13 :from 1])]
      (is (= (:schemes original) (:schemes arranged)))
      (is (zero? (shaft-crossings arranged steps)))
      (is (every? #(> (* side (- (column-y %) shaft-y)) 15) [2 3]))
      (is (= (column-y 1) (column-y 4)))
      (doseq [path (concat (for [id (keys positions)] [:nodes id :pos])
                           (for [id (keys arrows) end [:from :to]] [:objects id end])
                           [[:objects 14 :pos]])]
        (is (< (v/distance (get-in arranged path) (get-in again path)) 1e-8))))))

(deftest a-crossed-route-can-require-reordering-several-columns-together
  (let [positions (into {1 [0 0] 10 [500 0]}
                        (for [i (range 4) j (range 2)]
                          [(+ 2 (* 2 i) j) [(* 100 (inc i)) (if (zero? j) -35 35)]]))
        links [[1 2] [1 3] [2 4] [3 5] [4 7] [5 6] [6 8] [7 9] [8 10] [9 10]]
        arrows (into {} (map-indexed (fn [i [a b]]
                                       [(+ 11 i) {:kind :arrow :from (v/translate (positions a) [15 0])
                                                  :to (v/translate (positions b) [-15 0])}])) links)
        steps (mapv (fn [i [a b]] {:arrows [(+ 11 i)] :reactants [[a]] :products [[b]]}) (range) links)
        original (assoc m/blank :nodes (update-vals positions #(hash-map :pos % :elem :N)) :objects arrows)
        arranged (layout/arrange-reaction original steps)]
    ;; Swapping just one column only moves the crossing to the previous or following stage.
    (is (= 1 (shaft-crossings original steps)))
    (is (zero? (shaft-crossings arranged steps)))
    (is (< (get-in arranged [:nodes 7 :pos 1]) (get-in arranged [:nodes 6 :pos 1])))
    (is (< (get-in arranged [:nodes 9 :pos 1]) (get-in arranged [:nodes 8 :pos 1])))))

(deftest a-two-state-cycle-has-separated-forward-and-return-shafts
  (let [steps [{:id 17 :arrows [10] :reactants [[1 2]] :products [[4 5]]
                :above [{:object 13}] :manual-map [[2 5]]}
               {:id 18 :arrows [11] :reactants [[4 5]] :products [[1 2]]
                :below [{:object 14}] :manual-map [[5 2]]}]
        original (assoc-in layout-document [:schemes 16] steps)
        initial (-> (editor/create original) (assoc :selection #{[:objects 10]}) editor/begin-reaction)
        preview (update initial :reaction-edit edit/change edit/toggle-layout)
        drawing (editor/document preview)
        [{[start-x start-y] :from [end-x end-y] :to}
         {[return-x return-y] :from [finish-x finish-y] :to}] (map (:objects drawing) [10 11])
        inside (layout/arrange-reaction original (mapv #(assoc % :above (:below %) :below (:above %)) steps))
        inside-spacing (- (get-in inside [:objects 11 :from 1]) (get-in inside [:objects 10 :from 1]))
        applied (editor/finish-reaction preview true)
        twice (layout/arrange-reaction drawing steps)]
    (is (nil? (get-in preview [:reaction-edit :layout-error])))
    (is (< start-x end-x))
    (is (< finish-x return-x))
    (is (= start-y end-y))
    (is (= return-y finish-y))
    (is (< start-y return-y))
    (is (< (- return-y start-y) inside-spacing))
    (is (< (last (arrange/bounds drawing #{[:objects 13]})) start-y))
    (is (< return-y (second (arrange/bounds drawing #{[:objects 14]}))))
    (is (= (:nodes drawing) (:nodes twice)))
    (is (= (:objects drawing) (:objects twice)))
    (is (= (:bonds original) (:bonds drawing)))
    (is (= (get-in original [:objects 15]) (get-in drawing [:objects 15])))
    (is (= steps (get-in drawing [:schemes 16])))
    (is (empty? (get-in preview [:history :past])))
    (is (= original (editor/document (editor/finish-reaction preview false))))
    (is (= original (editor/document (editor/undo applied))))))

(deftest connected-two-state-cycles-have-a-clear-joining-arrow
  (let [steps [{:id 17 :arrows [10] :reactants [[1 2]] :products [[4 5]] :above [{:object 13}]}
               {:id 18 :arrows [11] :reactants [[4 5]] :products [[1 2]]}
               {:id 20 :arrows [19] :reactants [[4 5]] :products [[6]] :below [{:object 14}]}
               {:id 22 :arrows [21] :reactants [[6]] :products [[7]]}
               {:id 24 :arrows [23] :reactants [[7]] :products [[6]]}]
        original (-> layout-document
                     (update :objects merge {19 {:kind :arrow :from [151 74] :to [204 54]}
                                             21 {:kind :arrow :from [209 39] :to [89 94]}
                                             23 {:kind :arrow :from [93 115] :to [218 51]}})
                     (assoc-in [:schemes 16] steps))
        drawing (layout/arrange-reaction original steps)
        again (layout/arrange-reaction drawing steps)
        arrow (get-in drawing [:objects 19])
        source-right (nth (arrange/bounds drawing #{[:nodes 4] [:nodes 5]}) 2)
        target-left (first (arrange/bounds drawing #{[:nodes 6]}))]
    (is (< source-right (first (:from arrow)) (first (:to arrow)) target-left))
    (is (= (:schemes original) (:schemes drawing)))
    (is (= (:bonds original) (:bonds drawing)))
    (is (= (get-in original [:objects 15]) (get-in drawing [:objects 15])))
    (doseq [[id node] (:nodes drawing)]
      (is (< (v/distance (:pos node) (get-in again [:nodes id :pos])) 1e-8)))))

(deftest a-cycle-keeps-open-incoming-and-outgoing-branches-in-the-layout
  (let [steps [{:id 17 :arrows [10] :reactants [[1 2]] :products [[4 5]] :above [{:object 13}]}
               {:id 18 :arrows [11] :reactants [[4 5]] :products [[1 2]]}
               {:id 20 :arrows [19] :reactants [[4 5]] :below [{:object 14}]}
               {:id 22 :arrows [21] :products [[1 2]]}]
        original (-> layout-document
                     (update :objects merge {19 {:kind :arrow :from [162 63] :to [227 97] :head-type :open}
                                             21 {:kind :arrow :from [-54 20] :to [3 27]}})
                     (assoc-in [:schemes 16] steps))
        arranged (layout/arrange-reaction original steps)
        rightmost (nth (arrange/bounds arranged #{[:nodes 4] [:nodes 5]}) 2)
        leftmost (first (arrange/bounds arranged #{[:nodes 1] [:nodes 2]}))
        {:keys [from to head-type]} (get-in arranged [:objects 19])
        {start :from finish :to} (get-in arranged [:objects 21])]
    (is (< rightmost (first from) (first to)))
    (is (< (first start) (first finish) leftmost))
    (is (= :open head-type))
    (is (= steps (get-in arranged [:schemes 16])))
    (is (= (:bonds original) (:bonds arranged)))
    (is (= (set (keys (:nodes original))) (set (keys (:nodes arranged)))))
    (is (= (get-in original [:objects 15]) (get-in arranged [:objects 15])))
    (is (= (get-in original [:nodes 6]) (get-in arranged [:nodes 6])))
    (is (not= (get-in original [:objects 14 :pos]) (get-in arranged [:objects 14 :pos])))))

(deftest an-arranged-open-branch-survives-chemdraw-resaves
  (let [read-xml #(cdxml/read (fs/readFileSync (str "test/fixtures/" % ".cdxml") "utf8"))
        original (read-xml "transfer/open-reaction-branch-before-layout")
        name "arranged-open-reaction-branch"
        arranged (read-xml (str "transfer/" name))
        layout (layout/arrange-reaction original (first (vals (:schemes original))))
        binary (-> (fs/readFileSync (str "test/fixtures/native/" name ".cdx")) cdx/read chemdraw/read)
        native-xml (read-xml (str "native/" name))
        steps #(first (vals (:schemes %)))
        arrows (fn [doc] (map #((:objects doc) %) (mapcat :arrows (steps doc))))
        caption (fn [doc] (get-in doc [:objects (get-in (second (steps doc)) [:above 0 :object])]))
        roles (fn [doc] (mapv #(select-keys % [:reactants :products :above :below :follow-participants?]) (steps doc)))
        vertices (fn [doc] (concat (map (comp :pos val) (sort-by key (:nodes doc)))
                                   (mapcat (juxt :from :to) (arrows doc))
                                   [(:pos (caption doc))]))
        graph #(into #{} (map (juxt :nodes :order)) (vals (:bonds %)))]
    (is (= 2 (count (steps arranged))))
    (is (= [1 0] (mapv (comp count :products) (steps arranged))))
    (doseq [[doc tolerance] [[layout 0.001] [binary 0.001] [native-xml 0.008]]
            :let [expected (vertices arranged)
                  observed (vertices doc)
                  offset (v/displacement (first expected) (first observed))]]
      (is (= (graph arranged) (graph doc)))
      (is (= (roles arranged) (roles doc)))
      (is (= "H2O" (:text (caption doc))))
      (is (= (count expected) (count observed)))
      (is (every? #(< % tolerance) (map v/distance (map #(v/translate % offset) expected) observed))))))

(deftest cycles-sharing-one-intermediate-have-separated-shafts
  (let [steps [{:id 17 :arrows [10] :reactants [[1 2]] :products [[4 5]]}
               {:id 18 :arrows [11] :reactants [[4 5]] :products [[1 2]]}
               {:id 20 :arrows [19] :reactants [[1 2]] :products [[6]]}
               {:id 22 :arrows [21] :reactants [[6]] :products [[1 2]]}]
        original (-> layout-document
                     (update :objects merge {19 {:kind :arrow :from [35 80] :to [190 52]}
                                             21 {:kind :arrow :from [193 64] :to [50 105]}})
                     (assoc-in [:schemes 16] steps))
        draft (edit/start original #{[:objects 10]})
        preview (edit/change draft edit/toggle-layout)
        drawing (:layout-preview preview)
        x #(first (get-in drawing [:nodes % :pos]))]
    (is (= original (:base preview)))
    (is (nil? (:layout-error preview)) (:layout-error preview))
    (when drawing
      (is (= (:schemes original) (:schemes drawing)))
      (is (= (:bonds original) (:bonds drawing)))
      (is (or (< (x 4) (x 1) (x 6)) (< (x 6) (x 1) (x 4))))
      (is (zero? (shaft-crossings drawing steps)))
      (is (layout/route-clear? drawing (assoc (layout/route-geometry original steps 14.4 nil) :cycle true) 14.4)))
    (is (nil? (:layout-preview (edit/change preview edit/toggle-layout))))))

(deftest cycles-sharing-a-path-can-place-incoming-and-outgoing-branches
  (let [centres {1 [90 125] 2 [290 110] 3 [180 120] 4 [170 215] 5 [210 20]
                 6 [-55 180] 7 [430 170]}
        nodes (update-vals centres #(hash-map :pos % :elem :N))
        links [[1 3] [3 2] [2 4] [4 1] [2 5] [5 1] [6 1] [2 7]]
        arrows (into {40 {:kind :text :text "Reagent" :pos [233 72]}}
                     (map-indexed (fn [i [a b]] [(+ 10 i) {:kind :arrow :from (centres a) :to (centres b)}])) links)
        steps (mapv (fn [i [a b]] (cond-> {:id (+ 21 i) :arrows [(+ 10 i)] :reactants [[a]] :products [[b]]}
                                    (= i 1) (assoc :above [{:object 40}] :manual-map [[3 2]])))
                    (range) links)
        original (assoc m/blank :nodes nodes :objects arrows :schemes {20 steps})
        drawing (layout/arrange-reaction original steps)
        layout (layout/route-geometry original steps 14.4 nil)
        approach (fn [id atom]
                   (let [{:keys [from to]} (get-in drawing [:objects id])
                         centre (arrange/center (arrange/bounds drawing #{[:nodes atom]}))]
                     (abs (crossings/cross (v/normalize (v/displacement from to) 1)
                                           (v/displacement from centre)))))]
    (is (= (:schemes original) (:schemes drawing)))
    (is (= (m/all-items original) (m/all-items drawing)))
    (is (zero? (shaft-crossings drawing steps)))
    (is (layout/route-clear? drawing (assoc layout :cycle true) 14.4))
    (is (< (approach 16 1) 1e-8))
    (is (< (approach 17 2) 1e-8))))

(deftest native-saves-of-shared-cycles-restore-the-side-of-an-unmoved-caption
  (let [stem "test/fixtures/native/arranged-shared-reaction-cycles"
        xml (fs/readFileSync (str stem ".cdxml") "utf8")
        binary (chemdraw/read (cdx/read (fs/readFileSync (str stem ".cdx"))))
        text-id (fn [document] (some (fn [[id item]] (when (= "Buffer exchange" (:text item)) id)) (:objects document)))
        steps #(first (vals (:schemes %)))
        moved (cdxml/read (str/replace xml #"(<t\s+id=\"70\"\s+p=\")82\.48"
                                       (fn [[_ prefix]] (str prefix "90.48"))))]
    (doseq [doc [binary (cdxml/read xml)]
            :let [route (steps doc) caption (text-id doc)]]
      (is (= 6 (count route)))
      (is (= 28 (count (:nodes doc)) (count (:bonds doc))))
      (is (= (:products (first route)) (:reactants (second route))
             (:reactants (nth route 3)) (:products (last route))))
      (is (= [{:object caption}] (:above (nth route 2))))
      (is (empty? (:below (nth route 2)))))
    (is (= [{:object (text-id moved)}] (:below (nth (steps moved) 2))))
    (is (empty? (:above (nth (steps moved) 2))))))

(deftest a-vertical-cycle-shaft-keeps-its-condition-upright-beside-it
  (let [points [[180 60] [110 100] [110 180] [180 220] [250 180] [250 100]]
        nodes (into {} (map-indexed (fn [i pos] [(inc i) {:pos pos :elem :O}])) points)
        objects (into {20 {:kind :text :text "Solvent exchange" :pos [31 135] :text-anchor "middle"}}
                      (map-indexed (fn [i [from to]] [(+ 10 i) {:kind :arrow :from from :to to}]))
                      (partition 2 1 (conj points (first points))))
        steps (mapv (fn [i] (cond-> {:reactants [[(inc i)]] :products [[(inc (mod (inc i) 6))]] :arrows [(+ 10 i)]}
                             (= i 1) (assoc :above [{:object 20}]))) (range 6))
        ;; The cycle follows shared participants even when the step list is out of order.
        steps (mapv steps [0 2 1 5 4 3])
        drawing (layout/arrange-reaction (assoc m/blank :nodes nodes :objects objects) steps)
        {[fx fy] :from [tx ty] :to} (get-in drawing [:objects 11])
        [_ top right bottom] (arrange/bounds drawing #{[:objects 20]})]
    (is (< (abs (- fx tx)) 1e-8))
    (is (< fy top bottom ty))
    (is (< right fx))
    (is (< (first (get-in drawing [:nodes 2 :pos])) (first (get-in drawing [:nodes 1 :pos]))))))

(defn- compare-native-arrangement [{:keys [name atoms mapping tolerance identities]}]
  (let [load-drawing #(cdxml/read (fs/readFileSync (str "test/fixtures/" %) "utf8"))
        drawn (load-drawing (str "transfer/" name ".cdxml"))
        native (load-drawing (str "native/" name "-native.cdxml"))
        before (vec (reaction-smiles/steps drawn))
        after (vec (reaction-smiles/steps native))
        [mapped-step pair] mapping
        roles #(mapv (fn [step] (select-keys step [:reactants :products :above :below :manual-map :follow-participants?])) %)
        endpoints (fn [doc step] ((juxt :from :to) (get-in doc [:objects (first (:arrows step))])))
        expected (str/join "\n" identities)]
    (is (= (count identities) (count before) (count after)))
    (is (= atoms (count (:nodes drawn)) (count (:nodes native)) (count (:bonds drawn)) (count (:bonds native))))
    (is (= (roles before) (roles after)))
    (is (= [pair] (:manual-map (after mapped-step))))
    (is (every? :follow-participants? after))
    (doseq [[a b] (map vector before after)
            [from to] (map vector (endpoints drawn a) (endpoints native b))]
      (is (< (v/distance from to) tolerance)))
    (doseq [kind [:nodes :objects] [id {:keys [pos]}] (get drawn kind) :when pos]
      (is (< (v/distance pos (get-in native [kind id :pos])) tolerance)))
    (-> (js/Promise.all #js [(reaction-smiles/write drawn) (reaction-smiles/write native)])
        (.then (fn [values] (is (= [expected expected] (vec values))))))))

(deftest chemdraw-preserves-arranged-cycles-and-branches
  (async done
    (-> (js/Promise.all
         #js [(compare-native-arrangement {:name "cyclic-reaction" :atoms 20 :mapping [0 [37 39]] :tolerance 0.007
                                      :identities ["C1CCC(=[O:1])CC1>>C1CCC([OH:1])CC1" "OC1CCCCC1>>C1=CCCCC1" "C1=CCCCC1>>O=C1CCCCC1"]})
              (compare-native-arrangement {:name "branched-cycle" :atoms 33 :mapping [4 [29 40]] :tolerance 0.006
                                      :identities ["C1CCCCC1>>O=C1CCCCC1" "O=C1CCCCC1>>OC1CCCCC1" "OC1CCCCC1>>C1=CCCCC1"
                                                   "C1=CCCCC1>>O=C1CCCCC1" "C1=[CH:1]CCCC1>>Br[CH:1]1CCCCC1"]})
              (compare-native-arrangement {:name "uncrossed-reaction-branches" :atoms 34 :mapping [2 [15 37]] :tolerance 0.007
                                           :identities ["c1ccccc1>>C1CCCC1" "c1ccccc1>>C1CCOCC1"
                                                        "C1CC[CH2:1]C1>>C1C[CH2:1]CN1" "C1CCOCC1>>C1CCNCC1"
                                                        "C1CCNC1>>C1CCCCC1" "C1CCNCC1>>C1CCCCC1"]})])
        (.then (fn [_] (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest arranging-parallel-arrows-twice-preserves-the-baseline
  (let [original (-> layout-document
                     (assoc-in [:objects 19] {:kind :arrow :from [82 43] :to [124 64] :line-type :dash})
                     (update-in [:schemes 16 0 :arrows] conj 19))
        steps (get-in original [:schemes 16])
        once (layout/arrange-reaction original steps)
        twice (layout/arrange-reaction once steps)]
    (is (not= (get-in once [:objects 10 :from]) (get-in once [:objects 19 :from])))
    (is (= (:nodes once) (:nodes twice)))
    (is (= (:objects once) (:objects twice)))))

(deftest extends-a-linked-product-with-one-undoable-placement
  (let [document layout-document
        original (assoc (editor/create document) :selection #{[:objects 10]})
        armed (editor/begin-extension original)
        pointer [215 135]
        axis-locked (editor/pointer-move armed pointer {:shift true})
        preview (editor/refresh-modifiers axis-locked {})
        placed (editor/pointer-down preview pointer {})
        drawing (editor/document placed)
        previous (mapv reactions/normalize-step (get-in document [:schemes 16]))
        steps (get-in drawing [:schemes 16])
        {:keys [arrows reactants products auto-map]} (peek steps)
        [a b] (first products)
        updated (editor/commit placed (assoc-in drawing [:nodes a :elem] :Se))
        edited (editor/document updated)]
    (is (get-in axis-locked [:reaction-extension :preview :blocked?]))
    (is (editor/extension-ready? (:reaction-extension preview)))
    (is (= [[4 5]] reactants))
    (is (= [[4 a] [5 b]] auto-map))
    (is (= previous (pop steps)))
    (is (= previous (pop (get-in edited [:schemes 16]))))
    (is (= [[5 b]] (get-in edited [:schemes 16 2 :auto-map]) (get-in edited [:schemes 16 2 :atom-map])))
    (is (= drawing (editor/document (editor/undo updated))))
    (is (= document (editor/document armed) (editor/document (editor/cancel preview)) (editor/document (editor/undo placed))))
    (is (= (:selection original) (:selection (editor/cancel preview))))
    (is (= (:arrow (get-in preview [:reaction-extension :preview])) (get-in drawing [:objects (first arrows)])))
    (is (not= (get-in armed [:reaction-extension :preview :offset]) (get-in preview [:reaction-extension :preview :offset])))
    (is (= 1 (count (get-in placed [:history :past]))))
    (is (= steps (get-in (cdxml/read (cdxml/write drawing)) [:schemes 16])))))

(deftest extends-a-reactant-into-another-branch-of-the-same-scheme
  (let [document suggestion-document
        step (reactions/normalize-step {:reactants [[1]] :products [[3]] :arrows [8]})
        [base id] (reactions/save-scheme document nil [step])
        plan (extension/prepare base #{[:nodes 1]})
        blocked (extension/preview plan [50 190] false)
        {:keys [document scheme]} (extension/place plan (extension/preview plan [0 190] false))
        [multiple other] (reactions/save-scheme base nil [{:reactants [[1]] :products [[2]] :arrows [7]}])]
    (is (:blocked? blocked) "The earlier direction would draw the shaft through phosphorus")
    (is (thrown-with-msg? js/Error #"clear position" (extension/place plan blocked)))
    (is (extension/placeable? (extension/preview plan [50 190] false true)))
    (is (= id scheme))
    (is (= [[1]] (get-in document [:schemes id 1 :reactants])))
    (is (thrown-with-msg? js/Error #"several schemes" (extension/prepare multiple #{[:nodes 1]})))
    (is (= other (:scheme (extension/prepare multiple #{[:nodes 1] [:objects 7]}))))
    (is (thrown-with-msg? js/Error #"Choose one molecule" (extension/prepare base #{[:nodes 1] [:nodes 2]})))))

(deftest extends-from-the-selected-shaft-and-finds-a-clear-lane
  (let [base (assoc m/blank
                    :nodes {1 {:pos [-95 0]} 2 {:pos [-83 0]} 3 {:pos [0 -13]} 4 {:pos [0 13]}}
                    :bonds {5 {:nodes #{1 2}} 6 {:nodes #{3 4}}}
                    :objects {7 {:kind :arrow :from [-60 0] :to [-20 0]}
                              8 {:kind :arrow :from [-60 10] :to [-20 10] :line-type :dash
                                 :head-type :open :no-go :hash :style {:color "#3B7E88"}}}
                    :schemes {9 [{:reactants [[1 2]] :products [[3 4]] :arrows [7 8]}]})
        obstacle (-> base
                     (assoc-in [:nodes 10] {:pos [30 10]})
                     (assoc-in [:nodes 11] {:pos [50 10]})
                     (m/connect 10 11))
        preview #(extension/preview (extension/prepare %1 #{[:objects 8]}) [100 0] true %2)
        aligned (preview base false)
        centered (preview obstacle false)
        allowed (preview obstacle true)
        heights (fn [{:keys [arrow]}] (mapv (comp second arrow) [:from :to]))]
    (is (= [10 10] (heights aligned) (heights allowed)))
    (is (= [0 0] (heights centered)))
    (is (extension/placeable? centered))
    (is (= {:style {:color "#3B7E88"} :line-type :dash :head-type :open}
           (select-keys (:arrow aligned) [:style :line-type :head-type :no-go])))))

(deftest extension-finds-a-clear-arrow-and-keeps-its-automatic-preview-through-resize
  (let [source (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14 0]}}
                      :bonds {3 {:nodes #{1 2} :ends [1 2]}})
        selection #{[:nodes 1] [:nodes 2]}
        straight (extension/preview (extension/prepare source selection) nil false)
        blocked (assoc-in source [:objects 4] {:kind :text :text "Keep clear" :pos [36 0]})
        armed (-> (assoc (editor/create blocked) :selection selection)
                  (editor/track-pointer [0 0] {}) editor/begin-extension)
        placement (get-in armed [:reaction-extension :preview])
        resized (editor/change-view armed (:view armed) [800 500])
        crowded (assoc-in source [:objects 4] (assoc (m/plus-mark source [0 0]) :span [1000 1000]))]
    (is (zero? (second (:offset straight))))
    (is (not (zero? (second (:offset placement)))))
    (is (= placement (get-in resized [:reaction-extension :preview])))
    (is (nil? (get-in resized [:reaction-extension :point])))
    (is (= blocked (editor/document resized)))
    (is (nil? (extension/preview (extension/prepare crowded selection) nil false)))
    (is (some? (extension/preview (extension/prepare crowded selection) [700 0] false)))))

(deftest extending-a-reaction-tests-the-opening-and-the-arrowhead
  (let [source (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14 0]}})
                   (m/connect 1 2))
        selection #{[:nodes 1] [:nodes 2]}
        plan #(extension/prepare % selection)
        aim [100 0]
        first-preview (extension/preview (plan source) aim false)
        {[_ y :as tip] :to} (:arrow first-preview)
        {:keys [head-length head-width]} (arrows/head-style (:style source))
        wing (v/translate tip [(* -0.75 head-length) (* 0.58 head-width)])
        island (assoc (shapes/from-corners :rectangle
                                          (v/translate wing [-0.1 -0.1])
                                          (v/translate wing [0.1 0.1]))
                      :filled? true)
        frame (shapes/from-corners :rectangle [-16 -26] [150 26])
        framed (assoc source :objects {4 frame})
        occupied (assoc-in framed [:objects 5] island)
        blocked (extension/preview (plan occupied) aim false)]
    (is (= (extension/preview (plan source) nil false)
           (extension/preview (plan framed) nil false)))
    (is (> (second wing) (+ y 0.1)) "The patch sits off the shaft axis")
    (is (= #{5} (:obstructing-artwork blocked)))
    (is (not (extension/placeable? blocked)))
    (is (= first-preview (extension/preview (plan occupied) aim false true)))
    (is (= first-preview (extension/preview (plan (assoc-in occupied [:objects 5 :layer] -1)) aim false)))))

(deftest automatic-extension-checks-the-next-fifteen-degree-stop
  (let [source (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14 0]}})
                   (m/connect 1 2))
        patch (assoc (shapes/from-corners :rectangle [42 -1] [44 1]) :filled? true)
        base (assoc-in source [:objects 4] patch)
        plan (extension/prepare base #{[:nodes 1]})
        snapped (extension/preview plan nil true)
        {:keys [from to]} (:arrow snapped)]
    (is (:blocked? (extension/preview plan [100 0] true)))
    (is (extension/placeable? snapped))
    (is (< (abs (- 15 (v/angle (v/displacement from to)))) 1e-8))))

(defn native-steps [tree]
  (filter #(= 0x800e (:tag %)) (source/objects tree)))

(deftest recover-parallel-steps-when-the-native-table-collapses-them
  (let [arrow (fn [y] {:kind :arrow :from [191 y] :to [248 y] :arrow-type :normal})
        step (fn [id arrow] {:id id :arrows [arrow] :reactants [] :products [[3]]})
        document (assoc m/blank
                        :nodes {1 {:elem :N :pos [60 105]} 2 {:elem :O :pos [170 105]}
                                3 {:elem :S :pos [273 105]}}
                        :objects {10 {:kind :arrow :from [82 105] :to [148 105] :arrow-type :normal}
                                  11 (arrow 101) 12 (arrow 105) 13 (arrow 109)}
                        :schemes {20 [{:id 21 :arrows [10] :reactants [[1]] :products [[2]]}]
                                  22 [(step 23 11)] 24 [(step 25 12)] 26 [(step 27 13)]})
        tree (chemdraw/write-for-transfer document)
        before (chemdraw/read tree)
        raw-product (some #(when (= 21 (:id %)) (get-in % [:properties 0xc02])) (native-steps tree))
        collapse (fn [add-reactant? map-step]
                   (letfn [(visit [{:keys [id children] :as object}]
                             (when-not (#{22 26} id)
                               (cond-> object
                                 (and (= 25 id) add-reactant?) (assoc-in [:properties 0xc01] raw-product)
                                 (= map-step id) (assoc-in [:properties 0xc00]
                                                           (if (= 21 id) [1 0 0 0 2 0 0 0] [2 0 0 0 3 0 0 0]))
                                 (seq children) (assoc :children (into [] (keep visit) children)))))]
                     (chemdraw/read (visit tree))))
        roles #(mapv (fn [step] (select-keys step [:arrows :reactants :products]))
                     (reaction-smiles/steps %))
        collapsed (collapse true nil)
        mapped-upstream (collapse true 21)
        notice? #(some (fn [warning] (str/includes? warning "close parallel arrows")) %)]
    (is (seq raw-product))
    (is (= 4 (count (roles before))))
    (is (= (roles before) (roles collapsed)))
    (is (some #(= :restored-reaction-routes (:kind %)) (:warnings collapsed)))
    (is (= (roles before) (roles (cdxml/read (cdxml/write-for-transfer collapsed)))))
    (is (= 2 (count (roles (collapse false nil)))))
    (is (= 2 (count (roles (collapse true 25)))))
    (is (= (roles before) (roles mapped-upstream)))
    (is (= [[1 2]] (:atom-map (first (reaction-smiles/steps mapped-upstream)))))
    (doseq [warnings [cdxml/export-warnings chemdraw/export-warnings]]
      (is (notice? (warnings document)))
      (is (not (notice? (warnings (m/delete-selection document #{[:objects 11] [:objects 13]}))))))))

(deftest chem-draw-resave-recovers-the-roles-of-an-inserted-intermediate
  (let [transfer "test/fixtures/transfer/insert-reaction-intermediate.cdxml"
        native "test/fixtures/native/insert-reaction-intermediate-resaved.cdx"
        authored (cdxml/read (fs/readFileSync transfer "utf8"))
        tree (cdx/read (fs/readFileSync native))
        recovered (chemdraw/read tree)
        steps reaction-smiles/steps
        [raw] (native-steps tree)
        steps-roles #(mapv (fn [step] (select-keys step [:reactants :products :above])) (steps %))
        final-arrow (first (:arrows (last (steps recovered))))
        edit-native (fn [tag id props]
                      (letfn [(visit [object]
                                (if (and (= tag (:tag object)) (= id (:id object)))
                                  (update object :properties merge props)
                                  (update object :children #(mapv visit %))))]
                        (chemdraw/read (visit tree))))
        moved (edit-native 0x8021 final-arrow {0x207 (chemdraw/point3 [375 85])})
        pair [1 25]
        map-bytes (vec (mapcat #(cdx/bytes % 4) pair))
        mapped (edit-native 0x800e (:id raw) {0xc00 map-bytes 0xc07 map-bytes})]
    (is (= 2 (count (native-reactions/native-ids raw :reactants))))
    (is (= (steps-roles authored) (steps-roles recovered)))
    (is (= 1 (count (:schemes recovered))))
    (is (= 1 (count (:reactants (last (steps recovered))))))
    (is (= 2 (count (:reactants (last (steps moved))))))
    (is (= 2 (count (:reactants (last (steps mapped))))))
    (is (= [pair] (:manual-map (last (steps mapped)))))))

(deftest condition-only-steps-retain-their-authored-roles
  (let [drawing (assoc m/blank
                       :nodes {1 {:elem :O :pos [25 25]} 2 {:elem :N :pos [95 64]} 3 {:elem :O :pos [160 25]}}
                       :objects {4 {:kind :arrow :from [60 90] :to [130 90]}
                                 5 {:kind :text :text "Heat" :pos [91 78]}})
        [document] (reactions/save-scheme drawing nil [{:arrows [4] :above [{:object 5}]}])
        object-tag-name #(apply str (map char (get-in % [:properties 0x8])))
        edit (fn edit [object id change]
               (if (= (:id object) id) (change object)
                   (update object :children #(mapv (fn [child] (edit child id change)) %))))
        native (fn [document]
                 (let [tree (chemdraw/write-for-transfer document)
                       molecules (:molecules (native-reactions/project tree document))
                       fragment (fn [atom] (some (fn [[id {:keys [atoms]}]] (when (= [atom] atoms) id)) molecules))
                       ids (fn [& ids] (into [] (mapcat #(cdx/bytes % 4)) ids))
                       [raw] (native-steps tree)]
                   {:step (:id raw) :product (fragment 3)
                    :tree (edit tree (:id raw)
                                #(update % :properties merge {0xc01 (ids (fragment 1)) 0xc05 (ids 5 (fragment 2))}))}))
        {:keys [step product tree]} (native document)
        read #(chemdraw/read (cdx/read (cdx/write %)))
        repaired (read tree)
        strip (fn strip [object]
                (update object :children #(into [] (comp (remove (fn [child]
                                                                   (and (= 0x8011 (:tag child))
                                                                        (str/starts-with? (object-tag-name child)
                                                                                          native-reactions/unassigned-tag-prefix))))
                                                         (map strip)) %)))
        mapped (edit tree step #(update % :properties merge {0xc02 (cdx/bytes product 4)
                                                               0xc00 [1 0 0 0 3 0 0 0]}))
        roles (fn [doc] (select-keys (first (reaction-smiles/steps doc)) [:reactants :products :above :below]))]
    (is (= {:reactants [] :products [] :above [{:object 5}] :below []} (roles repaired) (roles document)))
    (is (= (:nodes document) (into {} (map (fn [[id atom]] [id (select-keys atom [:pos :elem])])) (:nodes repaired))))
    (is (some #(= :restored-reaction-roles (:kind %)) (:warnings repaired)))
    (is (= (roles document) (roles (cdxml/read (cdxml/write-for-transfer repaired)))))
    (doseq [native [(:tree (native (assoc-in document [:nodes 1 :pos] [25 90])))
                    (edit tree 1 #(assoc-in % [:properties 0x200] (cdx/point [27 25])))
                    (strip tree) mapped]]
      (let [step (roles (read native))]
        (is (= [[1]] (:reactants step)))
        (is (= [{:object 5} {:atoms [2]}] (:above step)))))))

(deftest native-resave-with-nearby-molecules-keeps-the-condition-only-step
  (let [name "condition-only-roundtrip"
        load-xml #(cdxml/read (fs/readFileSync (str "test/fixtures/" % "/" name ".cdxml") "utf8"))
        before (load-xml "transfer")
        binary (-> (fs/readFileSync (str "test/fixtures/native/" name ".cdx")) cdx/read chemdraw/read)]
    (doseq [document [binary (load-xml "native")]]
      (let [[step & others] (reaction-smiles/steps document)
            [raw] (native-steps (get-in document [:cdx-source :tree]))]
        (is (empty? others))
        (is (= 15 (count (:nodes before)) (count (:nodes document))))
        (is (= (into {} (map (fn [[id bond]] [id (select-keys bond [:ends :order])])) (:bonds before))
               (into {} (map (fn [[id bond]] [id (select-keys bond [:ends :order])])) (:bonds document))))
        (is (= 1 (count (native-reactions/native-ids raw :reactants))))
        (is (= 2 (count (native-reactions/native-ids raw :above))))
        (is (every? empty? ((juxt :reactants :products :below) step)))
        (is (= ["Heat"] (mapv #(get-in document [:objects (:object %) :text]) (:above step))))
        (is (some #(= :restored-reaction-roles (:kind %)) (:warnings document)))
        (is (str/includes? (cdxml/write-for-transfer document) route-witness/tag-prefix))))))

(deftest an-independent-chem-draw-edit-leaves-an-untouched-reaction-recoverable
  (let [xml (fs/readFileSync "test/fixtures/transfer/independent-edited-schemes.cdxml" "utf8")
        document (cdxml/read xml)
        tree (get-in document [:cdx-source :tree])
        raw (some #(when (= [32] (native-reactions/native-ids % :arrows)) %) (native-steps tree))
        schemes (into {} (map (juxt :id identity)) (filter #(= 0x800d (:tag %)) (source/objects tree)))
        steps-by-arrow (fn [doc] (into {} (map (juxt (comp first :arrows) identity)) (reaction-smiles/steps doc)))
        moved-position (get-in document [:nodes 52 :pos])
        read-tree #(chemdraw/read (cdx/read (cdx/write %)))
        joined-tree (letfn [(visit [{:keys [id children] :as object}]
                               (cond
                                 (= 87 id) nil
                                 (= 34 id) (update object :children into (:children (schemes 87)))
                                 (seq children) (assoc object :children (into [] (keep visit) children))
                                 :else object))]
                      (visit tree))]
    (is (= [37] (native-reactions/native-ids raw :reactants)))
    (is (= [33 38] (native-reactions/native-ids raw :above)))
    (is (< (v/distance [294.075821 296] moved-position) 0.001))
    (doseq [reopened [document (read-tree tree)
                      (cdxml/read (cdxml/write-for-transfer document))
                      (svg/read (svg/write document))]]
      (let [{annotation 32 upstream 83 downstream 84} (steps-by-arrow reopened)]
        (is (= 2 (count (:schemes reopened))))
        (is (= {:above [{:object 33}] :below [] :reactants [] :products []}
               (select-keys annotation [:above :below :reactants :products])))
        (is (= (:products upstream) (:reactants downstream)))
        (is (= [[46 52]] (:manual-map downstream)))
        (is (< (v/distance moved-position (get-in reopened [:nodes 52 :pos])) 0.001))))
    (let [native (read-tree joined-tree)
          {annotation 32 downstream 84} (steps-by-arrow native)]
      (is (= 1 (count (:schemes native))))
      (is (= [[[1 2 3 4 5 6 13 14 15]] [{:object 33} {:atoms [20 21 22 23 24 25]}]]
             ((juxt :reactants :above) annotation)))
      (is (= [[46 52]] (:manual-map downstream))))))

(deftest chem-draw-resave-preserves-automatic-maps-through-an-intermediate
  (let [fixture "test/fixtures/native/mapped-intermediate-resaved"
        binary (chemdraw/read (cdx/read (fs/readFileSync (str fixture ".cdx"))))
        xml (cdxml/read (fs/readFileSync (str fixture ".cdxml") "utf8"))
        expected [[[13 41]] [[41 27]]]
        pair [41 27]
        steps reaction-smiles/steps]
    (doseq [document [binary xml]]
      (let [raw (native-steps (get-in document [:cdx-source :tree]))
            [upstream downstream] (steps document)
            uses-arrow? #(seq (native-reactions/native-ids % :arrows))
            edited (m/map-scheme-steps document #(if (= (:id downstream) (:id %))
                                                  (reactions/remove-pair % pair) %))]
        ;; ChemDraw reverses the second pair in both formats and emits a page-level map.
        (is (= #{[13 41] [27 41] [13 27]} (into #{} (map #(native-reactions/native-ids % :auto-map)) raw)))
        (is (= [[13 27]] (mapv #(native-reactions/native-ids % :auto-map) (remove uses-arrow? raw))))
        (is (= 2 (count (steps document))))
        (is (= expected (mapv :auto-map (steps document)) (mapv :atom-map (steps document))))
        (is (every? (comp empty? :manual-map) (steps document)))
        (is (= (:products upstream) (:reactants downstream)))
        (is (= 21 (count (:nodes document)) (count (:bonds document))))
        (is (= 1 (count (filter #(= 2 (:order %)) (vals (:bonds document))))))
        (doseq [reopened [(chemdraw/read (chemdraw/write edited)) (cdxml/read (cdxml/write edited))]]
          (is (= [[[13 41]] []] (mapv :auto-map (steps reopened))))
          (is (= [[[13 41]] []] (mapv :atom-map (steps reopened)))))))))

(deftest native-retarget-resave-keeps-the-assigned-products
  (async done
    (let [load #(cdxml/read (fs/readFileSync (str "test/fixtures/" % "/retargeted-reaction.cdxml") "utf8"))
          original (load "transfer")
          resaved (load "native")
          tree (get-in resaved [:cdx-source :tree])
          steps #(first (vals (:schemes %)))
          roles #(select-keys % [:reactants :products :above :below :manual-map])
          edit-native (fn [tag id props]
                        (letfn [(visit [object]
                                  (if (and (= tag (:tag object)) (= id (:id object)))
                                    (update object :properties merge props)
                                    (update object :children #(mapv visit %))))]
                          (chemdraw/read (visit tree))))
          products #(get (first (steps %)) :products)
          moved-molecule (edit-native 0x8004 13 {0x200 (cdx/point [278 100])})
          moved-arrow (edit-native 0x8021 60 {0x207 (chemdraw/point3 [148.8 101])})
          manual-pair [[1 13]]
          map-bytes (vec (mapcat #(cdx/bytes % 4) (first manual-pair)))
          mapped (edit-native 0x800e 63 {0xc00 map-bytes 0xc07 map-bytes})]
      (is (= [56 55] (native-reactions/native-ids (first (native-steps tree)) :products)))
      (is (= (mapv roles (steps original)) (mapv roles (steps resaved))))
      (is (= [[25 26 27 28 29 30]] (products resaved) (:reactants (second (steps resaved)))))
      (is (= "Heat" (get-in resaved [:objects 52 :text])))
      (is (= #{[:objects 60]} (:items (first (filter #(= :restored-reaction-roles (:kind %)) (:warnings resaved))))))
      (doseq [written [(cdx/read (chemdraw/write-binary resaved))
                       (get-in (cdxml/read (cdxml/write resaved)) [:cdx-source :tree])]]
        (is (= [56] (native-reactions/native-ids (first (native-steps written)) :products))))
      (doseq [edited [moved-molecule moved-arrow mapped]]
        (is (= [[25 26 27 28 29 30] [13 14 15 16 17 18]] (products edited))))
      (is (= manual-pair (:manual-map (first (steps mapped)))))
      (-> (js/Promise.all #js [(reaction-smiles/write original) (reaction-smiles/write resaved)])
          (.then (fn [smiles]
                   (is (= ["C1CCCCC1>>c1ccccc1\nc1ccccc1>>C1CCCC1\nC1CCCCC1"
                           "C1CCCCC1>>c1ccccc1\nc1ccccc1>>C1CCCC1\nC1CCCCC1"] (vec smiles)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-resaves-recover-the-chosen-route-at-a-shared-intermediate
  (let [path "test/fixtures/native/shared-intermediate-routes"
        binary (cdx/read (fs/readFileSync (str path ".cdx")))
        xml (cdxml/read (fs/readFileSync (str path ".cdxml") "utf8"))]
    (doseq [[tree document] [[binary (chemdraw/read binary)] [(get-in xml [:cdx-source :tree]) xml]]]
      (let [[[separate] [arrival departure]] (sort-by count (vals (:schemes document)))
            shaft #(get-in document [:objects (first (:arrows %))])
            direction #(apply v/displacement ((juxt :from :to) (shaft %)))]
        (is (= [1 1 2] (sort (vals (frequencies (mapcat #(native-reactions/native-ids % :arrows)
                                                          (native-steps tree)))))))
        (is (= [1 2] (sort (map count (vals (:schemes document))))))
        (is (= 23 (count (:nodes document)) (count (:bonds document))))
        (is (= (:products separate) (:products arrival) (:reactants departure)))
        (is (pos? (first (direction separate))))
        (is (neg? (second (direction arrival))))
        (is (pos? (first (direction departure))))
        (is (= "Wash" (get-in document [:objects (get-in departure [:above 0 :object]) :text])))
        (is (some #(= :restored-reaction-routes (:kind %)) (:warnings document)))))))

(deftest a-native-save-can-collapse-both-sides-of-a-grouped-reaction-into-a-condition
  (let [path "test/fixtures/native/grouped-reaction-control"
        xml (cdxml/read (fs/readFileSync (str path ".cdxml") "utf8"))
        tree (cdx/read (fs/readFileSync (str path ".cdx")))
        binary (chemdraw/read tree)
        without-mark (fn visit [object]
                       (update object :children
                               (fn [children]
                                 (->> children
                                      (remove #(and (= 0x8011 (:tag %))
                                                    (str/starts-with? (apply str (map char (get-in % [:properties 0x8])))
                                                                      native-reactions/unassigned-tag-prefix)))
                                      (mapv visit)))))
        roles (fn [document]
                (let [[step] (reaction-smiles/steps document)]
                  (select-keys step [:reactants :products :above :below])))
        expected {:reactants [[1 2 3 4 5 6]] :products [[13 14 15 16 17 18]] :above [] :below []}]
    (is (= [] (native-reactions/native-ids (first (native-steps tree)) :reactants)))
    (is (= [41] (native-reactions/native-ids (first (native-steps tree)) :products)))
    (doseq [document [xml binary]]
      (is (= 18 (count (:bonds document))))
      (is (= 2 (count (:groups document))))
      (is (= expected (roles document)))
      (is (some #(= :restored-reaction-routes (:kind %)) (:warnings document)))
      (is (some #(str/includes? % "both sides share a group") (chemdraw/reaction-warnings document)))
      (is (= expected (roles (cdxml/read (cdxml/write document)))))
      (is (= expected (roles (-> document chemdraw/write-binary cdx/read chemdraw/read)))))
    (let [native (roles (chemdraw/read (without-mark tree)))]
      (is (= [] (:reactants native)))
      (is (= [[25 26 27 28 29 30]] (:products native)))
      (is (= [{:atoms (vec (concat (range 1 7) (range 13 19)))}] (:above native))))))

(deftest a-native-save-can-treat-a-whole-route-group-as-one-participant
  (let [fixture (fs/readFileSync "test/fixtures/native/reused-grouped-route.cdxml" "utf8")
        document (cdxml/read fixture)
        reparsed (-> document chemdraw/write-binary cdx/read chemdraw/read)]
    (doseq [drawing [document reparsed]]
      (is (= 35 (count (:bonds drawing))))
      (is (= 2 (count (:groups drawing))))
      (is (= 2 (count (:schemes drawing))))
      (doseq [[_ [a b]] (:schemes drawing)]
        (is (= (:products a) (:reactants b)))
        (is (= [[6] [6] [5]]
               (mapv #(mapv count %) [(:reactants a) (:products a) (:products b)])))
        (is (= ["Pd/C" "Heat"]
               (mapv #(get-in drawing [:objects (get-in % [:above 0 :object]) :text]) [a b])))))))

(deftest chemdraw-resaves-the-exported-route-with-editable-participants
  (let [fixture (fs/readFileSync "test/fixtures/native/projected-grouped-route.cdxml" "utf8")
        document (cdxml/read fixture)
        tree (get-in document [:cdx-source :tree])
        nodes (fn [id]
                (let [fragment (some #(when (= id (:id %)) %) (source/objects tree))]
                  (is (= 0x8003 (:tag fragment)))
                  (into #{} (comp (filter #(= 0x8004 (:tag %))) (map :id)) (:children fragment))))]
    (is (= 2 (count (:groups document))))
    (is (= 35 (count (:bonds document))))
    (is (= 4 (count (native-steps tree))))
    (is (not-any? #(= :restored-reaction-routes (:kind %)) (:warnings document)))
    (let [roles (fn [step] (mapv #(set (map nodes (native-reactions/native-ids step %)))
                                m/reaction-molecule-roles))
          saved (set (map roles (native-steps tree)))
          reopened (set (map (fn [step] (mapv #(reactions/molecule-sets step %) m/reaction-molecule-roles))
                             (reaction-smiles/steps document)))]
      (is (= saved reopened))
      (is (= [5 5 6 6] (sort (map (comp count first second) saved)))))))

(deftest exported-reaction-groups-retain-their-hierarchy-and-native-participants
  (let [route (into (m/molecular-items layout-document #{1 2 3 4 5 6})
                    (map #(vector :objects %) [10 11 12 13 14]))
        [inner _ inner-id] (m/group-items layout-document route)
        [document _ outer-id] (m/group-items inner #{[:groups inner-id] [:objects 15]})
        xml (cdxml/read (cdxml/write-for-transfer document))
        tree (cdx/read (chemdraw/write-binary document))
        roles #(mapv reactions/atom-roles (reaction-smiles/steps %))
        expected-groups #{inner-id outer-id}
        visitors [[(get-in xml [:cdx-source :tree]) xml] [tree (chemdraw/read tree)]]]
    (doseq [[wire reopened] visitors]
      (let [fragments (into #{} (comp (filter #(= 0x8003 (:tag %))) (map :id)) (source/objects wire))]
        (is (= expected-groups (native-groups/projected-group-ids wire)))
        (is (not-any? #(= 0x8002 (:tag %)) (source/objects wire)))
        (is (every? (fn [step]
                      (every? #(and (seq %) (every? fragments %))
                              (map #(native-reactions/native-ids step %) m/reaction-molecule-roles)))
                    (native-steps wire))))
      (is (= (:groups document) (:groups reopened)))
      (is (= (roles document) (roles reopened))))
    (let [without-roles (cdxml/read (cdxml/write (dissoc xml :schemes)))
          wire (get-in without-roles [:cdx-source :tree])]
      (is (= (:groups document) (:groups without-roles)))
      (is (empty? (native-groups/projected-group-ids wire)))
      (is (= 2 (count (filter #(= 0x8002 (:tag %)) (source/objects wire))))))
    (let [[after] (m/ungroup-items xml #{[:groups outer-id]})
          reopened (cdxml/read (cdxml/write-for-transfer after))]
      (is (= #{inner-id} (set (keys (:groups reopened)))))
      (is (= #{inner-id} (native-groups/projected-group-ids (get-in reopened [:cdx-source :tree])))))
    (let [path (conj (get-in xml [:nodes 1 :cdx-path]) :children)
          tags (get-in (get-in xml [:cdx-source :tree]) path)
          membership? #(and (= 0x8011 (:tag %)) (native-groups/tag-bytes? (get-in % [:properties 0x8])))
          first-tag (first (filter membership? tags))
          incomplete (update-in (get-in xml [:cdx-source :tree]) path #(filterv (complement membership?) %))
          duplicated (update-in (get-in xml [:cdx-source :tree]) path conj first-tag)
          partial (chemdraw/read incomplete)]
      (is (some? first-tag))
      (is (empty? (:groups partial)))
      (is (some #(= :changed-reaction-artwork-group (:kind %)) (:warnings partial)))
      (is (= #{outer-id} (set (keys (:groups (chemdraw/read duplicated)))))))))

(deftest native-resave-orients-the-atom-pairs-of-a-prepended-step
  (async done
    (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/precursor-route.cdxml" "utf8"))
          tree (cdx/read (fs/readFileSync "test/fixtures/native/precursor-route.cdx"))
          native (chemdraw/read tree)
          roles (fn [document]
                  (mapv #(select-keys % [:reactants :products :atom-map :auto-map :manual-map :follow-participants?])
                        (reaction-smiles/steps document)))
          pairs (:atom-map (first (roles source)))
          arrow-ends (fn [document]
                       (mapv (fn [{[arrow] :arrows}]
                               ((juxt :from :to) (get-in document [:objects arrow])))
                             (reaction-smiles/steps document)))]
      (is (= 6 (count pairs)))
      (is (= (vec (mapcat reverse pairs))
             (native-reactions/native-ids (first (native-steps tree)) :atom-map)))
      (is (= (vec (mapcat identity pairs))
             (native-reactions/native-ids (first (native-steps (chemdraw/write native))) :atom-map)))
      (is (= (roles source) (roles native)))
      (is (= (mapv (comp :pos val) (sort-by key (:nodes source)))
             (mapv (comp :pos val) (sort-by key (:nodes native)))))
      (is (= (arrow-ends source) (arrow-ends native)))
      (-> (js/Promise.all #js [(reaction-smiles/write source) (reaction-smiles/write native)])
          (.then (fn [values]
                   (is (= (aget values 0) (aget values 1)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest native-resave-restores-a-map-assigned-to-the-wrong-step
  (let [tree (cdx/read (fs/readFileSync "test/fixtures/native/reaction-arrow-manual.cdx"))
        restored (chemdraw/read tree)
        [first-step second-step] (reaction-smiles/steps restored)
        pair [28 13]
        moved-arrow (fn visit [object]
                      (if (and (= 65 (:id object)) (= 0x8021 (:tag object)))
                        (assoc-in object [:properties 0x207] (chemdraw/point3 [269 123]))
                        (update object :children #(mapv visit %))))
        edited (chemdraw/read (moved-arrow tree))]
    (is (= (reverse pair) (native-reactions/native-ids (first (native-steps tree)) :manual-map)))
    (is (= (:products first-step) (:reactants second-step)))
    (is (empty? (:atom-map first-step)))
    (is (= [pair] (:atom-map second-step) (:manual-map second-step)))
    (is (empty? (:auto-map second-step)))
    (is (:follow-participants? first-step))
    (is (not (:follow-participants? second-step)))
    (is (= [{:object 52}] (:above second-step)))
    (is (= [121.60000610351562 121.60000610351562] (mapv second ((juxt :from :to) (get-in restored [:objects 65])))))
    (is (= [(vec (reverse pair))] (:manual-map (first (reaction-smiles/steps edited)))))
    (let [schemes (filter #(= 0x800d (:tag %)) (source/objects (chemdraw/write restored)))
          [first-step second-step] (mapcat :children schemes)]
      (is (empty? (native-reactions/native-ids first-step :atom-map)))
      (is (= pair (native-reactions/native-ids second-step :atom-map))))))

(deftest native-branch-resaves-keep-the-authored-step-order
  (let [path "test/fixtures/native/branched-extension-resaved"
        xml (cdxml/read (fs/readFileSync (str path ".cdxml") "utf8"))
        binary (chemdraw/read (cdx/read (fs/readFileSync (str path ".cdx"))))
        first-tag (text/utf8 "/molsketch/reaction-step-order/26/0")
        remove-first-tag (fn strip [object]
                           (update object :children
                                   #(into [] (comp (remove (fn [child] (= first-tag (get-in child [:properties 0x8]))))
                                                   (map strip)) %)))
        steps #(first (vals (:schemes %)))
        oxygen-product? (fn [document step]
                          (boolean (some #(= :O (get-in document [:nodes % :elem])) (mapcat identity (:products step)))))]
    (doseq [document [xml binary]]
      (let [route (steps document)
            edited (cdxml/read (cdxml/write (assoc-in document [:style :line-width] 1.25)))]
        (is (= [true false] (mapv #(oxygen-product? document %) route)))
        (is (apply = (map :reactants route)))
        (is (= [6 6] (mapv (comp count :atom-map) route)))
        (is (= (mapv :atom-map route) (mapv :auto-map route)))
        (is (= [true false] (mapv #(oxygen-product? edited %) (steps edited))))))
    (let [incomplete (chemdraw/read (remove-first-tag (get-in xml [:cdx-source :tree])))]
      (is (= [false true] (mapv #(oxygen-product? incomplete %) (steps incomplete)))))))

(deftest native-resave-restores-the-order-of-a-moved-condition-selection
  (let [authored (cdxml/read (fs/readFileSync "test/fixtures/transfer/moved-condition-selection.cdxml" "utf8"))
        resaved (-> (fs/readFileSync "test/fixtures/native/moved-condition-selection.cdx") cdx/read chemdraw/read)
        steps #(first (vals (:schemes %)))
        captions (fn [document]
                   (mapv #(get-in document [:objects (:object %)]) (:below (first (steps document)))))
        expected (captions authored)
        actual (captions resaved)
        second-step (second (steps resaved))]
    (is (= ["H2O" "Heat"] (mapv :text expected) (mapv :text actual)))
    (is (= (mapv :pos expected) (mapv :pos actual)))
    (is (= [["H" 0] ["2" 32] ["O" 0]] (mapv (juxt :text :face) (:runs (first actual)))))
    (is (= 17 (count (:bonds resaved))))
    (is (= (:products (first (steps resaved))) (:reactants second-step)))
    (is (empty? (concat (:above second-step) (:below second-step))))))

(deftest native-resaves-keep-formatted-captions-pasted-as-literal-scripts
  (let [fixture "test/fixtures/native/styled-literal-reaction-captions"
        source (cdxml/read (fs/readFileSync "test/fixtures/transfer/styled-literal-reaction-captions.cdxml" "utf8"))
        xml (cdxml/read (fs/readFileSync (str fixture ".cdxml") "utf8"))
        binary (-> (str fixture ".cdx") fs/readFileSync cdx/read chemdraw/read)
        steps #(first (vals (:schemes %)))
        conditions (fn [document]
                     (mapv #(get-in document [:objects (get-in % [:above 0 :object])]) (steps document)))
        original (conditions source)]
    (doseq [document [xml binary]
            :let [[first-step second-step] (steps document)
                  captions (conditions document)]]
      (is (= 28 (count (:nodes document))))
      (is (= 27 (count (:bonds document))))
      (is (= 2 (count (steps document))))
      (is (= (:products first-step) (:reactants second-step)))
      (is (= ["–H2O" "H2 / Pd"] (mapv :text captions)))
      (is (= [[["–H" 0] ["2" 32] ["O" 0]] [["H" 0] ["2" 32] [" / Pd" 0]]]
             (mapv #(mapv (juxt :text :face) (:runs %)) captions)))
      (is (every? #(= ["Helvetica" 9] ((juxt :font :size) %)) (mapcat :runs captions)))
      (is (every? #(< % 0.01) (map v/distance (map :pos original) (map :pos captions)))))))

(deftest native-resaves-restore-only-unambiguous-reaction-separators
  (let [xml (cdxml/read (fs/readFileSync "test/fixtures/native/reaction-route.cdxml" "utf8"))
        binary (chemdraw/read (cdx/read (fs/readFileSync "test/fixtures/native/reaction-route.cdx")))
        tree (get-in xml [:cdx-source :tree])
        separator (first (filter #(= 56 (:id %)) (source/objects tree)))
        duplicated (chemdraw/read (update-in tree [:children 0 :children] conj (assoc separator :id 999)))
        unlinked (-> xml (m/map-scheme-steps #(assoc % :pluses [])) cdxml/write cdxml/read)
        [copy] (m/append-document xml xml [0 180])
        copied (chemdraw/write copy)
        without-standard-link (fn omit [object]
                                (-> object (update :children #(mapv omit %))
                                    (update :properties dissoc 0xc03)))
        reopened (chemdraw/read (without-standard-link copied))]
    (doseq [document [xml binary]]
      (let [[first-step second-step] (first (vals (:schemes document)))]
        (is (every? #(not (contains? (:properties %) 0xc03)) (native-steps (get-in document [:cdx-source :tree]))))
        (is (= [56] (:pluses first-step)))
        (is (empty? (:pluses second-step)))
        (is (= (:products first-step) (:reactants second-step)))
        (is (= "+" (get-in document [:objects 56 :text])))
        (is (= [59 60] (mapv #(get-in % [:above 0 :object]) [first-step second-step])))))
    (is (= ["−H₂O" "H₂ / Pd"] (mapv #(get-in xml [:objects % :text]) [59 60])))
    (is (empty? (get-in (first (vals (:schemes duplicated))) [0 :pluses])))
    (is (every? (comp empty? :pluses) (mapcat val (:schemes unlinked))))
    (is (not (re-find #"/molsketch/reaction-separator/" (cdxml/write unlinked))))
    (is (= (:schemes copy) (:schemes reopened)))))

(deftest chem-draw-unicode-conditions-survive-import-and-composition
  (let [tree (cdx/read (fs/readFileSync "test/fixtures/native/reaction-route.cdx"))
        origin (chemdraw/read tree)
        caption-ids [59 60]
        expected ["−H₂O" "H₂ / Pd"]
        conditions (fn [doc ids] (mapv #(get-in doc [:objects % :text]) ids))
        serialize #(cdx/read (chemdraw/write-binary %))
        record (fn [tree id tag]
                 (some #(when (and (= 0x8006 (:tag %)) (= id (:id %))) (chemdraw/prop % tag))
                       (source/objects tree)))
        original (mapv #(record tree % 0x709) caption-ids)
        host (cdxml/read "<CDXML><fonttable><font id='21' name='Arial'/></fonttable>
                           <page id='8'><t id='59' p='80 80'><s font='21'>Host</s></t></page></CDXML>")
        [copied selection id-map] (m/append-document host origin [260 120])
        copied-ids (mapv #(id-map [:objects %]) caption-ids)
        edited (update-in origin [:objects 59] assoc :text "H₂O, 20 °C" :runs [{:text "H₂O, 20 °C"}])]
    (is (nil? (record tree 59 0x700)))
    (is (= ["H"] (mapv :text (text/read-runs (record tree 60 0x700) (chemdraw/font-table tree) [] 21))))
    (is (= expected (conditions origin caption-ids)))
    (is (= expected (conditions (cdxml/read (cdxml/write origin)) caption-ids)))
    (is (= expected (conditions (cdxml/read (cdxml/write-for-transfer origin)) caption-ids)))
    (is (= expected (conditions (svg/read (svg/write origin)) caption-ids)))
    (let [output (serialize origin)]
      (is (= original (mapv #(record output % 0x709) caption-ids)))
      (is (= expected (conditions (chemdraw/read output) caption-ids))))
    (doseq [document [copied (m/copy-document copied selection)]]
      (let [output (serialize document)
            reopened (chemdraw/read output)]
        (is (= expected (conditions reopened copied-ids)))
        (is (= expected (conditions (cdxml/read (cdxml/write document)) copied-ids)))
        (is (= ["Helvetica" "Helvetica"] (mapv #(get-in reopened [:objects % :runs 0 :font]) copied-ids)))
        (is (= (:schemes document) (:schemes reopened)))))
    (let [output (serialize edited)]
      (is (nil? (record output 59 0x709)))
      (is (= ["H2O, 20 °C" "H₂ / Pd"] (conditions (chemdraw/read output) caption-ids))))))

(deftest reaction-transfer-unwraps-the-hidden-chord
  (let [input (cdxml/read (fs/readFileSync "test/fixtures/transfer/curved-reaction-condition.cdxml" "utf8"))
        tree (chemdraw/write-for-transfer input)
        [hidden & others] (filter chords/hidden? (source/objects tree))
        [first-step] (reaction-smiles/steps input)
        [arrow-id] (:arrows first-step)
        original (get-in input [:objects arrow-id])
        reconnected (native-reactions/redirect-arrows tree {arrow-id (:id hidden)})
        xml (cdxml/read (cdxml/write-for-transfer input))
        arc-only (m/copy-document input #{[:objects arrow-id]})]
    (is (some? hidden))
    (is (empty? others))
    (is (not-any? chords/hidden? (source/objects (chemdraw/write-for-transfer arc-only))))
    (doseq [result [(chemdraw/read tree) (chemdraw/read reconnected) xml]]
      (is (= (reaction-smiles/steps input) (reaction-smiles/steps result)))
      (is (= (set (keys (:objects input))) (set (keys (:objects result)))))
      (is (= (:arc original) (get-in result [:objects arrow-id :arc])))
      (is (empty? (:groups result))))))

(deftest unchanged-native-arcs-keep-their-existing-reaction-links
  (let [xml (fs/readFileSync "test/fixtures/native/curved-reaction-condition.cdxml" "utf8")
        ;; Use the native tables alone to model an imported ChemDraw route.
        input (cdxml/read (str/replace xml #"<objecttag\b[^>]*(?:/>|>\s*</objecttag>)" ""))
        [step] (reaction-smiles/steps input)
        [arrow-id] (:arrows step)
        companion? #(= arrow-id (chords/compatibility-target %))
        [legacy] (filter companion? (source/objects (get-in input [:cdx-source :tree])))
        edited (-> input
                   (assoc-in [:objects 40 :text] "Warm")
                   (assoc-in [:objects 40 :runs 0 :text] "Warm"))
        original-step (first (filter #(= (:id step) (:id %)) (native-steps (get-in input [:cdx-source :tree]))))]
    (is (some? legacy))
    (is (= [(:id legacy)] (native-reactions/native-ids original-step :arrows)))
    (doseq [document [input edited]
            tree [(cdx/read (chemdraw/write-binary document))
                  (get-in (cdxml/read (cdxml/write-for-transfer document)) [:cdx-source :tree])]]
      (let [native (first (filter #(= (:id step) (:id %)) (native-steps tree)))
            reopened (chemdraw/read tree)]
        (is (= [(:id legacy)] (native-reactions/native-ids native :arrows)))
        (is (= (:schemes input) (:schemes reopened)))
        (is (= (get-in document [:objects 40 :text]) (get-in reopened [:objects 40 :text])))
        (is (empty? (map :id (filter chords/hidden? (source/objects tree)))))))))

(deftest a-moved-native-arc-keeps-its-compatibility-graphic-in-the-same-group
  (let [original (cdxml/read (fs/readFileSync "test/fixtures/native/curved-reaction-condition.cdxml" "utf8"))
        [step] (reaction-smiles/steps original)
        [arrow-id] (:arrows step)
        input (m/transform-selection original #{[:objects arrow-id]} #(v/translate % [1 -2]))
        companion? #(= arrow-id (chords/compatibility-target %))
        [legacy] (filter companion? (source/objects (get-in original [:cdx-source :tree])))
        tree (chemdraw/write-for-transfer input)
        wrapper (some #(when (and (= 0x8002 (:tag %)) (some (comp #{arrow-id} :id) (:children %))) %)
                      (source/objects tree))
        moved (filter companion? (:children wrapper))]
    (is (some? legacy))
    (is (= [(:id legacy)] (mapv :id moved) (mapv :id (filter companion? (source/objects tree)))))
    (is (= (:properties legacy) (:properties (first moved))))
    (is (= 1 (count (filter chords/hidden? (:children wrapper)))))
    (is (nil? (:xml-index (first moved))))
    (is (= [arrow-id] (native-reactions/native-ids
                        (first (filter #(= (:id step) (:id %)) (native-steps tree))) :arrows)))
    (doseq [reopened [(chemdraw/read tree)
                      (chemdraw/read (cdx/read (chemdraw/write-binary input)))
                      (cdxml/read (cdxml/write-for-transfer input))]]
      (is (= (:schemes input) (:schemes reopened)))
      (is (= (set (keys (:objects input))) (set (keys (:objects reopened)))))
      (is (= (get-in input [:objects arrow-id :arc]) (get-in reopened [:objects arrow-id :arc])))
      (is (empty? (:groups reopened))))))

(defn native-ink [path]
  (sort (filter #(or (str/starts-with? % "<path") (str/starts-with? % "<text"))
                (str/split-lines (fs/readFileSync path "utf8")))))

(deftest chemdraw-keeps-participants-across-curved-reaction-steps
  (async done
    (let [root "test/fixtures/native/"
          forms (for [[fixture angle formats] [["curved-reaction-chord" 142.3 [:cdx :cdxml]]
                                            ["curved-reaction-chord-up" -142.3 [:cdx :cdxml]]
                                            ["curved-reaction-chord-edited" -180 [:cdxml]]]
                      format formats
                      :let [path (str root fixture "." (name format))
                            tree (when (= :cdx format) (cdx/read (fs/readFileSync path)))
                            document (if tree (chemdraw/read tree) (cdxml/read (fs/readFileSync path "utf8")))]]
                  [document angle (native-steps (or tree (get-in document [:cdx-source :tree])))])
          expected "c1ccccc1>>C1CCCCC1\nC1CCCCC1>>C1CCCC1"]
      (is (= (native-ink (str root "curved-reaction-condition.svg"))
             (native-ink (str root "curved-reaction-chord-up.svg"))))
      (-> (js/Promise.all
           (into-array
            (for [[document angle native] forms
                  :let [[a b :as steps] (reaction-smiles/steps document)
                        [arrow] (:arrows a)]]
              (do
                (is (= 2 (count steps) (count native)))
                (is (= [1 1] (mapv #(count (native-reactions/native-ids % :reactants)) native)))
                (is (= (:products a) (:reactants b)))
                (is (= 3 (count (:objects document))))
                (is (empty? (:groups document)))
                (is (= angle (get-in document [:objects arrow :arc :angle])))
                (is (= "Heat" (get-in document [:objects (get-in a [:below 0 :object]) :text])))
                (.then (reaction-smiles/write document) (fn [smiles] (is (= expected (str/trim smiles)))))))))
          (.catch (fn [error] (is false (str error))))
          (.finally done)))))

(deftest deleting-the-visible-curve-in-chemdraw-removes-just-its-step
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/native/curved-reaction-chord-deleted.cdxml" "utf8"))
        [step & others] (reaction-smiles/steps document)
        [arrow] (:arrows step)]
    (is (some? step))
    (is (empty? others))
    (is (= 17 (count (:bonds document))))
    (is (= [6 5] (mapv #(count (first (% step))) [:reactants :products])))
    (is (= :arrow (get-in document [:objects arrow :kind])))
    (is (nil? (get-in document [:objects arrow :arc])))
    (is (= #{"Heat"} (into #{} (keep :text) (vals (:objects document)))))
    (is (= 2 (count (:objects document))))
    (is (empty? (:groups document)))
    (is (not-any? chords/hidden? (source/objects (chemdraw/write-for-transfer document))))))

(deftest restore-a-curved-arrow-caption-after-native-page-translation
  (let [original (cdxml/read (fs/readFileSync "test/fixtures/transfer/curved-reaction-condition.cdxml" "utf8"))
        path "test/fixtures/native/curved-reaction-condition"
        native [(chemdraw/read (cdx/read (fs/readFileSync (str path ".cdx"))))
                (cdxml/read (fs/readFileSync (str path ".cdxml") "utf8"))]
        art (fn [document]
              (let [[step _] (reaction-smiles/steps document)
                    arrow (get-in document [:objects (first (:arrows step))])
                    caption (get-in document [:objects (get-in step [:below 0 :object])])]
                [arrow caption]))
        [expected-arrow expected-caption] (art original)]
    (is (= "Heat" (:text expected-caption)))
    (doseq [document native
            :let [[arrow caption] (art document)
                  shift (v/displacement (:from expected-arrow) (:from arrow))
                  relative-error #(v/distance (v/translate %1 shift) %2)]]
      (is (> (v/len shift) 100))
      (is (= 2 (count (reaction-smiles/steps document))))
      (is (= 17 (count (:bonds document))))
      (is (= "Heat" (:text caption)))
      (is (= (get-in expected-arrow [:arc :angle]) (get-in arrow [:arc :angle])))
      (is (< (relative-error (:to expected-arrow) (:to arrow)) 0.012))
      (is (< (relative-error (:pos expected-caption) (:pos caption)) 0.012))
      (is (every? #(< % 0.012)
                  (map relative-error (map (:arc expected-arrow) [:center :major :minor])
                                      (map (:arc arrow) [:center :major :minor]))))
      (is (some #(= :restored-reaction-conditions (:kind %)) (:warnings document))))))

(deftest restore-a-dropped-caption-when-the-saved-artwork-still-matches
  (let [tree (cdx/read (fs/readFileSync "test/fixtures/transfer/grown-intermediate-condition.cdx"))
        control (chemdraw/read (cdx/read (fs/readFileSync "test/fixtures/native/grown-intermediate-condition.cdx")))
        original (chemdraw/read tree)
        [first-step second-step] (native-steps tree)
        [caption] (native-reactions/native-ids first-step :above)
        [arrow] (native-reactions/native-ids first-step :arrows)
        above (native-reactions/role-tags :above)
        below (native-reactions/role-tags :below)
        change (fn change [object target edit]
                 (cond-> (update object :children #(mapv (fn [child] (change child target edit)) %))
                   (= target (:id object)) edit))
        missing (change tree (:id first-step) #(update % :properties dissoc above))
        repaired (chemdraw/read (cdx/read (cdx/write missing)))
        native-move (fn [target property point encode]
                      (chemdraw/read (change missing target #(assoc-in % [:properties property] (encode point)))))
        reassigned (chemdraw/read (change missing (:id second-step)
                                          #(assoc-in % [:properties below] (cdx/bytes caption 4))))
        xml (str/replace (cdxml/write original) (str "ReactionStepObjectsAboveArrow=\"" caption "\"") "")
        repaired-xml (cdxml/read xml)
        path "test/fixtures/native/grown-intermediate-tagged-native"
        native [(chemdraw/read (cdx/read (fs/readFileSync (str path ".cdx"))))
                (cdxml/read (fs/readFileSync (str path ".cdxml") "utf8"))]
        roles #(mapv (juxt :above :below) (reaction-smiles/steps %))
        first-role #(get-in (roles %) [0 0])
        restored #(->> (:warnings %) (filter (comp #{:restored-reaction-conditions} :kind)) first :items)]
    (is (= [{:object caption}] (first-role original)))
    (is (empty? (first-role control)))
    (is (= (roles original) (roles repaired) (roles repaired-xml)))
    (is (= #{[:objects caption]} (restored repaired) (restored repaired-xml)))
    (doseq [round-trip native]
      (is (empty? (native-reactions/native-ids (first (native-steps (get-in round-trip [:cdx-source :tree]))) :above)))
      (is (= (roles original) (roles round-trip)))
      (is (= #{[:objects caption]} (restored round-trip))))
    (is (= [caption] (native-reactions/native-ids (first (native-steps (chemdraw/write repaired))) :above)))
    (is (empty? (first-role (native-move caption 0x200 [126 60] cdx/point))))
    (is (empty? (first-role (native-move arrow 0x208 [111 100] chemdraw/point3))))
    (is (empty? (first-role reassigned)))
    (is (= [{:object caption}] (get-in (roles reassigned) [1 1])))))

(deftest restore-shared-caption-links-after-a-native-resave
  (let [authored (cdxml/read (fs/readFileSync "test/fixtures/transfer/shared-route-condition.cdxml" "utf8"))
        tree (cdx/read (fs/readFileSync "test/fixtures/native/shared-route-condition.cdx"))
        native (chemdraw/read tree)
        raw (native-steps tree)
        shared "Hydrogen atmosphere"
        caption (some (fn [[id object]] (when (= shared (:text object)) id)) (:objects native))
        roles (fn [document]
                (mapv (fn [step]
                        (mapv (fn [role]
                                (mapv #(get-in document [:objects (:object %) :text]) (step role)))
                              m/reaction-condition-roles))
                      (reaction-smiles/steps document)))
        edit (fn edit [object id change]
               (if (= id (:id object))
                 (change object)
                 (update object :children #(mapv (fn [child] (edit child id change)) %))))
        add-link (fn [role]
                   (chemdraw/read (edit tree (:id (first raw))
                                        #(update-in % [:properties (native-reactions/role-tags role)]
                                                    (fn [entries] (into (vec entries) (cdx/bytes caption 4)))))))
        moved (chemdraw/read (edit tree caption
                                  #(assoc-in % [:properties 0x200]
                                             (cdx/point (v/translate (get-in native [:objects caption :pos]) [5 0])))))
        reassigned (add-link :below)
        expected [[[shared] []] [["Workup" shared] []]]]
    (is (= [0 1] (sort (map #(count (native-reactions/native-ids % :above)) raw))))
    (is (= 17 (count (:bonds native)) (count (:bonds authored))))
    (is (= expected (roles authored) (roles native) (roles (add-link :above))))
    (is (= #{[:objects caption]}
           (some #(when (= :restored-reaction-conditions (:kind %)) (:items %)) (:warnings native))))
    (is (= [[[] []] [["Workup"] []]] (roles moved)))
    (is (not-any? #{shared} (mapcat first (roles reassigned))))
    (is (= [shared] (into [] (mapcat second) (roles reassigned))))))

(deftest native-caption-inference-respects-an-unchanged-standalone-note
  (let [drawing (assoc m/blank
                       :nodes {1 {:pos [20 60] :elem :O} 2 {:pos [130 60] :elem :N}}
                       :objects {3 {:kind :arrow :from [40 60] :to [110 60]}
                                 4 {:kind :text :pos [70 21] :text "Notebook"}})
        [document] (reactions/save-scheme drawing nil [{:reactants [[1]] :products [[2]] :arrows [3]}])
        tree (chemdraw/write document)
        [step] (native-steps tree)
        change (fn change [object target edit]
                 (cond-> (update object :children #(mapv (fn [child] (change child target edit)) %))
                   (= target (:id object)) edit))
        wrongly-linked (change tree (:id step) #(assoc-in % [:properties (native-reactions/role-tags :above)] (cdx/bytes 4 4)))
        read #(chemdraw/read (cdx/read (cdx/write %)))
        repaired (read wrongly-linked)
        moved-note (change wrongly-linked 4 #(assoc-in % [:properties 0x200] (cdx/point [70 45])))
        moved-arrow (change wrongly-linked 3 #(assoc-in % [:properties 0x207] (chemdraw/point3 [110 65])))
        rewritten-note (->> (chemdraw/write (assoc-in document [:objects 4 :text] "Reagent"))
                            source/objects (some #(when (= 4 (:id %)) (get-in % [:properties 0x700]))))
        edited-note (change wrongly-linked 4 #(assoc-in % [:properties 0x700] rewritten-note))
        translated (-> wrongly-linked
                       (change 4 #(assoc-in % [:properties 0x200] (cdx/point [150 111])))
                       (change 3 #(update % :properties merge
                                          {0x208 (chemdraw/point3 [120 150]) 0x207 (chemdraw/point3 [190 150])})))
        unmarked (change wrongly-linked 4 #(assoc % :children []))
        strip-tags (fn strip-tags [object]
                     (update object :children #(into [] (comp (remove (fn [child] (= 0x8011 (:tag child))))
                                                             (map strip-tags)) %)))
        imported (read (strip-tags wrongly-linked))
        detached (m/map-scheme-steps imported #(assoc % :above []))
        reinferred (change (chemdraw/write detached) (:id step)
                           #(assoc-in % [:properties (native-reactions/role-tags :above)] (cdx/bytes 4 4)))
        above #(-> % reaction-smiles/steps first :above)]
    (is (empty? (above repaired)))
    (is (= "Notebook" (get-in repaired [:objects 4 :text])))
    (is (= #{[:objects 4]} (some #(when (= :restored-free-captions (:kind %)) (:items %)) (:warnings repaired))))
    (is (empty? (native-reactions/native-ids (first (native-steps (chemdraw/write repaired))) :above)))
    (is (empty? (above (cdxml/read (cdxml/write repaired)))))
    (is (empty? (above (read translated))))
    (is (= [{:object 4}] (above imported)))
    (is (empty? (above (read reinferred))))
    (doseq [edited [moved-note moved-arrow edited-note unmarked]]
      (is (= [{:object 4}] (above (read edited)))))))

(deftest unlinked-reaction-step-retains-artwork-and-other-maps
  (let [document (assoc m/blank :nodes {1 {:pos [18 70]} 2 {:pos [118 70]} 3 {:pos [215 70]}}
                        :objects {4 {:kind :arrow :from [28 70] :to [108 70]}
                                  5 {:kind :arrow :from [128 70] :to [205 70]}
                                  6 {:kind :text :pos [160 54] :text "Heat"}})
        [linked scheme] (reactions/save-scheme document nil
                          [{:reactants [[1]] :products [[2]] :arrows [4] :atom-map [[1 2]] :manual-map [[1 2]]}
                           {:reactants [[2]] :products [[3]] :arrows [5] :above [{:object 6}] :atom-map [[2 3]]}])
        [first-step second-step] (get-in linked [:schemes scheme])
        unlinked (reactions/unlink-step linked 5)
        [restored] (reactions/save-scheme unlinked scheme [first-step second-step])
        reopened (cdxml/read (cdxml/write unlinked))]
    (is (= (:nodes linked) (:nodes unlinked)))
    (is (= (:objects linked) (update-in (:objects unlinked) [5] dissoc :free-reaction-arrow?)))
    (is (= [first-step] (get-in unlinked [:schemes scheme])))
    (is (= [first-step] (reaction-smiles/steps reopened)))
    (is (get-in reopened [:objects 5 :free-reaction-arrow?]))
    (is (nil? (reactions/unlink-step unlinked 5)))
    (is (= linked restored))
    (is (nil? (reactions/unlink-step (assoc-in linked [:schemes scheme 1 :arrows] [4 5]) 4)))))

(deftest removing-a-connecting-step-only-splits-a-previously-connected-scheme
  (let [document (assoc m/blank
                        :nodes (into {} (map (fn [id] [id {:pos [(* 36 id) 30]}])) (range 1 9))
                        :objects (assoc (into {} (map (fn [id] [id {:kind :arrow :from [30 30] :to [60 30]}]))
                                              (range 11 17))
                                        19 {:kind :text :pos [80 12] :text "Heat"}))
        first-step {:arrows [11] :reactants [[1]] :products [[2 3]]
                    :above [{:object 19}] :atom-map [[1 2]] :manual-map [[1 2]]}
        connector {:arrows [12] :reactants [[3 2]] :products [[4]]}
        last-step {:arrows [13] :reactants [[4]] :products [[5]] :above [{:object 19}]}
        [connected id] (reactions/save-scheme document nil [first-step connector last-step])
        [left _ right :as steps] (get-in connected [:schemes id])
        unlinked (reactions/unlink-step connected 12)
        deleted (m/delete-selection connected #{[:objects 12]})
        [alternate] (reactions/save-scheme connected id
                      (into steps [{:arrows [14] :reactants [[2 3]] :products [[6]]}
                                   {:arrows [15] :reactants [[6]] :products [[4]]}]))
        [disjoint] (reactions/save-scheme connected id
                     (conj steps {:arrows [16] :reactants [[7]] :products [[8]]}))]
    (doseq [result [unlinked deleted]]
      (is (= [[left] [right]] (mapv val (sort-by key (:schemes result)))))
      (is (= [left] (get-in result [:schemes id])))
      (is (= (:nodes document) (:nodes result))))
    (is (get-in unlinked [:objects 12 :free-reaction-arrow?]))
    (is (not (get-in deleted [:objects 12])))
    (is (= [[11] [13] [14] [15]]
           (mapv :arrows (get-in (reactions/unlink-step alternate 12) [:schemes id]))))
    (is (= [[11] [13] [16]]
           (mapv :arrows (get-in (reactions/unlink-step disjoint 12) [:schemes id]))))
    (let [changed (assoc-in connected [:schemes id 1 :products] [[6]])]
      (is (= changed (m/split-disconnected-schemes changed connected))))))

(deftest authored-free-arrows-survive-native-reaction-inference
  (let [document (assoc m/blank :nodes {1 {:elem :N :pos [50 70]} 2 {:elem :O :pos [150 70]}}
                        :objects {4 {:kind :arrow :from [67 70] :to [133 70]}
                                  5 {:kind :arrow :from [67 92] :to [133 92] :arrow-type :equilibrium}})
        [linked] (reactions/save-scheme document nil [{:reactants [[1]] :products [[2]] :arrows [4]}])
        with-inference (fn with-inference [{:keys [tag children] :as item}]
                         (cond
                           (= tag 0x800d)
                           (update item :children conj (-> (first children)
                                                          (assoc :id 1000)
                                                          (assoc-in [:properties 0xc04] (cdx/bytes 5 4))))
                           (seq children) (assoc item :children (mapv with-inference children))
                           :else item))]
    (doseq [tree [(cdx/read (chemdraw/write-binary linked))
                  (get-in (cdxml/read (cdxml/write-for-transfer linked)) [:cdx-source :tree])]]
      (let [reopened (chemdraw/read (with-inference tree))]
        (is (= [[4]] (mapv :arrows (reaction-smiles/steps reopened))))
        (is (= [67 92] (get-in reopened [:objects 5 :from])))
        (is (= [133 92] (get-in reopened [:objects 5 :to])))
        (is (= #{[:objects 5]}
               (some #(when (= :restored-free-reaction-arrows (:kind %)) (:items %)) (:warnings reopened))))
        (is (nil? (get-in reopened [:objects 4 :free-reaction-arrow?])))
        (is (get-in reopened [:objects 5 :free-reaction-arrow?]))))))

(deftest restore-a-saved-unlink-without-suppressing-a-native-edit
  (let [tree (cdx/read (fs/readFileSync "test/fixtures/native/unlinked-reaction-step-resaved.cdx"))
        document (chemdraw/read tree)
        [[id {:keys [to cdx-path]}]] (filter (comp :free-reaction-arrow? val) (:objects document))
        [current] (reaction-smiles/steps document)
        projection (:objects (native-reactions/project tree document))
        added (some #(when (some #{id} (map projection (native-reactions/native-ids % :arrows))) %)
                    (native-steps tree))
        moved (assoc-in tree (conj cdx-path :properties 0x207) (chemdraw/point3 (v/translate to [2 0])))
        apply-map (fn apply-map [object]
                    (cond-> (update object :children #(mapv apply-map %))
                      (= (:id added) (:id object))
                      (assoc-in [:properties (native-reactions/role-tags :atom-map)]
                                (into (cdx/bytes (ffirst (:products current)) 4)
                                      (cdx/bytes (last (sort (keys (:nodes document)))) 4)))))]
    (is added)
    (is (= 2 (count (native-steps tree))))
    (is (= 1 (count (native-steps (chemdraw/write document)))))
    (is (nil? (reactions/linked-step document id)))
    (doseq [edited [moved (apply-map tree)]]
      (let [reopened (chemdraw/read edited)]
        (is (reactions/linked-step reopened id))
        (is (nil? (get-in reopened [:objects id :free-reaction-arrow?])))))))

(deftest linked-reaction-round-trips-and-follows-the-artwork
  (async done
    (-> (fixtures/load-document (first (filter #(= "linked-reaction-scheme" (:id %)) (fixtures/cases))))
        (.then (fn [document]
                 (let [[_ [first-step second-step]] (first (:schemes document))
                       tree (chemdraw/write document)
                       xml (cdxml/read (cdxml/write document))
                       binary (chemdraw/read (cdx/read (cdx/write tree)))
                       copied (first (m/append-document xml xml [360 0]))
                       part (m/selected-document xml (edit/step-items first-step))
                       relinked (editor/link-reaction (assoc (editor/create (dissoc document :schemes)) :selection (edit/step-items first-step)))
                       added (editor/commit relinked (m/sprout (editor/document relinked) (ffirst (:reactants first-step))))
                       without-condition (m/delete-selection xml #{[:objects (get-in first-step [:above 0 :object])]})
                       without-arrow (m/delete-selection xml #{[:objects (first (:arrows first-step))]})
                       references (set (mapcat source/references (native-steps tree)))]
                   (is (= (:products first-step) (:reactants second-step)))
                   (is (= "Oxidation" (get-in xml [:objects (get-in first-step [:above 0 :object]) :text])))
                   (is (every? (set (map :id (source/objects tree))) references))
                   (is (= (:schemes document) (:schemes xml) (:schemes binary) (:schemes (svg/read (svg/write document)))))
                   (is (= [1] (mapv count (vals (:schemes (cdxml/read (cdxml/write part)))))))
                   (is (= 4 (count (native-steps (chemdraw/write copied)))))
                   (is (= 1 (count (:schemes (editor/document relinked)))))
                   (is (empty? (:schemes (editor/document (editor/undo relinked)))))
                   (is (= 4 (count (get-in (first (vals (:schemes (editor/document added)))) [0 :reactants 0]))))
                   (is (= 2 (count (native-steps (chemdraw/write without-condition)))))
                   (is (= 1 (count (native-steps (chemdraw/write without-arrow))))))
                 (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest box-assignment-keeps-grouped-reagents-together
  (let [document (-> m/blank
                     (assoc :nodes {1 {:pos [10 60]} 2 {:pos [120 60]}
                                    3 {:pos [30 25] :elem :Na} 4 {:pos [60 25] :elem :Cl}
                                    5 {:pos [80 25]} 6 {:pos [95 25]}}
                            :objects {10 {:kind :arrow :from [25 60] :to [100 60]}
                                      11 {:kind :text :pos [20 25] :text "Heat"}}
                            :schemes {20 [{:id 21 :arrows [10] :reactants [[1]] :products [[2]]
                                           :above [{:object 11}] :below [{:atoms [3 4]}]}]})
                     (m/connect 5 6))
        draft (edit/choose-role (edit/start document #{[:objects 10]}) :above)
        partial #{[:objects 10] [:objects 11] [:nodes 3] [:nodes 5]}
        complete (conj partial [:nodes 4] [:nodes 6])
        picks (edit/enclosed-role-picks draft complete)
        assigned (edit/current-step (reduce edit/pick draft picks))]
    (is (empty? (edit/enclosed-role-picks draft partial)))
    (is (= [[:nodes 3] [:nodes 5]] picks))
    (is (= [{:object 11} {:atoms [3 4]} {:atoms [5 6]}] (:above assigned)))
    (is (empty? (:below assigned)))))

(deftest manual-scheme-roles-and-atom-maps-are-one-edit
  (let [document (assoc m/blank
                        :nodes {1 {:pos [10 40]} 2 {:pos [100 40]} 3 {:pos [200 40]} 4 {:pos [172 20] :elem :O}}
                        :objects {5 {:kind :arrow :from [35 40] :to [75 40]}
                                  6 {:kind :arrow :from [126 40] :to [166 40]}
                                  7 {:kind :text :pos [50 28] :text "Heat"}
                                  8 (m/plus-mark m/blank [185 40])})
        role (fn [state role] (update state :reaction-edit edit/choose-role role))
        pick (fn [state point]
               (let [pressed (editor/pointer-down state point {})]
                 (if (:gesture pressed) (editor/pointer-up pressed point {}) pressed)))
        select-arrow (assoc (editor/create document) :selection #{[:objects 5]})
        initial (editor/begin-reaction select-arrow)
        invalid (editor/finish-reaction initial true)
        first-step (-> initial (pick [10 40]) (role :products) (pick [100 40])
                       (role :above) (pick [55 26]) (role :atom-map) (pick [10 40]) (pick [100 40]))
        second-step (-> first-step (role :new-step) (pick [146 40]) (pick [100 40])
                        (role :products) (pick [200 40]) (pick [172 20])
                        (role :pluses) (pick [185 40]) (role :atom-map) (pick [100 40]))
        rejected (pick second-step [172 20])
        mapped (pick rejected [200 40])
        removed-pair (-> mapped (pick [100 40]) (pick [200 40]))
        saved (editor/finish-reaction mapped true)
        changed (editor/document saved)
        [first second] (first (vals (:schemes changed)))]
    (is (= "Step 1 · Choose a reactant or product" (get-in invalid [:reaction-edit :error])))
    (is (empty? (get-in mapped [:history :past])))
    (is (= document (editor/document mapped) (editor/document (editor/finish-reaction mapped false))))
    (is (= (:selection select-arrow) (:selection (editor/finish-reaction mapped false))))
    (is (= "Map atoms of the same element" (get-in rejected [:reaction-edit :error])))
    (is (= [] (reactions/mapped-pairs (edit/current-step (:reaction-edit removed-pair)))))
    (is (= [[2]] (:products first) (:reactants second)))
    (is (= [{:object 7}] (:above first)))
    (is (= [8] (:pluses second)))
    (is (= [[2 3]] (:atom-map second) (:manual-map second)))
    (is (= 1 (count (get-in saved [:history :past]))))
    (is (= document (editor/document (editor/undo saved))))
    (is (= changed (editor/document (editor/redo (editor/undo saved)))))
    (is (= (:schemes changed) (:schemes (cdxml/read (cdxml/write changed)))))))

(deftest scheme-participant-edits-reconcile-only-their-own-separators
  (let [nodes (into {} (map-indexed (fn [i x] [(inc i) {:pos [x 60] :elem :N}])) [20 70 120 250 300 470])
        signs (into {} (map (fn [[id x]] [id {:kind :plus :pos [x 60]}])) [[21 45] [22 95] [23 275] [24 530]])
        steps (mapv reactions/normalize-step
                    [{:id 31 :arrows [10] :reactants [[1] [2] [3]] :products [[4] [5]]
                      :pluses [23 21 24 22] :atom-map [[1 4] [2 5]] :manual-map [[1 4] [2 5]]}
                     {:id 32 :arrows [11] :reactants [[4] [5]] :products [[6]] :pluses [23]}])
        document (assoc m/blank :nodes nodes :schemes {30 steps}
                        :objects (assoc signs 10 {:kind :arrow :from [160 60] :to [210 60]}
                                              11 {:kind :arrow :from [343 60] :to [410 60]}))
        draft (edit/start document #{[:objects 10]})
        pick-middle #(edit/pick % [:nodes 2])
        removed (pick-middle draft)
        moved (-> draft (edit/choose-role :products) pick-middle)
        retain-manual (-> removed (edit/choose-role :pluses) (edit/pick [:objects 23])
                          (edit/choose-role :reactants) pick-middle)
        reversed (-> removed edit/reverse-route (edit/choose-role :products) pick-middle)
        saved (reactions/apply-draft document 30 (:steps removed))
        [first-step second-step] (get-in saved [:schemes 30])]
    (is (= [23 24] (:pluses (edit/current-step removed)) (:pluses (edit/current-step moved)) (:pluses first-step)))
    (is (= [[1 4]] (:atom-map first-step) (:manual-map first-step)))
    (is (= [23 21 24 22] (:pluses (edit/current-step (pick-middle removed)))
           (:pluses (edit/current-step reversed))))
    (is (= [21 24 22] (:pluses (edit/current-step retain-manual))))
    (is (= (second steps) second-step))
    (is (empty? (meta first-step)))
    (is (= (:objects document) (:objects saved)))))

(deftest a-map-preview-exposes-exactly-the-pairs-it-will-replace
  (let [document (assoc m/blank :nodes {1 {:elem :C} 2 {:elem :C} 3 {:elem :C} 4 {:elem :C} 5 {:elem :N}})
        step (reactions/normalize-step {:reactants [[1 2]] :products [[3 4 5]]
                                        :atom-map [[1 3] [2 4]] :manual-map [[1 3]] :auto-map [[2 4]]})
        draft {:base document :steps [step] :active 0 :role :atom-map}
        replacement (edit/preview-map draft 4 1)
        blocked (edit/preview-map draft 1 5)
        revised (edit/current-step (edit/apply-map draft replacement))]
    (is (= {:action :replace :pair [1 4] :replaced [[1 3] [2 4]]} replacement))
    (is (= replacement (edit/preview-map draft 1 4)))
    (is (= :blocked (:action blocked)))
    (is (= step (edit/current-step (edit/apply-map draft blocked))))
    (is (= [[1 4]] (:atom-map revised) (:manual-map revised)))
    (is (empty? (:auto-map revised)))
    (is (= {:action :remove :pair [1 3] :replaced [[1 3]]} (edit/preview-map draft 3 1)))))

(deftest removing-an-imported-pair-preserves-other-pairs-with-the-same-atom
  (let [step {:reactants [[1]] :products [[2] [3]] :arrows [4]
              :atom-map [[1 2] [1 3]] :manual-map [[1 2]] :auto-map [[1 2] [1 3]]}
        document (assoc m/blank :nodes {1 {:pos [20 60] :elem :O}
                                       2 {:pos [100 60] :elem :N}
                                       3 {:pos [150 60] :elem :O}}
                        :objects {4 {:kind :arrow :from [40 60] :to [80 60]}})
        draft {:base document :steps [step] :active 0 :role :atom-map}
        removed (-> draft (edit/pick [:nodes 2]) (edit/pick [:nodes 1]))
        expected (assoc step :atom-map [[1 3]] :manual-map [] :auto-map [[1 3]])]
    (is (= expected (edit/current-step removed)))
    (is (= removed (edit/remove-map draft [1 2])))
    (is (= expected (reactions/manual-pair step [1 2])))
    (is (= removed (edit/remove-map removed [1 2])))
    (let [rejected (-> removed (edit/pick [:nodes 2]) (edit/pick [:nodes 1]))]
      (is (= "Map atoms of the same element" (:error rejected)))
      (is (= expected (edit/current-step rejected))))))

(deftest atom-edits-remove-only-newly-incompatible-map-pairs
  (let [pairs [[1 11] [2 12] [3 13] [4 14] [5 15] [6 16]]
        step {:id 31 :arrows [20] :reactants (mapv (comp vector first) pairs)
              :products (mapv (comp vector second) pairs)
              :atom-map pairs :manual-map [[1 11] [2 12]] :auto-map [[2 12] [3 13] [6 16]]}
        document (assoc m/blank
                        :nodes (into {}
                                     (map (fn [[id element]] [id {:pos [(* 18 id) 0] :elem element}]))
                                     [[1 :O] [2 :C] [3 :C] [4 :N] [5 :Br] [6 :C]
                                      [11 :O] [12 :C] [13 :C] [14 :F] [15 :Br] [16 :C]])
                        :objects {20 {:kind :arrow :from [126 0] :to [180 0]}}
                        :schemes {30 [step]})
        edited (-> document (assoc-in [:nodes 11 :elem] :N)
                   (assoc-in [:nodes 12 :isotope] 13)
                   (assoc-in [:nodes 13 :isotope] 13)
                   (assoc-in [:nodes 15 :elem] :Cl)
                   (assoc-in [:nodes 6 :elem] :S)
                   (assoc-in [:nodes 16 :elem] :S))
        updated (reactions/retain-compatible-atom-maps edited document)]
    (is (= (assoc step :atom-map [[2 12] [4 14] [6 16]] :manual-map [[2 12]] :auto-map [[6 16]])
           (get-in updated [:schemes 30 0])))
    (is (= (:nodes edited) (:nodes updated)))))

(deftest native-steps-can-be-combined-and-reordered-with-their-own-properties
  (let [xml (str "<CDXML><page id='120'>"
                 "<fragment id='11'><n id='1' p='45 60'/></fragment>"
                 "<fragment id='12'><n id='2' p='145 60'/></fragment>"
                 "<fragment id='13'><n id='3' p='245 60'/></fragment>"
                 "<arrow id='14' Tail3D='75 60 0' Head3D='115 60 0'/>"
                 "<arrow id='15' Tail3D='175 60 0' Head3D='215 60 0'/>"
                 "<graphic id='16' GraphicType='Symbol' SymbolType='Plus' BoundingBox='164 56 172 64'/>"
                 "<scheme id='30'><step id='31' ReactionStepReactants='11' ReactionStepProducts='12' ReactionStepArrows='14'/></scheme>"
                 "<scheme id='40'><step id='41' ReactionStepReactants='12' ReactionStepProducts='13' ReactionStepArrows='15'"
                 " ReactionStepPlusses='16' ReactionStepAtomMap='2 3' ReactionStepAtomMapAuto='2 3' extra='source detail'/></scheme>"
                 "</page></CDXML>")
        document (cdxml/read xml)
        state (-> (editor/create document) (assoc :selection #{[:objects 14]}) editor/begin-reaction)
        joined (-> state
                   (update :reaction-edit edit/choose-role :new-step)
                   (editor/pointer-down [195 60] {})
                   (editor/finish-reaction true)
                   editor/document)
        xml-joined (cdxml/read (cdxml/write joined))
        adopted (-> (editor/create xml-joined) (assoc :selection #{[:objects 15]}) editor/begin-reaction
                    (update :reaction-edit edit/move-step -1)
                    (editor/finish-reaction true) editor/document)
        rendered (cdxml/write adopted)
        native (chemdraw/read (cdx/read (cdx/write (chemdraw/write adopted))))
        restored (cdxml/read rendered)
        scheme (get-in adopted [:schemes 30])]
    (is (= xml (cdxml/write document)))
    (is (= {:kind :plus :pos [168 60] :span [8 8]}
           (select-keys (get-in document [:objects 16]) [:kind :pos :span])))
    (is (= [31 41] (mapv :id (get-in joined [:schemes 30]))))
    (is (= [30] (vec (keys (:schemes joined)))))
    (is (= [41 31] (mapv :id scheme)))
    (is (= [[2 3]] (:auto-map (first scheme))))
    (is (= [16] (:pluses (first scheme))))
    (is (= (:schemes adopted) (:schemes restored) (:schemes native) (:schemes (svg/read (svg/write adopted)))))
    (is (.includes rendered "extra=\"source detail\""))
    (let [part (m/selected-document restored (edit/step-items (first scheme)))
          copied (cdxml/read (cdxml/write (first (m/append-document m/blank part [30 10]))))]
      (is (= 1 (count (:schemes copied))))
      (is (= [[198 70]] (mapv :pos (filter #(= :plus (:kind %)) (vals (:objects copied)))))))))

(deftest ungrouping-a-native-participant-reassigns-the-native-reference
  (let [doc (cdxml/read (str "<CDXML><page id='30'><group id='10'><fragment id='11'>"
                             "<n id='1' p='45 65'/></fragment><t id='15' p='45 80'><s>Start</s></t></group>"
                             "<fragment id='12'><n id='2' p='145 65' Element='8'/></fragment>"
                             "<arrow id='13' Head3D='115 65 0' Tail3D='75 65 0'/>"
                             "<scheme id='20'><step id='21' ReactionStepReactants='10' ReactionStepProducts='12' ReactionStepArrows='13'/>"
                             "</scheme></page></CDXML>"))
        [ungrouped] (m/ungroup-items doc #{[:groups 10]})
        tree (chemdraw/write ungrouped)
        result (cdxml/read (cdxml/write ungrouped))]
    (is (= (:schemes doc) (:schemes result)))
    (is (empty? (:groups result)))
    (is (= [11 12 13] (vec (sort (source/references (first (native-steps tree)))))))))

(deftest drag-caption-to-an-unassigned-shaft-requires-a-clear-aim
  (let [document (assoc m/blank :objects
                  {1 {:kind :arrow :from [80 100] :to [140 100]}
                   2 {:kind :arrow :from [80 112] :to [140 112]}
                   3 {:kind :text :pos [25 25] :text "Heat"}
                   4 {:kind :text :pos [35 25] :text "−" :overall-charge? true}})
        drag (geometry/condition-drag document {:object 3})
        drop-at (fn [aim centre]
                  (geometry/condition-drop document drag (v/displacement (:center drag) centre) aim 4))
        {:keys [arrow role document] :as dropped} (drop-at [110 94] [110 94])
        moved (geometry/move-condition document {:object 3} 2 :below)]
    (is (some? dropped))
    (is (= [1 :above] [arrow role]))
    (is (nil? (drop-at [110 106] [110 106])))
    (is (nil? (drop-at [110 128] [110 94])))
    (is (nil? (geometry/condition-drag document {:object 4})))
    (is (true? (get-in moved [:objects 1 :free-reaction-arrow?])))
    (is (= [2] (:arrows (first (reaction-smiles/steps moved)))))
    (is (= [{:object 3}] (:below (first (reaction-smiles/steps moved)))))))

(deftest separate-a-caption-only-step-merged-into-a-parallel-reaction
  (let [annotation (reactions/normalize-step {:id 7 :arrows [3] :below [{:object 5}]})
        reaction (reactions/normalize-step {:id 9 :arrows [4] :reactants [[1]] :products [[2]]})
        document (assoc m/blank :nodes {1 {:pos [12 20] :elem :O} 2 {:pos [95 20] :elem :N}}
                         :objects {3 {:kind :arrow :from [32 20] :to [72 20]}
                                   4 {:kind :arrow :from [33 24] :to [73 24]}
                                   5 {:kind :text :pos [49 39] :text "Heat"}}
                         :schemes {6 [annotation] 8 [reaction]})
        marks (map (fn [[id tag]] [id (route-witness/decode (subs tag (count route-witness/tag-prefix)))])
                   (route-witness/tags document))
        merged (assoc reaction :arrows [3] :below (:below annotation))
        reopen (fn [step] (route-witness/restore document {6 [step]} marks (delay #{}) []))
        result (:schemes (reopen merged))
        roles #(set (map (fn [step] (dissoc step :id)) (mapcat val %)))]
    (is (= (roles (:schemes document)) (roles result)))
    (is (= (roles (:schemes document)) (roles (:schemes (reopen (assoc merged :below []))))))
    (is (= (roles (:schemes document)) (roles (:schemes (reopen (assoc merged :arrows [4]))))))
    (is (nil? (reopen (assoc merged :above (:below annotation) :below []))))
    (is (nil? (reopen (assoc merged :products []))))))

(deftest a-native-save-keeps-the-authored-open-end-of-a-following-arrow
  (let [step (reactions/normalize-step {:id 7 :arrows [5] :reactants [[1]]})
        document (assoc m/blank :nodes {1 {:elem :O :pos [10 60]} 2 {:elem :N :pos [165 60]}
                                         3 {:elem :O :pos [180 -90]} 4 {:elem :F :pos [280 60]}}
                        :objects {5 {:kind :arrow :from [32 60] :to [110 60]}}
                        :schemes {6 [step]})
        marks (map (fn [[id tag]] [id (route-witness/decode (subs tag (count route-witness/tag-prefix)))])
                   (route-witness/tags document))
        reopen (fn [native following]
                 (or (:schemes (route-witness/restore document {6 [native]} marks (delay #{}) [] following))
                     {6 [native]}))
        native #(assoc step :products [[%]])
        mapped (assoc (native 3) :atom-map [[1 3]] :manual-map [[1 3]])]
    (is (= {6 [step]} (reopen (native 3) #{5})))
    (is (= {6 [(native 2)]} (reopen (native 2) #{5})))
    (is (= {6 [(native 4)]} (reopen (native 4) #{5})))
    (is (= {6 [mapped]} (reopen mapped #{5})))
    (is (= {6 [(native 3)]} (reopen (native 3) #{})))))

(deftest explicit-detachment-recovers-only-the-unchanged-molecule
  (let [document (assoc m/blank :nodes {1 {:pos [10 60]} 2 {:pos [100 60]} 3 {:pos [170 60]}}
                        :objects {5 {:kind :arrow :from [32 60] :to [84 60]}})
        translation (fn [[x y]] [(+ x 13.25) (- y 9.53)])]
    (doseq [[role occupied] [[:reactants :products] [:products :reactants]]
            :let [detached {:role role :atoms [2]}
                  saved (reactions/normalize-step {:id 7 :arrows [5] occupied [[1]] :detached-participant detached})
                  authored (assoc document :schemes {6 [saved]})
                  native (dissoc saved :detached-participant)
                  inferred (assoc native role [[2]])
                  marks (map (fn [[owner tag]] [owner (route-witness/decode (subs tag (count route-witness/tag-prefix)))])
                             (route-witness/tags authored))
                  reopen (fn [candidate step]
                           (or (get-in (route-witness/restore candidate {6 [step]} marks (delay #{}) []) [:schemes 6 0])
                               step))
                  mapped (assoc inferred :manual-map [(if (= role :reactants) [2 1] [1 2])])
                  move-atom #(update-in authored [:nodes % :pos] translation)
                  move-tip #(update-in authored [:objects 5 %] translation)
                  read-binary #(-> % chemdraw/write-binary cdx/read chemdraw/read)]]
      (is (= saved (reopen authored native)))
      (is (= saved (reopen authored inferred)))
      (is (= saved (reopen (m/transform-selection authored #{} translation) inferred)))
      (is (= inferred (reopen (move-atom 2) inferred)))
      (is (= inferred (reopen (move-tip :to) inferred)))
      (is (= mapped (reopen authored mapped)))
      (is (= (assoc native role [[3]]) (reopen authored (assoc native role [[3]]))))
      (is (= (assoc native role [[2] [3]]) (reopen authored (assoc native role [[2] [3]]))))
      (doseq [reopened [(read-binary authored) (cdxml/read (cdxml/write-for-transfer authored))
                        (svg/read (svg/write authored))]
              :let [step (first (mapcat val (:schemes reopened)))]]
        (is (= detached (:detached-participant step)))
        (is (empty? (step role))))
      (is (nil? (get-in (m/copy-document authored #{[:nodes 1] [:objects 5]})
                        [:schemes 6 0 :detached-participant])))
      (is (nil? (get-in (m/delete-selection authored #{[:nodes 2]}) [:schemes 6 0 :detached-participant])))
      (is (= (assoc detached :role occupied) (:detached-participant (reactions/reverse-step saved)))))))

(deftest native-resaves-recover-an-explicitly-detached-shared-product
  (let [base "test/fixtures/native/detached-shared-product-resaved."
        original (cdxml/read (fs/readFileSync "test/fixtures/transfer/detached-shared-product.cdxml" "utf8"))
        binary (cdx/read (fs/readFileSync (str base "cdx")))
        xml (fs/readFileSync (str base "cdxml") "utf8")
        steps #(first (vals (:schemes %)))
        positions #(sort (map :pos (vals (:nodes %))))
        ends (fn [document] (mapcat #(let [shaft (get-in document [:objects (first (:arrows %))])]
                                       [(:from shaft) (:to shaft)]) (steps document)))
        roles #(mapv (fn [step] (select-keys step [:reactants :products :detached-participant])) (steps %))]
    (is (some #(seq (get-in % [:properties 0xc02])) (take 1 (native-steps binary))))
    (is (= 2 (count (re-seq #"ReactionStepProducts=" xml))))
    (doseq [document [(chemdraw/read binary) (cdxml/read xml)]
            :let [[open downstream :as route] (steps document)
                  [condition] (:above open)]]
      (is (= 1 (count (:schemes document))))
      (is (= 2 (count route)))
      (is (= [17 17] [(count (:nodes document)) (count (:bonds document))]))
      (is (= (roles original) (roles document)))
      (is (= (:reactants downstream) [(get-in open [:detached-participant :atoms])]))
      (is (= "Heat" (get-in document [:objects (:object condition) :text])))
      (is (every? #(< % 0.006) (map v/distance (positions original) (positions document))))
      (is (every? #(< % 0.006) (map v/distance (ends original) (ends document))))
      (is (some #(= :restored-reaction-roles (:kind %)) (:warnings document))))))

(deftest restore-a-caption-only-step-after-chemdraw-drops-its-step-table
  (let [base "test/fixtures/native/arrow-first-condition."
        tree (cdx/read (js/Uint8Array. (fs/readFileSync (str base "cdx"))))]
    (is (empty? (native-steps tree)))
    (doseq [document [(chemdraw/read tree) (cdxml/read (fs/readFileSync (str base "cdxml") "utf8"))]]
      (let [[step :as steps] (vec (reaction-smiles/steps document))
            [arrow] (:arrows step)
            [{caption :object}] (:above step)
            selection #{[:objects arrow]}
            shrunk (arrange/scale document selection 0.4 nil)
            reversed (arrange/rotate document selection 180 nil)]
        (is (= 1 (count steps)))
        (is (empty? (reaction-smiles/chemical-steps document)))
        (is (= :arrow (get-in document [:objects arrow :kind])))
        (is (= "K2CO3" (get-in document [:objects caption :text])))
        (is (edit/linkable-arrow? document arrow))
        (is (< (last (drawing/bounds shrunk [] [caption]))
               (second (drawing/bounds shrunk [] [arrow]))))
        (is (= [{:object caption}] (:below (first (reaction-smiles/steps reversed)))))
        (is (= steps (reaction-smiles/steps (cdxml/read (cdxml/write document)))))
        (is (empty? (:schemes (m/delete-selection document #{[:objects caption]}))))))))

(deftest reference-schemes-are-editable-with-the-original-native-data-retained
  (when-let [filename (.-MOLSKETCH_REFERENCE_CDX js/process.env)]
    (let [tree (cdx/read (js/Uint8Array. (fs/readFileSync filename)))
          doc (chemdraw/read tree)
          translated (m/transform-selection doc #{} (fn [[x y]] [(+ x 12) (+ y 16)]))
          revised (chemdraw/write translated)
          [scheme steps] (apply max-key (comp count val) (:schemes doc))
          last-arrow (first (:arrows (peek steps)))
          reordered (-> (editor/create doc) (assoc :selection #{[:objects last-arrow]}) editor/begin-reaction
                        (update :reaction-edit edit/move-step -1) (editor/finish-reaction true) editor/document)
          reopened (cdxml/read (cdxml/write reordered))]
      (is (= [1 1 1 1 2 3] (sort (map count (vals (:schemes doc))))))
      (is (= tree (chemdraw/write doc)))
      (is (= (mapv :properties (sort-by :id (native-steps tree)))
             (mapv :properties (sort-by :id (native-steps revised)))))
      (is (= (:schemes doc) (:schemes (chemdraw/read revised))))
      (is (= (mapv :id [(first steps) (peek steps) (second steps)])
             (mapv :id (get-in reopened [:schemes scheme]))))
      (is (= (set steps) (set (get-in reopened [:schemes scheme]))))
      (is (= (dissoc (:schemes doc) scheme) (dissoc (:schemes reopened) scheme))))))
