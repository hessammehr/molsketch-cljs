(ns molsketch-cljs.agent-test
  (:require [cljs.test :refer-macros [deftest is async]]
            [clojure.string :as str]
            [molsketch-cljs.agent :as agent]
            [molsketch-cljs.agent-preview :as preview]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.construction :as construction]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.svg-artwork :as svg-artwork]
            [molsketch-cljs.templates :as templates]
            [molsketch-cljs.util :as v]
            [molsketch-cljs.model-test :refer [ethanol]]
            ["fs" :as fs]))

(defn plan [document selection commands]
  {:version 1 :base (agent/revision document selection) :commands commands})

(deftest inspection-reports-each-warning-message-once
  (let [drawing (cdxml/read (str "<CDXML><page id='1'><fragment id='2'>"
                                 "<n id='3' p='15 15' FixtureFlag='yes'/>"
                                 "<n id='4' p='29 15' FixtureFlag='yes'/>"
                                 "<b id='5' B='3' E='4'/></fragment></page></CDXML>"))
        warnings (:warnings drawing)
        reported (:warnings (agent/inspect drawing #{}))]
    (is (= [["FixtureFlag"] ["FixtureFlag"]] (mapv :attributes warnings)))
    (is (= [(-> warnings first :message)] reported))))

(deftest command-selections-invert-and-edit-only-matching-atoms-in-a-group
  (async done
    (let [molecule (m/all-items ethanol)
          document (-> ethanol
                       (assoc-in [:objects 6] {:kind :text :pos [0 22] :text "Control"})
                       (assoc :groups {7 (conj molecule [:objects 6])})
                       (assoc-in [:nodes 8] {:pos [72 0] :elem :O}))
          initial #{[:nodes 8]}
          commands [{:op "invert-selection"}
                    {:op "select-matching" :item ["nodes" 8] :scope "selection"}]
          execute #(agent/apply-plan document initial (plan document initial %))]
      (-> (execute commands)
          (.then (fn [result]
                   (is (= document (:document result)))
                   (is (= #{[:nodes 3]} (:selection result)))
                   (execute (conj commands {:op "set-atom-labels" :properties {:isotope 18}}))))
          (.then (fn [{:keys [document selection]}]
                   (is (= #{[:nodes 3]} selection))
                   (is (= {3 18} (into {} (keep (fn [[id node]] (when-let [mass (:isotope node)] [id mass]))) (:nodes document))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest commands-can-edit-one-nested-member-and-keep-the-selection-scope
  (let [caption (fn [text x] {:kind :text :text text :pos [x 20]})
        item [:objects 1]
        document (assoc m/blank
                        :objects {1 (caption "Target" 10) 2 (caption "Inner neighbour" 100)
                                  3 (caption "Outer neighbour" 200) 6 (caption "Delete" 300)
                                  7 (caption "Delete" 400) 8 (caption "Delete" 500)}
                        :groups {4 #{item [:objects 2]} 5 #{[:groups 4] [:objects 3]}
                                 9 #{[:objects 6] [:objects 7] [:objects 8]}})
        context {:document document :selection #{}}
        select {:op "select" :items [["objects" 1]]}
        picked (agent/execute context (assoc select :scope "member"))
        styled (agent/execute picked {:op "style" :properties {:color "#21773F"}})
        multi (update picked :selection into (get-in document [:groups 9]))
        removed (agent/execute multi {:op "delete" :items [["groups" 9]]})
        snapshot #(agent/inspect (:document %) (:selection %))]
    (is (= #{item [:objects 2] [:objects 3]} (:selection (agent/execute context select))))
    (is (= (:selection (editor/select-item (editor/create document) item)) (:selection picked) #{item}))
    (is (= item (:selected-member (snapshot picked)) (:selected-member (snapshot removed))))
    (is (= (assoc-in document [:objects 1 :style :color] "#21773F") (:document styled)))
    (is (= #{1 2 3} (set (keys (:objects (:document removed))))))
    (is (= #{item} (:selection removed)))
    (is (thrown-with-msg? js/Error #"Select one atom, bond or object"
                          (agent/execute context (assoc select :scope "member" :items [["groups" 4]]))))))

(deftest command-matches-edit-several-group-members
  (let [[document _] (m/group-items ethanol (m/all-items ethanol))
        matches (agent/execute {:document document :selection #{}}
                               {:op "select-matching" :item ["bonds" 4]})
        selection (:selection matches)
        snapshot (agent/inspect document selection)
        styled (:document (agent/execute matches {:op "style" :properties {:color "#21773F"}}))]
    (is (= [[:bonds 4] [:bonds 5]] (:selection snapshot) (:selected-members snapshot)))
    (is (not= (:revision snapshot) (agent/revision document (with-meta selection nil))))
    (is (= (:nodes document) (:nodes styled)))
    (is (every? #(= "#21773F" (get-in % [:style :color])) (vals (:bonds styled))))))

(deftest exact-artwork-size-preserves-a-grouped-reflected-frame
  (let [[artwork] (svg-artwork/from-source
                    "<svg xmlns='http://www.w3.org/2000/svg' width='20' height='10'><rect width='20' height='10'/></svg>")
        artwork (assoc artwork :center [120 100] :major [117 104] :minor [123 104])
        target [:objects 50]
        source (assoc-in ethanol target artwork)
        [source selection] (m/group-items source (m/all-items source))
        context {:document source :selection selection :ids {}}
        command {:op "resize-artwork" :id 50 :width 30 :height 20}
        result (agent/execute context command)
        expected (assoc-in source target (assoc artwork :major [111 112] :minor [126 108]))
        opened (editor/begin-artwork-size (assoc (editor/create source) :selection selection) target)
        draft (-> opened editor/toggle-artwork-proportions
                  (editor/preview-transform-edit :width "30")
                  (editor/preview-transform-edit :height "20"))
        committed (editor/dismiss-item-edit draft :transform-edit)]
    (is (= expected (:document result) (editor/document draft)))
    (is (= selection (:selection result)))
    (is (= result (agent/execute result command)))
    (is (= source (editor/document (editor/cancel draft))))
    (is (= expected (editor/document committed)))
    (is (= selection (:selection committed)))
    (is (empty? (get-in (editor/apply-transform-edit opened) [:history :past])))
    (is (thrown-with-msg? js/Error #"Artwork dimensions must be positive"
                          (agent/execute context (assoc command :width 0))))))

(deftest format-bonds-applies-each-choice-to-its-matching-strokes
  (let [nodes (into {} (for [id (range 1 17)] [id {:pos [(* 14 id) 0]}]))
        bonds (into {} (map-indexed
                         (fn [index properties]
                           (let [a (inc (* 2 index)) b (inc a)]
                             [(+ 21 index) (assoc properties :ends [a b] :nodes #{a b})]))
                         [{} {:display :wedge-end} {:display :hash} {:order 2 :display :solid :double-side -1}
                          {:order 2 :display :wavy} {:display :dash} {:order 1.5 :display :solid} {}]))
        document (assoc m/blank :nodes nodes :bonds bonds)
        selection #{[:nodes 1] [:nodes 2] [:bonds 22] [:bonds 23] [:bonds 24] [:bonds 25] [:bonds 26] [:bonds 27]}
        context {:document document :selection selection :ids {}}
        command {:op "format-bonds" :bold true :hollow-wedges true :double-side 0}
        result (agent/execute context command)
        after (get-in result [:document :bonds])]
    (is (= selection (:selection result)))
    (is (= nodes (get-in result [:document :nodes])))
    (is (= (-> bonds (assoc-in [21 :display] :bold) (assoc-in [22 :display] :hollow-end)
               (update 24 assoc :display :bold :double-side 0) (assoc-in [27 :display] :bold))
           after))
    (is (= result (agent/execute result command)))
    (let [reversed (get-in (agent/execute result (assoc command :bold false :hollow-wedges false :double-side nil))
                           [:document :bonds])]
      (is (= :solid (get-in reversed [21 :display])))
      (is (= :wedge-end (get-in reversed [22 :display])))
      (is (= (dissoc (bonds 24) :double-side) (reversed 24))))
    (doseq [[command message] [[{:op "format-bonds"} #"Supply a bond format"]
                               [(assoc command :bold "true") #"bold must be true or false"]
                               [(assoc command :hollow-wedges nil) #"hollow-wedges must be true or false"]
                               [(assoc command :double-side 2) #"double-side must be"]]]
      (is (thrown-with-msg? js/Error message (agent/execute context command))))))

(deftest formatting-a-short-double-reports-the-bond-that-loses-its-strokes
  (async done
    (let [document (assoc m/blank :nodes {1 {:elem :Si :pos [140 120]} 2 {:elem :Si :pos [149 120]}}
                          :bonds {10 {:nodes #{1 2} :ends [1 2] :order 2 :double-side 1}})
          selection #{[:bonds 10]}
          command {:op "format-bonds" :double-side 0}
          moved (:document (agent/execute {:document document :selection selection}
                                          (assoc command :double-side -1)))]
      (is (= 2 (count (drawing/bond-primitives (drawing/bond document 10)))))
      (is (= -1 (get-in moved [:bonds 10 :double-side])))
      (is (= 2 (count (drawing/bond-primitives (drawing/bond moved 10)))))
      (-> (agent/apply-plan document selection (plan document selection [command]))
          (.then (fn [_] (is false "The plan should reject the centred double"))
                 (fn [error]
                   (is (= {:index 0 :unpainted-bonds [10]} (ex-data error)))
                   (is (str/includes? (.-message error) "Affected bond IDs 10."))))
          (.finally done)))))

(deftest changing-order-replaces-incompatible-bond-strokes
  (let [nodes (into {} (for [id (range 1 7)] [id {:pos [(* 15 id) 0]}]))
        document (-> (assoc m/blank :nodes nodes)
                     (m/connect 1 2 {:order 2 :display :wavy :mol-stereo 3})
                     (m/connect 3 4 {:order 1 :display :dash})
                     (m/connect 5 6 {:order 1 :display :wavy}))
        [document selection] (m/group-items document #{[:bonds 7] [:bonds 8]})
        context {:document document :selection selection}
        changed (agent/execute context {:op "set-bonds" :properties {:order 3}})
        legacy (assoc-in document [:bonds 7 :order] 3)
        refreshed (:document (agent/execute {:document legacy :selection selection}
                                            {:op "set-bond" :id 7 :properties {:order 3}}))
        strokes (fn [d id] (mapv first (drawing/bond-primitives (drawing/bond d id))))]
    (is (= selection (:selection changed)))
    (is (= [[:order 3 :display :solid] [:order 3 :display :dash] [:order 1 :display :wavy]]
           (mapv (fn [id] (let [{:keys [order display]} (get-in changed [:document :bonds id])]
                            [:order order :display display])) [7 8 9])))
    (is (nil? (get-in changed [:document :bonds 7 :mol-stereo])))
    (doseq [document [(:document changed) legacy refreshed]]
      (is (= [:line :line :line] (strokes document 7))))
    (is (= [:path] (strokes (:document changed) 9)))
    (is (= :solid (get-in refreshed [:bonds 7 :display])))))

(deftest linked-arrow-appearance-commands-check-new-overlaps
  (let [arrow {:kind :arrow :from [10 0] :to [90 0]}
        frame (shapes/from-corners :rectangle [30 -18] [60 -3])
        document (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [100 0]}}
                        :objects {3 arrow 4 frame}
                        :schemes {5 [{:id 6 :reactants [[1]] :products [[2]] :arrows [3]}]})
        source {:document document :selection #{} :ids {}}
        width {:op "set-arrow" :id 3 :properties {:line-width 10}}
        type {:op "set-arrow" :id 3 :properties {:arrow-type "equilibrium"}}
        equilibrium (agent/execute source type)
        gap {:op "set-equilibrium" :id 3 :shaft-spacing 16}]
    (doseq [[context command property expected] [[source width [:style :line-width] 10]
                                                 [equilibrium gap [:shaft-spacing] 16]]]
      (is (thrown-with-msg? js/Error #"would cross foreground artwork" (agent/execute context command)))
      (is (thrown-with-msg? js/Error #"allow-overlap must be true or false"
                            (agent/execute context (assoc command :allow-overlap 1))))
      (let [updated (:document (agent/execute context (assoc command :allow-overlap true)))]
        (is (= expected (get-in updated (into [:objects 3] property))))
        (is (= frame (get-in updated [:objects 4])))
        (is (= (:schemes document) (:schemes updated)))))))

(deftest arrangement-commands-accept-an-explicit-arrow-overlap-override
  (let [context {:document ethanol :selection (m/all-items ethanol) :ids {}}]
    (doseq [command [{:op "scale" :factor 1.3} {:op "transform" :factor 1.3} {:op "reflect" :axis "y"}]]
      (is (= (agent/execute context command) (agent/execute context (assoc command :allow-overlap true))))
      (is (thrown-with-msg? js/Error #"allow-overlap must be true or false"
                            (agent/execute context (assoc command :allow-overlap "true")))))))

(deftest match-caption-size-preserves-the-relative-type-and-wrap-width
  (let [title {:kind :text :pos [20 12] :text-anchor "end" :rotation 15 :wrap-width 85
               :wrap-breaks [5] :style {:font-size 8 :line-spacing 12 :color "#367d80"}
               :runs [{:text "2" :face 64 :size 6}
                      {:text "H in " :face 2 :size 10}
                      {:text "water"}]}
        sample {:kind :text :pos [30 25] :runs [{:text " " :size 30}
                                                {:text "18" :face 64 :size 9}
                                                {:text "O" :size 15}]}
        document (assoc m/blank :nodes {1 {:elem :C :pos [0 0]} 2 {:elem :O :pos [0 14]}
                                        3 {:elem :C :pos [14 0]}}
                         :bonds {4 {:nodes #{1 3} :ends [1 3]}}
                         :objects {5 title 6 sample 7 {:kind :plus :pos [10 30]}})
        context {:document document :selection #{[:objects 5] [:objects 7]}
                 :ids {"sample" [:objects 6]}}
        command {:op "match-caption-size" :sample ["objects" "sample"]}
        result (agent/execute context command)
        resized (get-in result [:document :objects 5])]
    (is (= (assoc (dissoc title :wrap-breaks)
                 :style {:font-size 12 :line-spacing 18 :color "#367d80"}
                 :runs [{:text "2" :face 64 :size 9} {:text "H in " :face 2 :size 15} {:text "water"}])
           resized))
    (is (= (:selection context) (:selection result)))
    (is (= (dissoc document :objects) (dissoc (:document result) :objects)))
    (is (= (dissoc (:objects document) 5) (dissoc (get-in result [:document :objects]) 5)))
    (is (= result (agent/execute result command)))
    (is (= (get-in document [:style :font-size] 10) (editor/text-sample-size document [:nodes 2])))
    (is (thrown-with-msg? js/Error #"Sample must be a printed atom label or caption"
          (agent/execute context (assoc command :sample ["nodes" 1]))))))

(deftest match-text-size-scales-label-runs-and-keeps-the-attachment
  (let [label {:elem :N :pos [14 0] :label-pos [10 3]
               :label-runs [{:text "NH" :size 8 :face 2} {:text "2" :size 12 :face 32}]}
        document (assoc m/blank
                        :nodes {1 {:pos [0 0]} 2 label}
                        :bonds {3 {:nodes #{1 2} :ends [1 2]}}
                        :objects {4 {:kind :text :pos [0 30] :text "Water" :style {:font-size 8}}
                                  5 {:kind :text :pos [0 40] :text "Sample" :style {:font-size 16}}})
        selected #{[:bonds 3] [:objects 4]}
        context {:document document :selection selected :ids {}}
        result (agent/execute context {:op "match-text-size" :sample ["objects" 5]})
        after (:document result)]
    (is (= selected (:selection result)))
    (is (= (:bonds document) (:bonds after)))
    (is (= (:pos label) (get-in after [:nodes 2 :pos])))
    (is (nil? (get-in after [:nodes 2 :label-pos])))
    (is (= (dissoc (:nodes document) 2) (dissoc (:nodes after) 2)))
    (is (= [{:text "NH" :size 16 :face 2} {:text "2" :size 24 :face 32}]
           (get-in after [:nodes 2 :label-runs])))
    (is (= [16 16] (mapv #(editor/text-sample-size after %) [[:nodes 2] [:objects 4]])))
    (let [dense (-> document
                    (assoc-in [:nodes 1] {:elem :O :pos [0 0] :label-alignment :left :hide-hydrogens? true})
                    (assoc-in [:nodes 2] {:elem :N :pos [14 0] :label-alignment :right :hide-hydrogens? true})
                    (assoc-in [:objects 5 :style :font-size] 70))]
      (is (thrown-with-msg? js/Error #"leaves no room for an attachment bond"
                            (agent/execute (assoc context :document dense)
                                           {:op "match-text-size" :sample ["objects" 5]}))))))

(deftest branch-rotation-protects-new-label-overlaps
  (let [document (assoc m/blank
                        :nodes {1 {:pos [0 0]} 2 {:pos [14 0]} 3 {:pos [28 0]}
                                4 {:pos [0 20] :elem :O :label-box [[-5 16] [5 24]]}}
                        :bonds {5 {:nodes #{1 2} :ends [1 2]} 6 {:nodes #{2 3} :ends [2 3]}})
        context {:document document :selection #{} :ids {}}
        command {:op "rotate-branch" :bond 5 :fixed 1 :angle -90}
        overlap (agent/execute context (assoc command :allow-overlap true))
        nudge (agent/execute overlap (assoc command :angle 2))
        clear (agent/execute context (assoc command :angle 90))]
    (is (thrown-with-msg? js/Error #"Branch would cross an atom label"
          (agent/execute context command)))
    (is (thrown-with-msg? js/Error #"allow-overlap must be true or false"
          (agent/execute context (assoc command :allow-overlap "true"))))
    (is (< (v/distance [0 28] (get-in overlap [:document :nodes 3 :pos])) 1e-6))
    (is (< (v/distance [0 -28] (get-in clear [:document :nodes 3 :pos])) 1e-6))
    (is (< (v/distance (v/rotate-degrees [0 28] 2) (get-in nudge [:document :nodes 3 :pos])) 1e-6))
    (is (= (select-keys (:nodes document) [1 4])
           (select-keys (get-in clear [:document :nodes]) [1 4])))))

(deftest branch-rotation-respects-the-artwork-layer
  (let [figure (assoc (shapes/from-corners :rectangle [-3 19] [3 23]) :filled? true)
        document (-> m/blank
                     (assoc :nodes {1 {:pos [0 0]} 2 {:pos [14 0]} 3 {:pos [28 0]}})
                     (m/connect 1 2) (m/connect 2 3)
                     (assoc-in [:objects 6] figure))
        context {:document document :selection #{} :ids {}}
        command {:op "rotate-branch" :bond 4 :fixed 1 :angle -90}
        allowed (:document (agent/execute context (assoc command :allow-overlap true)))
        backdrop (:document (agent/execute (assoc-in context [:document :objects 6 :layer] -1) command))]
    (is (thrown-with-msg? js/Error #"Branch would cross foreground artwork" (agent/execute context command)))
    (is (< (v/distance [0 28] (get-in allowed [:nodes 3 :pos])) 1e-6))
    (is (= (:nodes allowed) (:nodes backdrop)))
    (is (= figure (get-in allowed [:objects 6])))
    (is (= (assoc figure :layer -1) (get-in backdrop [:objects 6])))))

(deftest edit-exact-mechanism-attachments-with-commands
  (let [commands (agent/parse (fs/readFileSync ".agents/skills/molsketch-drawing/references/mechanism.json" "utf8"))
        {:keys [ids] :as context} (reduce agent/execute {:document m/blank :selection #{} :ids {}} commands)
        attack (into [:document] (ids "attack"))
        polarize (into [:document] (ids "polarize"))
        donor (into [:document] (ids "donor"))
        attach {:op "attach-arrow" :id "attack" :end "from"}
        moved (agent/execute context {:op "lone-pair" :id "donor" :pair 1 :toward [74 69]})
        removed (agent/execute moved {:op "lone-pair" :id "donor" :pair 1 :enabled false})
        freed (agent/execute context attach)]
    (is (= {:item (ids "donor") :pair-id 1} (get-in context (into attack [:anchors :from]))))
    (is (= {:item (ids "pi") :fraction 0.5} (get-in context (into polarize [:anchors :from]))))
    (is (= context (agent/execute context (assoc attach :atom "donor" :pair 1))))
    (is (not= (get-in context (conj attack :from)) (get-in moved (conj attack :from))))
    (is (= (get-in context (conj attack :to)) (get-in moved (conj attack :to))))
    (is (= (get-in context polarize) (get-in moved polarize) (get-in removed polarize)))
    (is (= [2] (mapv :pair-id (get-in removed (conj donor :chemical-symbols)))))
    (is (= (get-in moved (conj attack :from)) (get-in removed (conj attack :from))))
    (is (= (get-in context attack) (assoc-in (get-in freed attack) [:anchors :from] {:item (ids "donor") :pair-id 1})))
    (is (nil? (get-in removed (into attack [:anchors :from]))))
    (doseq [[fields message] [[{:atom "donor" :pair 3} #"lone pair present"]
                              [{:atom "donor" :bond "pi"} #"either an atom or a bond"]
                              [{:bond "pi" :fraction 1.2} #"between zero and one"]]]
      (is (thrown-with-msg? js/Error message (agent/execute context (merge attach fields)))))
    (let [cramped (assoc-in context (conj attack :to) [94 82])]
      (is (thrown-with-msg? js/Error #"Leave space" (agent/execute cramped (assoc attach :atom "electrophile")))))
    (let [native (cdxml/read (fs/readFileSync "test/fixtures/native/agent-mechanism.cdxml" "utf8"))
          arrows (->> (:objects native) (sort-by key) (map val) (filter #(= :arrow (:kind %))))
          [native-attack native-polarize] arrows
          pair-anchor (get-in native-attack [:anchors :from])
          mark (some #(when (= (:pair-id pair-anchor) (:pair-id %)) %)
                     (drawing/atom-symbols native (second (:item pair-anchor))))]
      (is (= 2 (count arrows)))
      (is (= :lone-pair (:symbol mark)))
      (is (< (v/distance (:offset mark) [0 -5.62]) 0.01))
      (is (= 0.5 (get-in native-polarize [:anchors :from :fraction])))
      (is (= 2 (:order (get-in native (get-in native-polarize [:anchors :from :item])))))
      (doseq [[actual expected] (map vector (mapcat (juxt :from :to) arrows)
                                     [[58.37 72.6] [91.63 78.64] [98.65 74.8] [97.41 63.47]])]
        (is (< (v/distance actual expected) 0.005))))
    (let [document (:document context)]
      (doseq [restored [(-> document chemdraw/write-binary cdx/read chemdraw/read)
                        (-> document cdxml/write cdxml/read)
                        (-> document svg/write svg/read)]
              :let [arrows (map val (sort-by key (:objects restored)))
                    [attack-arrow polarization] arrows
                    anchor (get-in attack-arrow [:anchors :from])
                    mark (some #(when (= (:pair-id anchor) (:pair-id %)) %)
                               (drawing/atom-symbols restored (second (:item anchor))))]]
        (is (= 2 (count arrows)))
        (is (= :lone-pair (:symbol mark)))
        (is (< (v/distance (:offset mark) (get-in context (into donor [:chemical-symbols 0 :offset]))) 0.01))
        (is (= 0.5 (get-in polarization [:anchors :from :fraction])))
        (doseq [[actual authored] (map vector arrows [(get-in context attack) (get-in context polarize)])
                end [:from :to]]
          (is (< (v/distance (actual end) (authored end)) 0.005)))))))

(deftest command-restyles-an-attached-arrow-with-a-shared-clearance-fit
  (let [commands [{:op "add-atom" :id "oxygen" :pos [85.6 60] :properties {:elem "O" :isotope 18}}
                  {:op "add-atom" :id "carbon" :pos [100 60]}
                  {:op "add-bond" :ends ["carbon" "oxygen"] :properties {:order 2}}
                  {:op "arrow" :id "attack" :from [162 60] :bend [131 63] :to [100 60]}
                  {:op "attach-arrow" :id "attack" :end "to" :atom "carbon"}]
        {:keys [document ids] :as base} (reduce agent/execute {:document m/blank :selection #{} :ids {}} commands)
        id (second (ids "attack"))
        original (get-in document [:objects id])
        command {:op "set-arrow" :id "attack" :properties {:line-width 3 :head-width 4}}
        after (:document (agent/execute base command))
        arrow (get-in after [:objects id])
        before-editor (-> (editor/create document) (assoc :selection #{[:objects id]}) editor/begin-arrow-edit)
        preview (-> before-editor (editor/preview-arrow :line-width "3") (editor/preview-arrow :head-width "4"))
        blocked (editor/preview-arrow preview :line-width "90")]
    (is (= after (editor/document preview)))
    (is (= document (editor/document blocked)))
    (is (= blocked (editor/apply-arrow blocked)))
    (is (= (:from original) (:from arrow)))
    (is (= (:anchors original) (:anchors arrow)))
    (is (> (v/distance (:to original) (:to arrow)) 0.8))
    (is (= (:nodes document) (:nodes after)))
    (is (= (:bonds document) (:bonds after)))
    (is (= document (editor/document (editor/undo (editor/apply-arrow preview)))))
    (is (thrown-with-msg? js/Error #"Leave more space"
                          (agent/execute base (assoc-in command [:properties :line-width] 90))))))

(deftest copy-branch-retains-its-attachment-geometry-style-and-label
  (let [base (-> m/blank
                 (assoc :nodes {1 {:pos [0 0]} 2 {:pos [12 0] :elem :N :hydrogen-count 1}
                                3 {:pos [18 10]} 4 {:pos [88 80] :elem :O :hydrogen-count 2}})
                 (m/connect 1 2 {:display :bold :style {:color "#21773F"}})
                 (m/connect 2 3))
        command {:op "copy-branch" :bond 5 :root 2 :atom 4 :angle 0 :id "link"}
        {:keys [document ids]} (agent/execute {:document base :selection #{}} command)
        link (get-in document (ids "link"))
        [target nitrogen] (m/ends link)
        carbon (first (disj (set (m/neighbours document nitrogen)) target))]
    (is (= [4 nitrogen] (m/ends link)))
    (is (= {:display :bold :style {:color "#21773F"}} (select-keys link [:display :style])))
    (is (= [100 80] (get-in document [:nodes nitrogen :pos])))
    (is (= [106 90] (get-in document [:nodes carbon :pos])))
    (is (= 1 (get-in document [:nodes target :hydrogen-count])
           (get-in document [:nodes nitrogen :hydrogen-count])))
    (is (= (select-keys (:nodes base) [1 2 3]) (select-keys (:nodes document) [1 2 3])))))

(deftest copy-branch-prefers-the-clear-side-and-warns-for-a-blocked-explicit-angle
  (let [base (-> m/blank
                 (assoc :nodes {1 {:pos [0 0]} 2 {:pos [12 0]} 3 {:pos [18 10]}
                                4 {:pos [70 40]} 5 {:pos [56 40]} 6 {:pos [76 29.61]}})
                 (m/connect 1 2) (m/connect 2 3) (m/connect 4 5))
        command {:op "copy-branch" :bond 7 :root 2 :atom 4 :id "link"}
        context {:document base :selection #{}}
        {:keys [document ids]} (agent/execute context command)
        [_ root] (m/ends (get-in document (ids "link")))]
    (is (> (second (get-in document [:nodes root :pos])) 40))
    (is (thrown-with-msg? js/Error #"overlap existing artwork"
                          (agent/execute context (assoc command :angle 60))))))

(deftest move-a-branch-keeps-its-bond-ids-and-stereochemical-order
  (let [base (-> m/blank
                 (assoc :nodes {1 {:pos [0 0] :elem :N :hydrogen-count 1}
                                2 {:pos [-12 0]} 3 {:pos [-18 -10] :elem :O :hydrogen-count 1}
                                4 {:pos [12 0]} 5 {:pos [18 10] :elem :F} 6 {:pos [18 -10] :elem :Cl}})
                 (m/connect 1 2)
                 (m/connect 1 4 {:style {:color "#21773F"}})
                 (m/connect 4 5) (m/connect 4 6) (m/connect 2 3)
                 (assoc-in [:nodes 4 :tetrahedral-order] [8 9 10 0]))
        command {:op "move-branch" :bond 8 :root 4 :atom 3 :angle 180 :id "link"}
        context {:document base :selection #{}}
        {:keys [document ids]} (agent/execute context command)
        point #(get-in %1 [:nodes %2 :pos])
        bond (get-in document (ids "link"))]
    (is (= (m/all-items base) (m/all-items document)))
    (is (= [:bonds 8] (ids "link")))
    (is (= [3 4] (m/ends bond)))
    (is (= {:color "#21773F"} (:style bond)))
    (is (= [8 9 10 0] (m/tetrahedral-order base 4) (m/tetrahedral-order document 4)))
    (is (= [2 0] (mapv #(m/hydrogens document %) [1 3])))
    (is (= (map #(point base %) [1 2 3]) (map #(point document %) [1 2 3])))
    (doseq [[atom expected] [[4 [-30 -10]] [5 [-36 -20]] [6 [-36 0]]]]
      (is (< (v/distance (point document atom) expected) 1e-8)))
    (is (thrown-with-msg? js/Error #"stationary atom"
                          (agent/execute context (assoc command :atom 5))))
    (is (thrown-with-msg? js/Error #"overlap nearby artwork"
                          (agent/execute context (assoc command :angle (v/angle [6 10])))))
    (is (thrown-with-msg? js/Error #"single attachment bond"
                          (agent/execute (assoc-in context [:document :bonds 7 :order] 2) command)))
    (is (thrown-with-msg? js/Error #"single attachment bond"
                          (agent/execute (assoc-in context [:document :objects 12]
                                                   {:kind :bracket :bracket-members #{[:bonds 8]}}) command)))))

(deftest define-and-rename-an-r-group-through-drawing-commands
  (let [atoms {1 {:pos [50 80]} 2 {:pos [64.4 80]}
               3 {:pos [108 80]} 4 {:pos [122.4 80] :elem :F}
               5 {:pos [154 80]} 6 {:pos [168.4 80] :elem :O} 7 {:pos [175.6 92.47]}}
        source (-> (assoc m/blank :nodes atoms)
                   (m/connect 1 2) (m/connect 3 4) (m/connect 5 6) (m/connect 6 7))
        context {:document source :selection #{} :ids {"query" [:nodes 2] "fluoro" [:nodes 3]}}
        op {:op "define-r-group" :query "query" :ports ["fluoro" 5] :id "variants"}
        result (agent/execute context op)
        title (get-in result [:ids "variants"])
        renamed (agent/execute result {:op "set-caption" :id "variants" :text "R12345678901234567890"})
        document (:document renamed)
        defn-before (m/alternative-definition (:document result) title)
        definition (m/alternative-definition document title)
        tree (cdx/read (chemdraw/write-binary document))]
    (is (thrown-with-msg? js/Error #"two separate alternatives"
                         (agent/execute context (assoc op :ports ["fluoro" "fluoro"]))))
    (is (thrown-with-msg? js/Error #"two separate alternatives"
                         (agent/execute context (assoc op :ports ["fluoro" 2]))))
    (is (= #{} (:selection context)))
    (is (= (m/expand-selection document #{title}) (:selection result)))
    (is (= "R12345678901234567890" (get-in document [:nodes 2 :label])))
    (is (> (get-in definition [:frames 0 2]) (get-in defn-before [:frames 0 2])))
    (is (= [{:title title :name "R12345678901234567890" :queries [2]
             :members (vec (sort (:items definition))) :frames (m/alternative-frames document definition)}]
           (:r-groups (agent/inspect document (:selection result)))))
    (is (thrown-with-msg? js/Error #"retain named R-groups" (chemistry/require-chemical-graph document)))
    (is (= 2 (count (:nodes (chemistry/require-chemical-graph
                            (m/selected-document source #{[:nodes 1] [:nodes 2]}))))))
    (doseq [reopened [(chemdraw/read tree)
                      (cdxml/read (cdxml/write document))
                      (svg/read (svg/write document))]]
      (is (= #{2} (get-in reopened [:alternative-definitions 0 :queries])))
      (is (= "R12345678901234567890" (get-in reopened [:nodes 2 :label])))
      (is (= [1 1] (mapv #(get-in reopened [:nodes % :attachment-point]) [3 5])))
      (is (= 4 (count (:bonds reopened)))))
    (let [base (cdxml/read (cdxml/write source))
          authored (:document (agent/execute (assoc context :document base) op))
          [grouped _ group-id] (m/group-items authored (m/all-items authored))
          tree (chemdraw/write grouped)
          objects (source/objects tree)
          wrapper (first (filter #(= 0x8002 (:tag %)) objects))
          alternative (first (filter #(= 0x800a (:tag %)) objects))]
      (is (= group-id (:id wrapper)))
      (is (not= group-id (:id alternative)))
      (is (some #{alternative} (:children wrapper))))))

(deftest define-ranked-r-groups-and-copy-a-query-with-its-ordered-bonds
  (let [base (-> m/blank
                 (assoc :nodes {1 {:pos [36 80]} 2 {:pos [50 80]} 3 {:pos [57 68] :elem :N}
                                4 {:pos [100 80]} 5 {:pos [114 80]} 6 {:pos [121 68]}
                                7 {:pos [100 116]} 8 {:pos [114 116] :elem :O}
                                9 {:pos [121 104]} 10 {:pos [135 104]}})
                 (m/connect 1 2) (m/connect 2 3)
                 (m/connect 4 5) (m/connect 5 6)
                 (m/connect 7 8) (m/connect 8 9) (m/connect 9 10))
        context {:document base :selection #{} :ids {"towards-amine" [:bonds 12]}}
        op {:op "define-r-group" :query 2 :query-bonds ["towards-amine" 11] :ports [4 10 6 7]}
        document (:document (agent/execute context op))
        copied (m/copy-document document #{[:nodes 2]})
        [duplicate _ ids] (m/append-document m/blank copied [5 15])
        [query-order] (map :query-bonds (:r-groups (agent/inspect document #{})))]
    (is (thrown-with-msg? js/Error #"Rank each bond" (agent/execute context (dissoc op :query-bonds))))
    (is (thrown-with-msg? js/Error #"Rank each bond" (agent/execute context (assoc op :query-bonds [11 11]))))
    (is (thrown-with-msg? js/Error #"two separate alternatives" (agent/execute context (assoc op :ports [4 10 6]))))
    (is (= (update-vals (:nodes base) :pos) (update-vals (:nodes document) :pos)))
    (is (= {2 [12 11]} query-order))
    (is (= [1 2 2 1] (mapv #(get-in document [:nodes % :attachment-point]) [4 6 7 10])))
    (is (= (set (keys (:nodes base))) (set (keys (:nodes copied)))))
    (doseq [reopened [duplicate (cdxml/read (cdxml/write duplicate))
                      (chemdraw/read (cdx/read (chemdraw/write-binary duplicate)))]]
      (is (= {(ids [:nodes 2]) [(ids [:bonds 12]) (ids [:bonds 11])]}
             (get-in reopened [:alternative-definitions 0 :query-bonds]))))))

(deftest shape-command-authors-a-native-editable-oval
  (let [context {:document m/blank :selection #{} :ids {}}
        operation {:op "shape" :shape "oval" :from [42 68] :to [18 20]
                   :id "oval" :style {:color "#784F86"}}
        {:keys [document ids]} (agent/execute context operation)
        [kind id] (ids "oval")
        axes {:kind :shape :shape :oval :center [30 44] :major [30 68] :minor [18 44]}
        object (get-in document [kind id])
        reopened (cdxml/read (cdxml/write document))]
    (is (= :objects kind))
    (is (= axes (select-keys object (keys axes))))
    (is (= axes (select-keys (get-in reopened [kind id]) (keys axes))))
    (is (empty? (:nodes reopened)))
    (is (= "#784F86" (str/upper-case (get-in reopened [kind id :style :color]))))
    (is (thrown-with-msg? js/Error #"nonzero width and height"
                          (agent/execute context (assoc operation :to [42 20]))))))

(deftest shape-commands-round-and-square-rectangles-with-point-dimensions
  (let [context {:document m/blank :selection #{} :ids {}}
        create {:op "shape" :shape "rectangle" :from [0 0] :to [40 20] :id "frame"
                :corner-radius 6.5 :style {:line-width 1}}
        rounded (agent/execute context create)
        edit {:op "set-shape" :id "frame" :corner-radius 0}
        frame (fn [result] (get-in (:document result) (get-in result [:ids "frame"])))]
    (is (= 650 (:corner-radius (frame rounded))))
    (is (= 1000 (:corner-radius (frame (agent/execute rounded (assoc edit :corner-radius 20))))))
    (is (= (dissoc (frame rounded) :corner-radius) (frame (agent/execute rounded edit))))
    (is (thrown-with-msg? js/Error #"Only rectangles"
                          (agent/execute context (assoc create :shape "oval"))))
    (is (thrown-with-msg? js/Error #"nonnegative"
                          (agent/execute rounded (assoc edit :corner-radius -1))))))

(deftest shape-appearance-is-partial-and-preserves-native-fill-effects
  (let [input (cdxml/read (fs/readFileSync "test/fixtures/transfer/closed-curve-fills.cdxml" "utf8"))
        context {:document input :selection #{} :ids {}}
        command {:op "set-shape" :id 3 :properties {:bold true :dashed true}
                 :style {:color "#3B7E88"}}
        styled (agent/execute context command)
        edit (fn [context flags] (agent/execute context (assoc command :properties flags)))
        cleared (edit styled {:filled false})
        refilled (edit cleared {:filled true})
        shape #(get-in % [:document :objects 3])]
    (is (= :hatched (:fill-effect (shape styled))))
    (is (every? (shape styled) [:filled? :dashed? :bold?]))
    (is (= (:beziers (shape context)) (:beziers (shape styled)) (:beziers (shape refilled))))
    (is (not (:filled? (shape cleared))))
    (is (nil? (:fill-effect (shape cleared))))
    (is (:filled? (shape refilled)))
    (is (nil? (:fill-effect (shape refilled))))
    (is (thrown-with-msg? js/Error #"bold must be true or false"
                          (edit context {:bold "yes"})))
    (is (thrown-with-msg? js/Error #"Unknown properties"
                          (edit context {:unknown true})))
    (doseq [result [styled cleared refilled]
            readback [(-> (:document result) cdxml/write-for-transfer cdxml/read)
                      (-> (:document result) chemdraw/write-binary cdx/read chemdraw/read)]]
      (let [keys [:filled? :fill-effect :dashed? :bold? :beziers]]
        (is (= (select-keys (shape result) keys) (select-keys (get-in readback [:objects 3]) keys)))))
    (is (= (:bonds input) (get-in styled [:document :bonds])))))

(deftest fuse-existing-rings-retains-geometry-ring-fill-and-bond-anchors
  (let [{base :document fixed-atoms :atoms [target] :bonds} (construction/ring m/blank {:at [15 30]})
        {source :document moving-atoms :atoms [edge styled] :bonds} (construction/ring base {:at [85 30] :size 5})
        [tip next] moving-atoms
        tip-pos (get-in source [:nodes tip :pos])
        end (curves/interpolate tip-pos (get-in source [:nodes next :pos]) 0.25)
        arrow (m/next-id source)
        painted (-> source (ring-fills/set-fill (ring-fills/boundary moving-atoms) "#E1ECF3")
                    (assoc-in [:bonds styled :style] {:line-width 1.2 :color "#3B7E88"})
                    (assoc-in [:objects arrow] {:kind :arrow :from (v/translate end [0 -16]) :to end
                                                :anchors {:to {:item [:bonds edge] :fraction 0.25}}}))
        context {:document painted :selection #{} :ids {"moving" [:bonds edge] "tip" [:nodes tip]}}
        operation {:op "fuse-rings" :from "moving" :to target :id "seam"}
        {fused :document :keys [selection ids]} (agent/execute context operation)
        side-length (fn [document bond] (apply v/distance (map #(get-in document [:nodes % :pos]) (m/ends bond))))]
    (is (= 9 (count (:nodes fused))))
    (is (= 10 (count (:bonds fused))))
    (is (= [(into (set fixed-atoms) (drop 2 moving-atoms))] (m/components fused))
        "One fused molecule remains")
    (is (= (select-keys (:nodes source) fixed-atoms) (select-keys (:nodes fused) fixed-atoms)))
    (doseq [[id bond] (:bonds fused)]
      (is (< (abs (- (side-length source (get-in source [:bonds id])) (side-length fused bond))) 1e-8)))
    (is (= ["#E1ECF3"] (vec (vals (:ring-fills fused)))))
    (is (= [:bonds target] (ids "moving") (ids "seam")))
    (is (= [:nodes (second (m/ends (get-in source [:bonds target])))] (ids "tip")))
    (is (= {:item [:bonds target] :fraction 0.75} (get-in fused [:objects arrow :anchors :to])))
    (is (= (m/molecular-items fused (set (keys (:nodes fused)))) selection))
    (is (thrown-with-msg? js/Error #"same bond length"
          (agent/execute (update context :document assoc-in [:nodes tip :pos] (v/translate tip-pos [3 0])) operation)))
    (is (thrown-with-msg? js/Error #"fit must be true or false"
          (agent/execute context (assoc operation :fit "yes"))))
    (doseq [scale [0.6 1.4]]
      (let [center [85 30]
            resized (m/transform-selection painted (m/molecular-items painted (set moving-atoms))
                                           #(v/translate center (v/scale (v/displacement center %) scale)))
            adjusted (assoc context :document resized)
            {readied :document new-ids :ids} (agent/execute adjusted (assoc operation :fit true))]
        (is (thrown-with-msg? js/Error #"same bond length" (agent/execute adjusted operation)))
        (is (every? (fn [[id {:keys [pos]}]] (< (v/distance pos (get-in readied [:nodes id :pos])) 1e-8))
                    (:nodes fused)))
        (is (= [:bonds target] (new-ids "moving")))
        (is (= (get-in fused [:objects arrow :anchors]) (get-in readied [:objects arrow :anchors])))
        (is (= (:ring-fills fused) (:ring-fills readied)))
        (is (= (get-in painted [:bonds styled :style]) (get-in readied [:bonds styled :style])))
        (doseq [[id bond] (:bonds readied)]
          (is (< (abs (- (side-length fused (get-in fused [:bonds id])) (side-length readied bond))) 1e-8)))))
    (is (thrown-with-msg? js/Error #"remove an existing reaction"
          (agent/execute (assoc-in context [:document :schemes 100]
                                   [{:id 101 :arrows [arrow] :reactants [fixed-atoms] :products [moving-atoms]}]) operation)))))

(deftest aromatic-heterocycle-templates-keep-identity-and-reference-geometry
  (async done
    (let [length 21
          style (assoc m/reference-style :bond-length length)
          expected [[:pyrrole "[nH]1cccc1"] [:furan "o1cccc1"] [:thiophene "s1cccc1"]
                    [:imidazole "[nH]1cncc1"] [:pyrazole "[nH]1nccc1"]
                    [:oxazole "o1cncc1"] [:thiazole "s1cncc1"]
                    [:pyridine "n1ccccc1"] [:pyrimidine "n1cnccc1"]
                    [:pyridazine "n1ncccc1"] [:pyrazine "n1ccncc1"]]
          cases (for [[id smiles] expected
                      :let [{:keys [fragment anchor]} (templates/find-template id style)
                            position #(get-in fragment [:nodes % :pos])]]
                  (do
                    (is (= :C (get-in fragment [:nodes anchor :elem])))
                    (is (every? (fn [bond]
                                  (< (abs (- length (apply v/distance (map position (m/ends bond))))) 1e-6))
                                (vals (:bonds fragment))))
                    (-> (js/Promise.all #js [(chemistry/validate-molecule fragment) (chemistry/canonical-smiles smiles)])
                        (.then (fn [[actual expected]] (is (= expected (:smiles actual)) (name id)))))))]
      (-> (js/Promise.all (into-array cases))
          (.catch #(is false (str %)))
          (.finally done)))))

(deftest alternating-six-ring-fusion-keeps-either-kekule-seam
  (async done
    (let [{fixed :document fixed-atoms :atoms fixed-edges :bonds}
          (construction/ring m/blank {:at [25 40] :size 6 :alternating? true})
          {moving :document moving-edges :bonds}
          (construction/ring fixed {:at [105 40] :size 6 :alternating? true})
          context {:document moving :selection #{} :ids {}}
          expected "c1ccc2ccccc2c1"
          results (vec (for [to (take 2 fixed-edges)
                             from (take 2 moving-edges)
                             :let [{merged :document} (agent/execute context {:op "fuse-rings" :from from :to to})]]
                         (do
                           (is (= (select-keys (:nodes fixed) fixed-atoms)
                                  (select-keys (:nodes merged) fixed-atoms)))
                           (is (= (select-keys (:bonds fixed) fixed-edges)
                                  (select-keys (:bonds merged) fixed-edges)))
                           (is (= 10 (count (:nodes merged))))
                           (is (= 11 (count (:bonds merged))))
                           (is (= 5 (count (filter #(= 2 (:order %)) (vals (:bonds merged))))))
                           merged)))
          {fragment :document incoming :bonds}
          (construction/ring m/blank {:at [105 40] :size 6 :alternating? true})
          target (first (filter #(= 1 (get-in fixed [:bonds % :order] 1)) fixed-edges))
          template (:document (templates/fuse fixed fragment target {:edge (first incoming)}))]
      (is (= #{1 2} (set (map #(get-in moving [:bonds % :order] 1) (take 2 moving-edges)))))
      (is (= #{1 2} (set (map #(get-in fixed [:bonds % :order] 1) (take 2 fixed-edges)))))
      (-> (js/Promise.all (into-array (map chemistry/validate-molecule (conj results template))))
          (.then (fn [structures]
                   (is (= (repeat 5 expected) (map :smiles (array-seq structures))))))
          (.catch #(is false (str %)))
          (.finally done)))))

(deftest aromatic-five-six-ring-fusion-fits-every-carbon-seam
  (async done
    (let [{benzene :document six :atoms six-edges :bonds}
          (construction/ring m/blank {:at [25 40] :size 6 :alternating? true})
          {rings :document five :atoms five-edges :bonds}
          (construction/ring benzene {:at [105 40] :size 5 :alternating? true})
          donor (first (filter #(= 2 (m/bond-order rings %)) five))
          pentagon-edges (remove #(contains? (get-in rings [:bonds % :nodes]) donor) five-edges)
          cases (for [[element aromatic-label] [[:N "[nH]"] [:O "o"] [:S "s"]]
                      six-edge (take 2 six-edges)
                      five-edge pentagon-edges
                      five-stationary? [false true]
                      :let [document (assoc-in rings [:nodes donor :elem] element)
                            [target source stationary moving] (if five-stationary?
                                                                [five-edge six-edge five six]
                                                                [six-edge five-edge six five])
                            fixed (m/selected-document document (m/molecular-items document (set stationary)))
                            fragment (m/selected-document document (m/molecular-items document (set moving)))
                            adjacent? (some (m/neighbours document donor) (m/ends (get-in rings [:bonds five-edge])))
                            identity (str "c1ccc2"
                                          (if adjacent? (str "cc" aromatic-label "c") (str "c" aromatic-label "cc"))
                                          "2c1")
                            context {:document document :selection #{} :ids {}}]
                      merged [(:document (agent/execute context {:op "fuse-rings" :from source :to target}))
                              (:document (templates/fuse fixed fragment target {:edge source}))]]
                  (do
                    (is (= (select-keys (:nodes document) stationary)
                           (select-keys (:nodes merged) stationary)))
                    (is (= 10 (count (:bonds merged))))
                    (is (= 4 (count (filter #(= 2 (:order %)) (vals (:bonds merged))))))
                    (is (every? #(= 4 (m/bond-order merged %)) (m/ends (get-in document [:bonds target]))))
                    (-> (js/Promise.all #js [(chemistry/validate-molecule merged) (chemistry/canonical-smiles identity)])
                        (.then (fn [[actual expected]] (is (= expected (:smiles actual))))))))]
      (-> (js/Promise.all (into-array cases))
          (.catch #(is false (str %)))
          (.finally done)))))

(deftest aromatic-five-ring-fusion-requires-a-complete-pi-matching
  (async done
    (let [{furan :document furan-atoms :atoms furan-edges :bonds}
          (construction/ring m/blank {:at [25 40] :size 5 :alternating? true})
          {rings :document thiophene-atoms :atoms thiophene-edges :bonds}
          (construction/ring furan {:at [105 40] :size 5 :alternating? true})
          document (-> rings (assoc-in [:nodes (peek furan-atoms) :elem] :O)
                       (assoc-in [:nodes (peek thiophene-atoms) :elem] :S))
          context {:document document :selection #{} :ids {}}
          operation {:op "fuse-rings" :to (second furan-edges)}
          fused (:document (agent/execute context (assoc operation :from (first thiophene-edges))))]
      (is (thrown-with-msg? js/Error #"These edges cannot be fused"
            (agent/execute context (assoc operation :from (second thiophene-edges)))))
      (-> (chemistry/validate-molecule fused)
          (.then (fn [result] (is (= {:smiles "c1cc2cocc2s1" :atoms 8 :bonds 9} result))))
          (.catch #(is false (str %)))
          (.finally done)))))

(deftest fusion-keeps-rejecting-incompatible-nonaromatic-rings
  (let [{fixed :document fixed-edges :bonds}
        (construction/ring m/blank {:at [25 40] :size 8 :alternating? true})
        {moving :document moving-edges :bonds}
        (construction/ring fixed {:at [105 40] :size 8 :alternating? true})
        single (fn [edges] (first (filter #(= 1 (get-in moving [:bonds % :order] 1)) edges)))
        from (single moving-edges)
        to (single fixed-edges)]
    (is (thrown-with-msg? js/Error #"These edges cannot be fused"
          (agent/execute {:document moving :selection #{} :ids {}}
                         {:op "fuse-rings" :from from :to to})))))

(deftest template-fusion-fits-the-whole-template-around-neighbouring-bonds
  (let [{host :document [seam] :bonds} (construction/ring m/blank {:at [80 90]})
        [with-start a] (m/add-atom host [24 115])
        [with-end b] (m/add-atom with-start [110 115])
        crossing (m/next-id with-end)
        blocked (m/connect with-end a b)
        context {:document blocked :selection #{} :ids {}}
        operation {:op "template" :name "decalin" :bond seam}
        pinned (assoc operation :edge 15)
        result (:document (agent/execute context operation))
        override (:document (agent/execute context (assoc pinned :allow-overlap true)))]
    (is (= 16 (count (:nodes result)) (count (:nodes override))))
    (is (= [] (drawing/bond-crossings result)))
    (doseq [kind [:nodes :bonds]]
      (is (= (kind blocked) (select-keys (kind result) (keys (kind blocked))))))
    (try
      (agent/execute context pinned)
      (is false "The pinned template crosses the nearby bond")
      (catch :default error
        (is (str/includes? (.-message error) "Template would cross an existing bond"))
        (is (= #{crossing} (get-in (ex-data error) [:ring-collision :crossing-bonds])))
        (is (= 10 (count (get-in (ex-data error) [:ring-collision :template-edges]))))))
    (is (seq (drawing/bond-crossings override)))))

(deftest free-template-placement-checks-existing-ink-when-requested
  (let [source (assoc m/blank :nodes {1 {:pos [30 80]} 2 {:pos [130 80]}}
                             :bonds {3 {:ends [1 2] :nodes #{1 2}}})
        context {:document source :selection #{} :ids {}}
        operation {:op "template" :name "5alpha-androstane" :at [80 85] :allow-overlap false}
        clear (:document (agent/execute context (assoc operation :at [80 20])))
        override (:document (agent/execute context (assoc operation :allow-overlap true)))]
    (try
      (agent/execute context operation)
      (is false "The template should be blocked by the host bond")
      (catch :default error
        (is (= #{3} (get-in (ex-data error) [:ring-collision :crossing-bonds])))
        (is (= 22 (count (get-in (ex-data error) [:ring-collision :template-edges]))))))
    (is (empty? (drawing/bond-crossings clear)))
    (is (seq (drawing/bond-crossings override)))
    (is (= (:bonds override) (get-in (agent/execute context (dissoc operation :allow-overlap)) [:document :bonds])))
    (doseq [document [clear override]]
      (is (= (:nodes source) (select-keys (:nodes document) [1 2])))
      (is (= 23 (count (:bonds document)))))))

(deftest template-fusion-checks-both-faces-of-an-internal-seam
  (let [[start a] (m/add-atom m/blank [80 80])
        [ends b] (m/add-atom start [80 94.3984375])
        seam (m/next-id ends)
        bare (m/connect ends a b)
        [occupied oxygen] (m/add-atom bare [70 87.2] {:elem :O})
        fragment (:fragment (templates/find-template :decalin (:style bare)))
        options {:edge 21}
        clear (:document (templates/fuse bare fragment seam options))]
    (is (= 10 (count (:nodes clear))))
    (is (= 11 (count (:bonds clear))))
    (is (= (get-in bare [:bonds seam]) (get-in clear [:bonds seam])))
    (try
      (templates/fuse occupied fragment seam options)
      (is false "An unrelated oxygen is enclosed by one of the template rings")
      (catch :default error
        (is (str/includes? (.-message error) "Template would enclose existing atoms"))
        (is (= #{oxygen} (get-in (ex-data error) [:ring-collision :enclosed-atoms])))))))

(deftest template-fusion-checks-label-ink-outside-the-ring
  (let [[start a] (m/add-atom m/blank [80 80])
        [ends b] (m/add-atom start [80 94.3984375])
        seam (m/next-id ends)
        bare (m/connect ends a b)
        [crowded oxygen] (m/add-atom bare [112 87] {:elem :O :style {:font-size 18}})
        fragment (:fragment (templates/find-template :decalin (:style bare)))
        options {:edge 21 :side :left}
        clear (templates/fuse bare fragment seam options)
        forced (templates/fuse crowded fragment seam (assoc options :allow-overlap? true))]
    (is (= 11 (count (get-in clear [:document :bonds])) (count (get-in forced [:document :bonds]))))
    (is (= (get-in crowded [:nodes oxygen]) (get-in forced [:document :nodes oxygen])))
    (try
      (templates/fuse crowded fragment seam options)
      (is false "The outside label crosses a newly fused edge")
      (catch :default error
        (let [obstruction (:ring-collision (ex-data error))]
          (is (str/includes? (.-message error) "Template would touch an existing atom label"))
          (is (= #{oxygen} (:colliding-atoms obstruction)))
          (is (empty? (:enclosed-atoms obstruction))))))))

(deftest reverse-template-fusion-retains-a-remote-stereocentre
  (async done
    (let [{host :document [seam] :bonds} (construction/ring m/blank {:at [80 90]})
          fragment (:fragment (templates/find-template :morpholine (:style host)))
          remote (get-in fragment [:nodes 5 :pos])
          [substituted methyl] (m/add-atom fragment (v/translate remote [12 -8]))
          substituted (m/connect substituted 5 methyl {:display :wedge})
          [direct reversed] (mapv #(:document (templates/fuse host substituted seam {:edge 8 :reverse? %})) [false true])
          wedges (fn [document] (set (keep m/wedged-atom (vals (:bonds document)))))]
      (is (= 11 (count (:nodes direct)) (count (:nodes reversed))))
      (is (= 1 (count (wedges direct)) (count (wedges reversed))))
      (is (not= (:nodes direct) (:nodes reversed)))
      (doseq [result [direct reversed] kind [:nodes :bonds]]
        (is (= (kind host) (select-keys (kind result) (keys (kind host))))))
      (-> (js/Promise.all #js [(chemistry/validate-molecule direct) (chemistry/validate-molecule reversed)])
          (.then (fn [results]
                   (let [[a b] (map :smiles (array-seq results))]
                     (is (str/includes? a "@"))
                     (is (= a b)))))
          (.catch #(is false (str %)))
          (.finally done)))))

(deftest template-fusion-rejects-reversing-unlike-atoms
  (let [[host carbon] (m/add-atom m/blank [24 36])
        [host nitrogen] (m/add-atom host [38.3984375 36] {:elem :N})
        seam (m/next-id host)
        host (m/connect host carbon nitrogen)
        context {:document host :selection #{} :ids {}}
        operation {:op "template" :name "morpholine" :bond seam :edge 9}]
    (is (= 6 (count (:bonds (:document (agent/execute context operation))))))
    (is (thrown-with-msg? js/Error #"cannot fuse with its ends reversed"
          (agent/execute context (assoc operation :reverse true))))
    (is (thrown-with-msg? js/Error #"reverse must be true or false"
          (agent/execute context (assoc operation :reverse "yes"))))))

(deftest fused-decalin-retains-both-seams-in-the-native-resave
  (let [original (cdxml/read (fs/readFileSync "test/fixtures/transfer/template-fusion-clear.cdxml" "utf8"))
        native (chemdraw/read (cdx/read (fs/readFileSync "test/fixtures/native/template-fusion-clear.cdx")))
        geometry (fn [document]
                   (let [positions (update-vals (:nodes document) :pos)]
                     (into #{} (map #(set (map positions (m/ends %)))) (vals (:bonds document)))))]
    (is (= 14 (count (:nodes original)) (count (:nodes native))))
    (is (= 16 (count (:bonds original)) (count (:bonds native))))
    (is (= (geometry original) (geometry native)))
    (is (empty? (drawing/bond-crossings native)))))

(deftest headless-translation-follows-explicit-reaction-links
  (let [document (assoc m/blank
                       :nodes {1 {:pos [30 80]} 2 {:pos [44 80]} 3 {:pos [135 80]} 4 {:pos [149 80]}}
                       :bonds {5 {:nodes #{1 2}} 6 {:nodes #{3 4}}}
                       :objects {7 {:kind :arrow :from [52 80] :to [127 80]}})
        step {:reactants [1] :products [3] :arrows [7] :follow-participants true}
        linked (agent/execute {:document document :selection #{}} {:op "reaction" :steps [step]})
        move {:op "translate" :items [["nodes" 3] ["nodes" 4]] :delta [0 -28]}
        moved (:document (agent/execute linked move))
        snapped (:document (agent/execute linked (assoc move :snap-angle true)))
        {:keys [from to]} (get-in snapped [:objects 7])
        first-step (first (mapcat val (:schemes moved)))]
    (doseq [role [:above :below]]
      (is (thrown-with-msg? js/Error #"cannot also be its condition"
                            (agent/execute {:document document :selection #{}}
                                           {:op "reaction" :steps [(assoc step role [["objects" 7]])]}))))
    (is (:follow-participants? first-step))
    (is (= [[1 2]] (:reactants first-step)))
    (is (= [[3 4]] (:products first-step)))
    (is (= [135 52] (get-in moved [:nodes 3 :pos])))
    (is (= (:nodes moved) (:nodes snapped)))
    (is (< (abs (- (v/angle (v/displacement from to)) 15)) 1e-8))
    (is (thrown-with-msg? js/Error #"snap-angle must be true or false"
          (agent/execute linked (assoc move :snap-angle "yes"))))
    (is (< (second (get-in moved [:objects 7 :to])) (second (get-in moved [:objects 7 :from])) 80))))

(deftest headless-steps-can-follow-multiple-participants-and-a-separator
  (async done
    (let [document (assoc m/blank
                         :nodes {1 {:pos [10 70]} 2 {:pos [25 70]}
                                 3 {:pos [68 70]} 4 {:pos [82 70]}
                                 5 {:pos [137 70]} 6 {:pos [152 70]}}
                         :bonds {7 {:nodes #{1 2}} 8 {:nodes #{3 4}} 9 {:nodes #{5 6}}}
                         :objects {10 (m/plus-mark m/blank [47 70])
                                   11 {:kind :arrow :from [89 70] :to [130 70]}})
          step {:reactants [1 3] :products [5] :arrows [11] :pluses [10] :follow-participants true}
          commands [{:op "reaction" :steps [step]}
                    {:op "translate" :items [["nodes" 1] ["nodes" 2]] :delta [-20 0]}]]
      (-> (agent/apply-plan document #{} (plan document #{} commands))
          (.then (fn [{:keys [document]}]
                   (is (< (v/distance [37 70] (get-in document [:objects 10 :pos])) 1e-8))
                   (is (= [[89 70] [130 70]] ((juxt :from :to) (get-in document [:objects 11]))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest link-a-free-curved-retrosynthesis-arrow
  (let [arrow (arrows/set-handle {:kind :arrow :arrow-type :retrosynthetic
                                  :from [125 60] :to [50 60]} :bend [90 51])
        document (assoc m/blank
                        :nodes {1 {:pos [20 60] :elem :O} 2 {:pos [155 82] :elem :N}}
                        :objects {3 arrow 4 {:kind :text :text "Heat" :pos [86 40] :text-anchor :middle}})
        context {:document document :selection #{[:objects 3]}}
        operation {:op "link-arrow" :arrow 3 :reactant 1 :product 2}
        result (agent/execute context operation)
        linked (:document result)
        placed (get-in linked [:objects 3])
        step (first (mapcat val (:schemes linked)))]
    (is (= (:selection context) (:selection result)))
    (is (= (:nodes document) (:nodes linked)))
    (is (= [[1]] (:reactants step)))
    (is (= [[2]] (:products step)))
    (is (= [3] (:arrows step)))
    (is (= [{:object 4}] (:above step)))
    (is (= (get-in document [:objects 4]) (get-in linked [:objects 4])))
    (is (:follow-participants? step))
    (is (= :retrosynthetic (:arrow-type placed)))
    (is (= (get-in arrow [:arc :angle]) (get-in placed [:arc :angle])))
    (is (> (first (:from placed)) (first (:to placed))))
    (is (thrown-with-msg? js/Error #"different molecule" (agent/execute context (assoc operation :product 1))))
    (is (thrown-with-msg? js/Error #"free reaction arrow" (agent/execute result operation)))
    (is (thrown-with-msg? js/Error #"free reaction arrow"
                          (agent/execute (assoc-in context [:document :objects 3 :anchors :from] {:item [:nodes 2]})
                                         operation)))))

(deftest link-retrosynthesis-one-end-at-a-time
  (let [arrow (arrows/set-handle {:kind :arrow :arrow-type :retrosynthetic
                                  :from [125 60] :to [50 60]} :bend [90 51])
        document (assoc m/blank :nodes {1 {:pos [20 60] :elem :O} 2 {:pos [155 60] :elem :N}}
                        :objects {3 arrow})
        context {:document document :selection #{[:objects 3]}}
        captioned (agent/execute context {:op "caption" :id "conditions" :arrow 3 :text "Heat"})
        partial (agent/execute captioned {:op "link-arrow" :arrow 3 :reactant 1})
        draft (:document partial)
        draft-step (first (mapcat val (:schemes draft)))
        moved (:document (agent/execute partial {:op "translate" :items [["nodes" 1]] :delta [-4 30]}))
        complete (:document (agent/execute partial {:op "link-arrow" :arrow 3 :product 2}))
        step (first (mapcat val (:schemes complete)))]
    (is (= [[1]] (:reactants draft-step)))
    (is (empty? (:products draft-step)))
    (is (= (:from arrow) (get-in draft [:objects 3 :from])))
    (is (:follow-participants? draft-step))
    (is (= (:from arrow) (get-in moved [:objects 3 :from])))
    (is (not= (get-in draft [:objects 3 :to]) (get-in moved [:objects 3 :to])))
    (is (= (:schemes draft) (:schemes moved)))
    (is (= [[1]] (:reactants step)))
    (is (= [[2]] (:products step)))
    (is (= (:id draft-step) (:id step)))
    (is (= (:above draft-step) (:above step)))
    (is (= (get-in arrow [:arc :angle]) (get-in complete [:objects 3 :arc :angle])))
    (is (:follow-participants? step))
    (is (= (:schemes draft) (:schemes (cdxml/read (cdxml/write draft)))))))

(deftest link-a-draft-arrow-into-the-chosen-scheme
  (let [base (assoc m/blank
                    :nodes {1 {:pos [20 60]} 2 {:pos [120 60]} 3 {:pos [120 150]}
                            4 {:pos [260 60]} 5 {:pos [280 210]} 6 {:pos [390 210]}}
                    :objects {11 {:kind :arrow :from [45 60] :to [95 60]}
                              12 {:kind :arrow :from [120 130] :to [120 80]}
                              13 {:kind :arrow :from [146 60] :to [200 60]}
                              14 {:kind :arrow :from [305 210] :to [366 210]}}
                    :schemes {21 [{:id 22 :arrows [11] :reactants [[1]] :products [[2]]}]
                              23 [{:id 24 :arrows [12] :reactants [[3]] :products [[2]]}]
                              25 [{:id 26 :arrows [14] :reactants [[5]] :products [[6]]}]})
        selected #{[:nodes 3] [:objects 13]}
        context {:document base :selection selected :ids {"lower" [:schemes 23]}}
        captioned (agent/execute context {:op "caption" :id "condition" :arrow 13 :text "Heat"})
        first-end {:op "link-arrow" :arrow 13 :reactant 2}
        draft (agent/execute captioned first-end)
        draft-link (reactions/linked-step (:document draft) 13)
        draft-step (get (:steps draft-link) (:active draft-link))
        finish {:op "link-arrow" :arrow 13 :product 4}
        separate (agent/execute draft finish)
        explicit (agent/execute draft (assoc finish :scheme "lower"))
        updated (:document explicit)
        joined (get-in updated [:schemes 23])
        started-in-route (agent/execute captioned (assoc first-end :scheme "lower"))]
    (is (= 4 (count (get-in separate [:document :schemes]))))
    (is (re-find #"saved separately" (first (:notices separate))))
    (is (= 3 (count (:schemes updated))))
    (is (empty? (:notices explicit)))
    (is (= [[12] [13]] (mapv :arrows joined)))
    (is (= (:id draft-step) (:id (peek joined))))
    (is (= (:above draft-step) (:above (peek joined))))
    (is (= [[2]] (:reactants (peek joined))))
    (is (= [[4]] (:products (peek joined))))
    (is (:follow-participants? (peek joined)))
    (is (= (:nodes base) (:nodes updated)))
    (is (= selected (:selection explicit)))
    (is (= (select-keys (:schemes base) [21 25]) (select-keys (:schemes updated) [21 25])))
    (is (= updated (:document (agent/execute started-in-route finish))))
    (is (thrown-with-msg? js/Error #"share a drawn molecule" (agent/execute draft (assoc finish :scheme 25))))
    (is (thrown-with-msg? js/Error #"already belongs to another multi-step scheme"
                          (agent/execute started-in-route (assoc finish :scheme 21))))))

(deftest linking-an-ion-inherits-the-chosen-routes-participant
  (let [base (assoc m/blank
                    :nodes {1 {:pos [15 65]} 2 {:pos [85 65] :elem :Na :charge 1}
                            3 {:pos [105 65] :elem :Cl :charge -1} 4 {:pos [205 85]}
                            5 {:pos [85 28] :elem :O} 6 {:pos [18 26]}}
                    :objects {11 {:kind :arrow :from [32 65] :to [67 65]}
                              12 {:kind :arrow :from [35 26] :to [67 26]}
                              13 {:kind :arrow :from [126 68] :to [166 78]}}
                    :schemes {21 [{:id 22 :arrows [11] :reactants [[1]] :products [[2 3]]}]
                              23 [{:id 24 :arrows [12] :reactants [[6]] :products [[2 5]]}]})
        context {:document base :selection #{}}
        start {:op "link-arrow" :arrow 13 :reactant 2 :scheme 21}
        partial (agent/execute context start)
        finish {:op "link-arrow" :arrow 13 :product 4}
        step #(peek (get-in % [:document :schemes 21]))
        upper (assoc-in context [:document :objects 13 :to] [166 45])
        other-route (agent/execute upper (assoc start :scheme 23))]
    (is (= [[2 3]] (:reactants (step partial))))
    (is (empty? (:products (step partial))))
    (is (= [[2 3]] (:reactants (step (agent/execute partial finish)))))
    (is (= [[4]] (:products (step (agent/execute partial finish)))))
    (is (= [[2 5]] (:reactants (peek (get-in other-route [:document :schemes 23])))))
    (is (thrown-with-msg? js/Error #"different molecule"
                          (agent/execute partial (assoc finish :product 3))))))

(deftest retargeting-a-reactant-keeps-other-maps-and-refits-its-separator
  (let [document (assoc m/blank
                        :nodes {1 {:pos [10 70]} 2 {:pos [25 70]}
                                3 {:pos [68 70]} 4 {:pos [82 70]}
                                5 {:pos [180 70]} 6 {:pos [195 70]}
                                7 {:pos [68 120]} 8 {:pos [82 120]}}
                        :bonds {9 {:nodes #{1 2}} 10 {:nodes #{3 4}} 11 {:nodes #{5 6}} 12 {:nodes #{7 8}}}
                        :objects {13 (m/plus-mark m/blank [47 70])
                                  14 {:kind :arrow :from [89 70] :to [173 70]}
                                  15 {:kind :text :text "Heat" :pos [127 63]}})
        step {:reactants [1 3] :products [5] :arrows [14] :pluses [13] :above [["objects" 15]]
              :atom-map [[1 5] [3 6]] :manual-map [[1 5]] :auto-map [[3 6]] :follow-participants true}
        context (agent/execute {:document document :selection #{[:nodes 7]}} {:op "reaction" :steps [step]})
        operation {:op "retarget-reaction-end" :id 14 :end "from" :atom 7}
        result (agent/execute context operation)
        changed (:document result)
        from-before #(get-in document [:objects % :pos])
        from-after #(get-in changed [:objects % :pos])
        saved-step (first (mapcat val (:schemes changed)))]
    (is (= (:selection context) (:selection result)))
    (is (= (:nodes document) (:nodes changed)))
    (is (= [[1 2] [7 8]] (:reactants saved-step)))
    (is (= [[5 6]] (:products saved-step)))
    (is (= [[1 5]] (:atom-map saved-step) (:manual-map saved-step)))
    (is (empty? (:auto-map saved-step)))
    (is (= [13] (:pluses saved-step)))
    (is (= [{:object 15}] (:above saved-step)))
    (is (> (second (from-after 13)) (+ 10 (second (from-before 13)))))
    (is (> (second (from-after 15)) (+ 10 (second (from-before 15)))))
    (is (thrown-with-msg? js/Error #"already has a role" (agent/execute context (assoc operation :atom 1))))))

(deftest commands-place-reaction-separators-with-the-same-clearance-as-the-canvas
  (let [arrow {:kind :arrow :from [90 90] :to [157 90]}
        step {:id 21 :reactants [[2]] :products [[3]] :arrows [8] :above [{:object 10}]}
        document (assoc m/blank :nodes {1 {:pos [21 90] :elem :O} 2 {:pos [64 90] :elem :N}
                                        3 {:pos [189 90] :elem :S}}
                         :objects {8 arrow, 10 {:kind :text :pos [124 66] :text "Heat"}}
                         :schemes {20 [step]})
        position [43 88]
        context {:document document :selection #{[:nodes 3]}}
        command {:op "plus" :id "separator" :pos position :link true}
        result (agent/execute context command)
        after (:document result)
        separator (get-in result [:ids "separator" 1])
        clicked (editor/place-plus (assoc (editor/create document) :tool :plus) position {})
        blocked (assoc-in context [:document :objects 30]
                          (assoc (shapes/from-corners :rectangle [36 83] [52 98]) :filled? true))
        ambiguous (-> context
                      (assoc-in [:document :objects 23] arrow)
                      (update-in [:document :schemes 20] conj (assoc step :id 22 :arrows [23])))]
    (is (= after (editor/document clicked)))
    (is (= (:selection context) (:selection result)))
    (is (= (assoc step :reactants [[2] [1]] :pluses [separator])
           (get-in after [:schemes 20 0])))
    (is (not= position (get-in after [:objects separator :pos])))
    (is (= position (get-in (agent/execute context (dissoc command :link)) [:document :objects separator :pos])))
    (is (thrown-with-msg? js/Error #"Foreground artwork covers this reaction gap" (agent/execute blocked command)))
    (is (thrown-with-msg? js/Error #"unambiguous gap" (agent/execute ambiguous command)))
    (is (thrown-with-msg? js/Error #"link must be true or false" (agent/execute context (assoc command :link "true"))))))

(deftest caption-edits-release-separator-links-when-the-sign-changes
  (let [document (assoc m/blank
                        :nodes {8 {:pos [20 60]} 9 {:pos [106 60]} 10 {:pos [145 60]}
                                11 {:pos [216 60]} 12 {:pos [310 60]}}
                        :objects {1 {:kind :text :text "+" :pos [100 60]}
                                  2 {:kind :plus :pos [180 60] :span 3}
                                  5 {:kind :arrow :from [42 60] :to [78 60]}
                                  7 {:kind :arrow :from [237 60] :to [286 60]}}
                        :schemes {3 [{:id 4 :pluses [1] :arrows [5] :reactants [[8]] :products [[9] [10]]}
                                     {:id 6 :pluses [1 2] :arrows [7] :reactants [[9] [10] [11]] :products [[12]]
                                      :atom-map [[10 12]] :manual-map [[10 12]]}]})
        context {:document document :selection #{[:objects 1]}}
        edit {:op "set-caption" :id 1}
        restyled (agent/execute context (assoc edit :style {:font-size 12}))
        {renamed :document :keys [selection]} (agent/execute restyled (assoc edit :text "Coproduct"))
        expected (-> (:schemes document)
                     (assoc-in [3 0 :pluses] [])
                     (assoc-in [3 1 :pluses] [2]))]
    (is (= (:schemes document) (get-in restyled [:document :schemes])))
    (is (= expected (:schemes renamed)))
    (is (= "Coproduct" (get-in renamed [:objects 1 :text])))
    (is (= (get-in document [:objects 1 :pos]) (get-in renamed [:objects 1 :pos])))
    (is (= 12 (get-in renamed [:objects 1 :style :font-size])))
    (is (= (:selection context) selection))))

(deftest author-and-reset-caption-spacing-through-commands
  (let [context (agent/execute {:document m/blank :selection #{} :ids {}}
                               {:op "caption" :id "heading" :pos [30 30] :text "Hg\nWg\nyp\nAb"
                                :line-spacing "auto" :style {:font "Times New Roman" :font-size 18}})
        id (second (get-in context [:ids "heading"]))
        edit {:op "set-caption" :id "heading"}
        spacing #(get-in % [:document :objects id :style :line-spacing])]
    (is (= :auto (spacing context)))
    (doseq [[input expected] [["variable" :variable] [19.35 19.35] [nil nil]]]
      (let [updated (agent/execute context (assoc edit :line-spacing input))]
        (is (= expected (spacing updated)))
        (is (= "Hg\nWg\nyp\nAb" (get-in updated [:document :objects id :text])))
        (is (= [30 30] (get-in updated [:document :objects id :pos])))))
    (doseq [invalid [0.05 1638.4 "fixed" "19.35" true]]
      (is (thrown-with-msg? js/Error #"Caption line spacing must be"
            (agent/execute context (assoc edit :line-spacing invalid)))))))

(deftest author-and-update-live-analysis-within-one-command-plan
  (async done
    (let [input (m/transform-selection ethanol #{} #(v/translate % [120 90]))
          position [132 119]
          commands [{:op "analysis-caption" :id "mass-caption" :items [["bonds" 4]]
                     :pos position :fields ["formula" "exact-mass"]}
                    {:op "set-atom" :id 3 :properties {:elem "N"}}]]
      (-> (agent/apply-plan input #{} (plan input #{} commands))
          (.then (fn [{:keys [document ids]}]
                   (let [caption (ids "mass-caption")
                         updated (get-in document caption)
                         copy (m/copy-document document (m/molecular-items document #{1 2 3}))
                         [duplicated] (m/append-document document copy [80 0])
                         tree (cdx/read (chemdraw/write-binary duplicated))
                         definitions (filter source/chemical-property? (source/objects tree))]
                     (is (= "Chemical Formula: C2H7N\nExact Mass: 45.06" (:text updated)))
                     (is (= position (:pos updated)))
                     (is (= #{1 2 3} (get-in updated [:analysis-basis :atoms])))
                     (is (= #{4 5} (get-in updated [:analysis-basis :bonds])))
                     (is (= 2 (count definitions)))
                     (is (= 2 (count (set (map #(get-in % [:properties 0xb82]) definitions)))))
                     (doseq [reopened [(-> document svg/write svg/read) (-> document cdxml/write-for-transfer cdxml/read)]]
                       (is (= (:text updated) (get-in reopened (conj caption :text))))
                       (is (= (:pos updated) (get-in reopened (conj caption :pos))))))
                   (done)))
          (.catch (fn [error] (is false (.-message error)) (done)))))))

(deftest author-and-reset-caption-wrap-through-commands
  (let [context (agent/execute {:document m/blank :selection #{} :ids {}}
                               {:op "caption" :id "condition" :pos [40 40] :text "Stir at room temperature"
                                :wrap-width 70})
        id (second (get-in context [:ids "condition"]))
        caption #(get-in % [:document :objects id])
        edit {:op "set-caption" :id "condition" :wrap-width nil}]
    (is (= 70 (:wrap-width (caption context))))
    (is (nil? (:wrap-width (caption (agent/execute context edit)))))
    (is (= "Stir at room temperature" (:text (caption (agent/execute context edit)))))
    (is (thrown-with-msg? js/Error #"Caption wrap width must be"
          (agent/execute context (assoc edit :wrap-width 5.5))))))

(deftest revise-a-condition-and-change-its-side-in-one-command
  (let [caption {:kind :text :text "Heat" :pos [64 44] :text-anchor "middle"}
        arrow {:kind :arrow :from [110 60] :to [18 60] :control [64 31]}
        document (assoc m/blank :nodes {1 {:pos [0 60]} 2 {:pos [128 60]} 3 {:pos [280 60]}}
                        :objects {4 arrow 5 caption 6 {:kind :arrow :from [155 60] :to [260 60]}
                                  7 {:kind :text :text "Workup" :pos [192 42]}}
                        :schemes {10 [{:id 8 :arrows [4] :reactants [[2]] :products [[1]] :above [{:object 5}]
                                       :atom-map [[2 1]] :manual-map [[2 1]]}
                                      {:id 9 :arrows [6] :reactants [[1]] :products [[3]] :above [{:object 7}]}]})
        selection #{[:nodes 2]}
        ctx {:document document :selection selection :ids {"condition" [:objects 5]}}
        command {:op "set-caption" :id "condition" :text "H2O" :side "below"}
        {updated :document saved-selection :selection} (agent/execute ctx command)
        manual (-> (editor/create document)
                   (editor/begin-caption nil 5)
                   (editor/change-caption-text "H2O")
                   (editor/change-condition-side :below)
                   editor/apply-caption
                   editor/document)
        shared (assoc-in ctx [:document :schemes 10 1 :above] [{:object 5}])
        unlinked (update-in ctx [:document] dissoc :schemes)]
    (is (= (get-in manual [:objects 5]) (get-in updated [:objects 5])))
    (is (= (:schemes manual) (:schemes updated)))
    (is (= [[2 1]] (get-in updated [:schemes 10 0 :manual-map])))
    (is (= selection saved-selection))
    (is (some :auto-script? (get-in updated [:objects 5 :runs])))
    (is (not-any? :auto-script? (get-in (agent/execute ctx (assoc command :formula false)) [:document :objects 5 :runs])))
    (is (= (dissoc (:objects document) 5) (dissoc (:objects updated) 5)))
    (is (= updated (:document (agent/execute (assoc ctx :document updated) command))))
    (is (thrown-with-msg? js/Error #"Unknown condition side" (agent/execute ctx (assoc command :side "left"))))
    (doseq [source [shared unlinked]]
      (is (thrown-with-msg? js/Error #"single reaction arrow" (agent/execute source command))))
    (is (= (get-in shared [:document :schemes])
           (get-in (agent/execute shared (dissoc command :side)) [:document :schemes])))))

(deftest place-a-condition-clear-of-either-side-of-a-curved-reaction
  (let [arrow {:kind :arrow :from [28 60] :to [128 60] :control [78 -80]}
        document (assoc m/blank :nodes {1 {:pos [0 60]} 2 {:pos [154 60]}}
                        :objects {3 arrow 4 {:kind :text :text "Heat" :pos [88 135]}}
                        :schemes {5 [{:id 6 :arrows [3] :reactants [[1]] :products [[2]]}]})
        selection #{[:objects 4]}
        context {:document document :selection selection}
        command {:op "move-reaction-condition" :id 4 :arrow 3 :side "above"}
        above (agent/execute context command)
        below (agent/execute above (assoc command :side "below"))
        step #(get-in % [:document :schemes 5 0])
        [_ top _ bottom] (drawing/bounds document [] [3])]
    (is (= [{:object 4}] (:above (step above))))
    (is (empty? (:above (step below))))
    (is (= [{:object 4}] (:below (step below))))
    (is (< (last (drawing/bounds (:document above) [] [4])) top))
    (is (> (second (drawing/bounds (:document below) [] [4])) bottom))
    (is (= (:nodes document) (get-in below [:document :nodes])))
    (is (= arrow (get-in below [:document :objects 3])))
    (is (= selection (:selection above) (:selection below)))))

(deftest move-a-condition-past-an-existing-caption-on-a-reversed-arrow
  (let [caption {:kind :text :text "Heat" :pos [46 55] :text-anchor "middle"
                 :style {:font-size 9 :color "#21773F"} :runs [{:text "Heat" :face 1}]}
        document (assoc m/blank
                        :nodes {1 {:pos [10 70]} 2 {:pos [90 70]} 3 {:pos [190 105]}}
                        :objects {4 {:kind :arrow :from [24 70] :to [77 70]}
                                  5 {:kind :arrow :from [174 105] :to [108 105]}
                                  6 caption
                                  7 {:kind :text :text "H2O" :pos [141 122] :text-anchor "middle"
                                     :style {:font-size 9}
                                     :runs [{:text "H"} {:text "2" :face 32} {:text "O"}]}}
                        :schemes {10 [{:id 8 :reactants [[1]] :products [[2]] :arrows [4] :above [{:object 6}]}
                                      {:id 9 :reactants [[2]] :products [[3]] :arrows [5] :below [{:object 7}]
                                       :atom-map [[2 3]] :manual-map [[2 3]]}]})
        context {:document document :selection #{[:nodes 2]} :ids {"caption" [:objects 6] "arrow" [:objects 5]}}
        operation {:op "move-reaction-condition" :id "caption" :arrow "arrow" :side "below"}
        {moved :document :keys [selection]} (agent/execute context operation)
        heat (get-in moved [:objects 6])
        water-bottom (last (drawing/bounds moved [] [7]))
        [_ heat-top] (drawing/bounds moved [] [6])]
    (is (= (:selection context) selection))
    (is (= (:nodes document) (:nodes moved)))
    (is (= (dissoc (:objects document) 6) (dissoc (:objects moved) 6)))
    (is (= (dissoc caption :pos) (dissoc heat :pos)))
    (is (every? empty? ((juxt :above :below) (get-in moved [:schemes 10 0]))))
    (is (= [{:object 7} {:object 6}] (get-in moved [:schemes 10 1 :below])))
    (is (= [[2 3]] (get-in moved [:schemes 10 1 :manual-map])))
    (is (< (abs (- heat-top water-bottom (* 0.3 (get-in moved [:style :bond-length])))) 1e-8))
    (is (= moved (:document (agent/execute (assoc context :document moved) operation))))
    (let [standalone (assoc-in context [:document :schemes 10 0 :above] [])
          {linked :document :keys [selection]} (agent/execute standalone operation)]
      (is (= moved linked))
      (is (= (:selection context) selection)))
    (is (thrown-with-msg? js/Error #"condition artwork"
          (agent/execute (update-in context [:document :schemes 10 1 :below] conj {:object 6}) operation)))
    (let [reagent (-> context (assoc-in [:document :nodes 16] {:pos [60 150] :elem :N})
                      (assoc-in [:document :nodes 17] {:pos [73 156] :elem :C})
                      (update :document m/connect 16 17))
          command (-> operation (dissoc :id) (assoc :atom 16))
          changed (:document (agent/execute reagent command))
          turned (:document (agent/execute (assoc reagent :document changed) {:op "rotate" :items "all" :angle 180}))
          [_ top] (drawing/bounds changed [16 17] [])]
      (is (= [{:object 7} {:atoms [16 17]}] (get-in changed [:schemes 10 1 :below])))
      (is (> top water-bottom))
      (is (= #{{:object 7} {:atoms [16 17]}} (set (get-in turned [:schemes 10 1 :above]))))
      (is (= [[2 3]] (get-in turned [:schemes 10 1 :manual-map])))
      (is (thrown-with-msg? js/Error #"condition artwork" (agent/execute reagent (assoc command :atom 2)))))))

(deftest unlink-explicit-reaction-artwork-without-changing-the-selection
  (let [document (assoc m/blank
                        :nodes {1 {:pos [0 60]} 2 {:pos [120 60]} 3 {:pos [240 60]}
                                10 {:pos [50 28] :elem :Na :charge 1}
                                11 {:pos [70 28] :elem :Cl :charge -1}
                                12 {:pos [20 25]}}
                        :objects {4 {:kind :arrow :from [20 60] :to [100 60]}
                                  5 {:kind :arrow :from [140 60] :to [220 60]}
                                  6 {:kind :text :text "Heat" :pos [60 80]}
                                  7 {:kind :text :text "Workup" :pos [170 38]}
                                  13 {:kind :plus :pos [14 46]}}
                        :schemes {16 [{:id 14 :arrows [4] :reactants [[1] [12]] :products [[2]] :pluses [13]
                                       :above [{:atoms [10 11]}] :below [{:object 6}]
                                       :atom-map [[1 2]] :manual-map [[1 2]]}
                                      {:id 15 :arrows [5] :reactants [[2]] :products [[3]]
                                       :above [{:object 7}] :below [{:object 6}]}]})
        selection #{[:objects 5]}
        context {:document document :selection selection :ids {"heat" [:objects 6]}}
        command {:op "unlink-reaction-artwork" :kind "conditions" :items [["objects" "heat"]]}
        caption (agent/execute context command)
        reagent (agent/execute caption (assoc command :kind "reagents" :items [["nodes" 10] ["nodes" 11]]))
        separator (agent/execute reagent (assoc command :kind "pluses" :items [["objects" 13]]))
        after (:document separator)
        manual (-> (editor/create document)
                   (assoc :selection #{[:objects 6]})
                   (editor/unlink-selected-reaction-artwork :conditions)
                   editor/document)]
    (is (= (:schemes manual) (get-in caption [:document :schemes])))
    (is (= (-> (:schemes document)
               (assoc-in [16 0 :above] [])
               (assoc-in [16 0 :below] [])
               (assoc-in [16 0 :pluses] [])
               (assoc-in [16 1 :below] []))
           (:schemes after)))
    (is (= selection (:selection caption) (:selection reagent) (:selection separator)))
    (is (= (dissoc document :schemes) (dissoc after :schemes)))
    (is (= (:document caption)
           (:document (agent/execute (assoc context :selection #{[:objects 6]}) (dissoc command :items)))))
    (doseq [invalid [(assoc command :items [["objects" 4]])
                     (assoc command :kind "reagents" :items [["nodes" 10]])
                     (assoc command :items [["objects" 13]])]]
      (is (thrown-with-msg? js/Error #"complete reagents" (agent/execute context invalid))))
    (is (thrown-with-msg? js/Error #"Unknown reaction artwork kind"
          (agent/execute context (assoc command :kind "arrows"))))))

(deftest transfer-a-reagent-set-with-its-existing-component-assignments
  (let [document (assoc m/blank
                        :nodes {1 {:pos [15 80]} 2 {:pos [100 80]} 3 {:pos [200 80]}
                                4 {:pos [49 55] :elem :Na :charge 1}
                                5 {:pos [75 52] :elem :Cl :charge -1}
                                6 {:pos [152 53] :elem :N}}
                        :objects {7 {:kind :arrow :from [28 80] :to [86 80]}
                                  8 {:kind :arrow :from [114 80] :to [185 80]}
                                  9 {:kind :text :text "Heat" :pos [142 105]}}
                        :schemes {10 [{:id 11 :arrows [7] :reactants [[1]] :products [[2]]
                                       :above [{:atoms [4 5]}]}
                                      {:id 12 :arrows [8] :reactants [[2]] :products [[3]]
                                       :above [{:atoms [6]}] :below [{:object 9}]}]})
        context {:document document :selection #{} :ids {"sodium" [:nodes 4] "chloride" [:nodes 5]}}
        command {:op "move-reaction-condition" :atoms ["sodium" "chloride"] :arrow 8 :side "below"}
        moved (:document (agent/execute context command))
        pos (fn [doc id] (get-in doc [:nodes id :pos]))
        pair-offset #(v/displacement (pos % 4) (pos % 5))]
    (is (= [] (get-in moved [:schemes 10 0 :above])))
    (is (= [{:object 9} {:atoms [4 5]}] (get-in moved [:schemes 10 1 :below])))
    (is (not= (pos document 4) (pos moved 4)))
    (is (< (v/distance (pair-offset document) (pair-offset moved)) 1e-8))
    (is (= (:objects document) (:objects moved)))
    (is (= (select-keys (:nodes document) [1 2 3 6]) (select-keys (:nodes moved) [1 2 3 6])))
    (is (= moved (:document (agent/execute context (-> command (dissoc :atoms) (assoc :atom "chloride"))))))
    (doseq [atoms [[4] [4 5 2] [4 5 6]]]
      (is (thrown-with-msg? js/Error #"condition artwork" (agent/execute context (assoc command :atoms atoms)))))))

(deftest copy-a-condition-row-with-its-grouped-reagent
  (let [document (assoc m/blank
                        :nodes {1 {:pos [20 80]} 2 {:pos [120 80]} 3 {:pos [250 80]}
                                4 {:pos [48 48] :elem :Na :charge 1}
                                5 {:pos [74 47] :elem :Cl :charge -1}}
                        :objects {6 {:kind :arrow :from [35 80] :to [105 80]}
                                  7 {:kind :arrow :from [138 80] :to [232 80]}
                                  8 {:kind :text :text "Salt" :pos [45 34]}
                                  9 {:kind :text :text "Heat" :pos [170 98]}}
                        :schemes {10 [{:id 11 :arrows [6] :reactants [[1]] :products [[2]]
                                       :above [{:object 8} {:atoms [4 5]}]}
                                      {:id 12 :arrows [7] :reactants [[2]] :products [[3]]
                                       :below [{:object 9}] :manual-map [[2 3]]}]})
        [document selection] (m/group-items document #{[:objects 8] [:nodes 4] [:nodes 5]})
        context {:document document :selection selection :ids {"salt" [:objects 8] "chloride" [:nodes 5]}}
        command {:op "copy-reaction-conditions" :captions ["salt"] :atoms [4 "chloride"] :arrow 7 :side "below"}
        {copied :document} (agent/execute context command)
        [source destination] (get-in copied [:schemes 10])
        [_ caption reagent] (:below destination)
        atoms (:atoms reagent)
        text-id (:object caption)
        items (into #{[:objects text-id]} (map #(vector :nodes %)) atoms)
        displacement (mapv #(v/displacement (get-in document [:nodes %1 :pos]) (get-in copied [:nodes %2 :pos])) [4 5] atoms)
        text-offset (v/displacement (get-in document [:objects 8 :pos]) (get-in copied [:objects text-id :pos]))]
    (is (= (get-in document [:schemes 10 0]) source))
    (is (= (:objects document) (select-keys (:objects copied) (keys (:objects document)))))
    (is (= (:nodes document) (select-keys (:nodes copied) (keys (:nodes document)))))
    (is (= [{:object 9} caption reagent] (:below destination)))
    (is (= [[2 3]] (:manual-map destination)))
    (is (= [:Na :Cl] (mapv #(get-in copied [:nodes % :elem]) atoms)))
    (is (= "Salt" (get-in copied [:objects text-id :text])))
    (is (> (second text-offset) 60))
    (is (every? #(< (v/distance % text-offset) 1e-8) displacement))
    (is (= items (m/expand-selection copied #{[:objects text-id]})))
    (is (thrown-with-msg? js/Error #"one condition row"
          (agent/execute context (update command :captions conj 9))))
    (is (thrown-with-msg? js/Error #"one condition row"
          (agent/execute context (assoc command :atoms [4]))))))

(deftest author-disconnected-reaction-roles-by-atom-reference
  (let [document (-> (assoc m/blank
                            :nodes {1 {:pos [15 80]} 2 {:pos [29 80]}
                                    3 {:pos [46 80] :elem :Na :charge 1}
                                    4 {:pos [96 80]}
                                    5 {:pos [60 65] :elem :K :charge 1}
                                    6 {:pos [75 65] :elem :Br :charge -1}}
                            :objects {7 {:kind :arrow :from [57 80] :to [85 80]}})
                     (m/connect 1 2))
        context {:document document :selection #{} :ids {"sodium" [:nodes 3] "bromide" [:nodes 6]}}
        step {:arrows [7] :reactants [[1 "sodium"]] :products [4] :manual-map [[2 4]]
              :above [["nodes" [5 "bromide"]]]}
        command {:op "reaction" :id "route" :steps [step]}
        {result :document :keys [ids]} (agent/execute context command)
        authored (get-in result (conj (ids "route") 0))]
    (is (= [[1 2 3]] (:reactants authored)))
    (is (= [[4]] (:products authored)))
    (is (= [[2 4]] (:manual-map authored)))
    (is (= [{:atoms [5 6]}] (:above authored)))
    (is (= (:nodes document) (:nodes result)))
    (is (thrown-with-msg? js/Error #"needs at least one atom"
                          (agent/execute context (assoc command :steps [(assoc step :reactants [[]])]))))))

(deftest prepend-a-mapped-precursor-and-bind-the-step-artwork
  (let [step {:id 8 :reactants [[1 2]] :products [[3 4]] :arrows [7]
              :atom-map [[1 3]] :manual-map [[1 3]] :above [{:object 10}]}
        document (assoc m/blank
                        :nodes {1 {:pos [60 90]} 2 {:pos [74 90]}
                                3 {:pos [150 90]} 4 {:pos [164 90]}}
                        :bonds {5 {:nodes #{1 2}} 6 {:nodes #{3 4}}}
                        :objects {7 {:kind :arrow :from [84 90] :to [140 90]}
                                  10 {:kind :text :text "Heat" :pos [110 74]}}
                        :schemes {9 [step]})
        context {:document document :selection #{[:objects 7]}}
        operation {:op "extend-reaction" :side "precursor" :id "route" :arrow "first"
                   :atoms ["a" "b"] :bonds ["bond"]}
        {result :document :keys [ids selection]} (agent/execute context operation)
        [a b] (mapv (comp second ids) ["a" "b"])
        [incoming previous] (get-in result [:schemes 9])
        {:keys [from to]} (get-in result (ids "first"))]
    (is (= [:schemes 9] (ids "route")))
    (is (= [a b] (first (:reactants incoming))))
    (is (= [[1 2]] (:products incoming) (:reactants previous)))
    (is (= [[a 1] [b 2]] (:auto-map incoming) (:atom-map incoming)))
    (is (= step (select-keys previous (keys step))))
    (is (= #{[:nodes a] [:nodes b] (ids "bond")} selection))
    (is (< (first from) (first to) 60))
    (is (thrown-with-msg? js/Error #"clear position"
          (agent/execute context (assoc operation :at [157 90]))))
    (let [angled (assoc operation :at [0 66])
          direction (fn [command]
                      (let [{:keys [document ids]} (agent/execute context command)
                            {:keys [from to]} (get-in document (ids "first"))]
                        (v/angle (v/displacement from to))))]
      (is (< (abs (- (direction angled) (v/angle [67 24]))) 1e-8))
      (is (< (abs (+ 15 (direction (assoc angled :snap-angle true)))) 1e-8))
      (is (thrown-with-msg? js/Error #"snap-angle must be true or false"
            (agent/execute context (assoc angled :snap-angle 15)))))))

(deftest command-comparison-frames-follow-edits-and-reaction-metadata
  (let [before (-> ethanol
                   (assoc-in [:objects 10] {:kind :text :text "Unrelated caption" :pos [700 700]})
                   (assoc-in [:schemes 12] [{:id 11 :reactants [[1 2 3]]}]))
        after (assoc-in before [:schemes 12 0 :manual-map] [[1 3]])
        frames (preview/frames before after #{})
        distant (assoc-in after [:nodes 1 :pos] [600 70])
        moved (preview/frames after distant #{})]
    (is (= 1 (:changed-steps frames)))
    (is (= (drawing/bounds before) (:whole frames)))
    (is (= (drawing/bounds before [1 2 3] []) (:focus frames)))
    (is (= (:focus frames) (:focus (preview/frames after before #{}))))
    (is (= frames (preview/frames (dissoc before :schemes) after #{})))
    (is (= frames (preview/frames after (dissoc before :schemes) #{})))
    (is (<= 600 (nth (:focus moved) 2) 699))
    (is (not (agent/ready? (assoc (editor/create before) :nudge {:preview after}))))
    (is (not (agent/ready? (assoc (editor/create before) :reaction-edit {:layout-preview after}))))))

(deftest a-caption-only-command-preview-includes-its-step
  (let [before (assoc ethanol
                      :objects {10 {:kind :text :text "Heat" :pos [64 75]}
                                11 {:kind :arrow :from [25 90] :to [110 90]}
                                12 {:kind :text :text "Unrelated" :pos [700 700]}}
                      :schemes {13 [{:id 14 :arrows [11] :reactants [[1 2 3]] :above [{:object 10}]}]})
        after (assoc-in before [:objects 10 :text] "Dry heat")
        frames (preview/frames before after #{})]
    (is (= 0 (:changed-steps frames)))
    (is (= (drawing/bounds after [1 2 3] [10 11]) (:focus frames)))
    (is (= (:focus frames) (:focus (preview/frames after before #{}))))
    (is (< (nth (:focus frames) 2) (nth (:whole frames) 2)))))

(deftest command-previews-describe-reaction-assignment-changes
  (let [before (assoc ethanol
                      :objects {10 {:kind :text :text "  Dry\nheat  "}
                                11 {:kind :arrow :from [25 90] :to [110 90]}}
                      :schemes {13 [{:id 14 :arrows [11] :above [{:object 10} {:atoms [1 2]}]
                                     :pluses [12] :atom-map [[1 3]] :manual-map [[1 3]]}]
                                17 [{:id 18}]})
        after (assoc-in before [:schemes 13 0]
                        {:id 14 :arrows [11] :below [{:object 10}] :atom-map [[2 3]] :auto-map [[2 3]]})
        detached (update after :schemes dissoc 13)]
    (is (empty? (preview/reaction-changes before before)))
    (is (= ["Scheme 1 · Step 1 · Moved “Dry heat” from above to below the arrow"
            "Scheme 1 · Step 1 · Unlinked 1 reagent from above the arrow"
            "Scheme 1 · Step 1 · Unlinked 1 plus sign"
            "Scheme 1 · Step 1 · Unlinked 1 mapped atom pair"
            "Scheme 1 · Step 1 · Linked 1 mapped atom pair"]
           (preview/reaction-changes before after)))
    (is (= ["Scheme 1 · Step 1 · Unlinked “Dry heat” from below the arrow"
            "Scheme 1 · Step 1 · Unlinked 1 arrow"
            "Scheme 1 · Step 1 · Unlinked 1 mapped atom pair"
            "Scheme 1 · Step 1 · Removed reaction step"]
           (preview/reaction-changes after detached)))))

(deftest document-style-can-switch-from-point-to-percentage-spacing
  (let [base (assoc-in ethanol [:style :bond-spacing-abs] 5.5)
        style-with (fn [properties]
                     (get-in (agent/execute {:document base :selection #{}}
                                           {:op "style" :scope "document" :properties properties}) [:document :style]))]
    (is (= (assoc (:style base) :line-width 1.25) (style-with {:line-width 1.25})))
    (is (= (assoc (dissoc (:style base) :bond-spacing-abs) :bond-spacing 0.13)
           (style-with {:bond-spacing 0.13})))
    (is (= (dissoc (:style base) :bond-spacing-abs) (style-with {:bond-spacing-abs nil})))
    (is (= (assoc (:style base) :bond-spacing 0.13 :bond-spacing-abs 3)
           (style-with {:bond-spacing 0.13 :bond-spacing-abs 3})))))

(def ammonium
  [{:op "add-atom" :id "nitrogen" :pos [60 60] :properties {:label "15NH3+"}}
   {:op "add-atom" :id "carbon" :pos [86 75]}
   {:op "add-bond" :id "bond" :ends ["nitrogen" "carbon"]}
   {:op "caption" :id "caption" :pos [45 110] :text "Isotope example" :style {:font-size 9} :text-anchor "middle"}
   {:op "arrow" :id "arrow" :from [120 60] :to [170 60] :arrow-type "equilibrium"}
   {:op "select" :items [["nodes" "nitrogen"] ["nodes" "carbon"]]}])

(deftest snapshots-identify-stale-documents-and-selections
  (let [snapshot (agent/inspect ethanol #{[:nodes 1]})]
    (is (= (:revision snapshot) (:revision (agent/parse (agent/json snapshot)))))
    (is (= "O" (get-in (agent/parse (agent/json snapshot)) [:nodes 2 :elem])))
    (is (= [[:nodes 1]] (:selection snapshot)))
    (is (= (:revision snapshot) (agent/revision (into {} (reverse ethanol)) #{[:nodes 1]})))
    (is (not= (:revision snapshot) (agent/revision ethanol #{}))))
  (is (not= (agent/revision ethanol #{}) (agent/revision (assoc ethanol :opaque-source {:value 2}) #{})))
  (let [item [:objects 6]
        document (-> ethanol
                     (assoc-in item {:kind :text :pos [0 30] :text "Singleton"})
                     (assoc-in [:groups 7] #{item}))
        state (editor/select-item (editor/create document) item)
        plain #{item}
        picked (:selection state)]
    (is (= plain picked))
    (is (not= (agent/selection-context document plain) (agent/selection-context document picked)))
    (is (not= (agent/revision document plain) (agent/revision document picked)))
    (is (thrown-with-msg? js/Error #"The drawing or selection changed after preview"
                          (agent/apply-result state (agent/revision document plain)
                                              {:document document :selection plain})))))

(deftest construction-preview-and-one-undo-boundary
  (async done
    (let [base m/blank state (editor/create base) request (plan base #{} ammonium)]
      (-> (agent/apply-plan base #{} request)
          (.then (fn [{:keys [document selection ids] :as result}]
                   (is (= base (editor/document state)) "Preparing a plan must not mutate the editor")
                   (is (= 2 (count (:nodes document))))
                   (is (= 2 (count (:objects document))))
                   (is (= (set (keys ids)) #{"nitrogen" "carbon" "bond" "caption" "arrow"}))
                   (is (= document (svg/read (svg/write document))))
                   (is (= "middle" (get-in document [:objects (second (ids "caption")) :text-anchor])))
                   (is (= :half-left (get-in document [:objects (second (ids "arrow")) :tail])))
                   (let [applied (agent/apply-result state (:base request) result)]
                     (is (= 1 (count (get-in applied [:history :past]))))
                     (is (= selection (:selection applied)))
                     (is (= base (editor/document (editor/undo applied))))
                     (is (= document (editor/document (editor/redo (editor/undo applied))))))
                   (chemistry/write-smiles document)))
          (.then (fn [smiles] (is (= "C[15NH3+]" smiles)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest setting-charge-on-a-formula-respects-explicit-agent-hydrogen-counts
  (let [source (assoc-in ethanol [:nodes 3 :hydrogen-count] 1)
        context {:document source}
        set-atom (fn [context properties] (agent/execute context {:op "set-atom" :id 3 :properties properties}))
        negative (set-atom context {:charge -1})
        relative (agent/execute context {:op "adjust-charge" :id 3 :delta -1})
        properties (fn [result] ((juxt :charge :hydrogen-count) (get-in result [:document :nodes 3])))]
    (is (= [-1 0] (properties relative) (properties negative)))
    (is (= [nil 1] (properties (set-atom negative {:charge nil}))))
    (is (= [-1 1] (properties (set-atom context {:charge -1 :hydrogen-count 1}))))))

(deftest shared-isotope-edits-preserve-other-atom-and-label-properties
  (let [source (-> ethanol
                   (assoc-in [:nodes 3 :valence] 2)
                   (assoc-in [:nodes 3 :mass-difference] 1)
                   (assoc-in [:nodes 3 :style] {:color "#315F58"})
                   (assoc-in [:nodes 20] {:pos [80 52] :elem :O :isotope 17 :hydrogen-count 2 :atom-map 6}))
        selected #{[:nodes 3] [:nodes 20]}
        context {:document source :selection selected}
        edit #(agent/execute context {:op "set-atom-labels" :properties %})
        changes {:isotope 18 :style {:font-size 12} :label-face 2 :label-alignment "above"}
        result (:document (edit changes))
        cleared (:document (edit {:isotope nil}))]
    (is (= [18 18] (mapv #(get-in result [:nodes % :isotope]) [3 20])))
    (is (= [:above :above] (mapv #(get-in result [:nodes % :label-alignment]) [3 20])))
    (is (= {:font-size 12 :color "#315F58"} (get-in result [:nodes 3 :style])))
    (is (= 2 (get-in result [:nodes 3 :valence])))
    (is (= {:hydrogen-count 2 :atom-map 6} (select-keys (get-in result [:nodes 20]) [:hydrogen-count :atom-map])))
    (is (= (get-in source [:nodes 1]) (get-in result [:nodes 1])))
    (is (= (:bonds source) (:bonds result)))
    (is (nil? (get-in cleared [:nodes 3 :mass-difference])))
    (is (nil? (get-in cleared [:nodes 20 :isotope])))
    (is (thrown-with-msg? js/Error #"Select atoms of one element"
          (agent/execute (update context :selection conj [:nodes 1]) {:op "set-atom-labels" :properties changes})))))

(deftest shared-formula-edits-infer-hydrogens-at-each-site
  (let [source (-> ethanol
                   (assoc-in [:nodes 3 :hydrogen-count] 1)
                   (assoc-in [:nodes 20] {:pos [80 52] :elem :O :isotope 18 :hydrogen-count 2}))
        context {:document source :selection #{[:nodes 3] [:nodes 20]}}
        edit (fn [context properties] (agent/execute context {:op "set-atom-labels" :properties properties}))
        properties (fn [result keys] (mapv #(mapv (get-in result [:document :nodes %]) keys) [3 20]))
        negative (edit context {:charge -1})
        radicals (edit context {:radical 2})]
    (is (= [[-1 0 nil] [-1 1 18]] (properties negative [:charge :hydrogen-count :isotope])))
    (is (= [[2 0 nil] [2 1 18]] (properties radicals [:radical :hydrogen-count :isotope])))
    (is (= [[nil] [nil]] (properties (edit negative {:hydrogen-count nil}) [:hydrogen-count])))
    (is (= [[nil 1] [nil 2]] (properties (edit negative {:charge 0}) [:charge :hydrogen-count])))
    (is (= (:bonds source) (get-in negative [:document :bonds])))
    (is (thrown-with-msg? js/Error #"radical state needs room" (edit negative {:radical 2})))))

(deftest reflect-branch-matches-the-pointer-and-the-native-resaves
  (async done
    (let [input "test/fixtures/transfer/"
          name "reflected-stereochemical-branch"
          read-xml #(cdxml/read (fs/readFileSync (str % ".cdxml") "utf8"))
          before (read-xml (str input "before-reflecting-stereochemical-branch"))
          expected (read-xml (str input name))
          native (read-xml (str "test/fixtures/native/" name))
          binary (-> (fs/readFileSync (str "test/fixtures/native/" name ".cdx")) cdx/read chemdraw/read)
          [bond attachment] (first (sort-by key (:bonds before)))
          [root fixed] (m/ends attachment)
          command {:op "reflect-branch" :bond bond :fixed fixed}
          pos #(get-in %1 [:nodes %2 :pos])]
      (-> (agent/apply-plan before #{} (plan before #{} [command]))
          (.then (fn [{edited :document}]
                   (is (= (pos before root) (pos edited root)))
                   (is (= (pos before fixed) (pos edited fixed)))
                   (is (= :hash (get-in edited [:bonds bond :display])))
                   (doseq [[document tolerance] [[edited 1e-8] [native 0.004] [binary 0.004]]
                           id (keys (:nodes expected))]
                     (is (< (v/distance (pos expected id) (pos document id)) tolerance)))
                   (js/Promise.all (into-array (map chemistry/write-smiles [before edited native binary])))))
          (.then (fn [values]
                   (is (= (repeat 4 "O[C@@H](/C=C/Br)[C@H](F)Cl") (seq values)))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest ecdysteroid-branch-and-charge-work-in-one-atomic-plan
  (async done
    (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/standalone-ecdysteroid.cdxml" "utf8"))
          commands (agent/parse (fs/readFileSync "test/fixtures/plans/ecdysteroid-tail-edit.json" "utf8"))
          selection #{[:nodes 64]}
          state (assoc (editor/create document) :selection selection)
          request (plan document selection commands)
          position #(get-in %1 [:nodes %2 :pos])
          manually-edited (-> state (editor/begin-atom-edit (position document 64))
                              (editor/change-atom-field :hydrogens "1") editor/apply-atom-edit
                              (editor/begin-branch-edit 59) (editor/step-branch-angle -30) editor/place-branch
                              (editor/adjust-charge -1) editor/document)]
      (-> (agent/apply-plan document selection request)
          (.then (fn [{edited :document :as result}]
                   (is (= manually-edited edited))
                   (is (= selection (:selection result)))
                   (is (= [-1 0] ((juxt :charge :hydrogen-count) (get-in edited [:nodes 64]))))
                   (is (= #{58 60 62 64 66 68}
                          (into #{} (filter #(not= (position document %) (position edited %))) (keys (:nodes document)))))
                   (is (= (:bonds document) (:bonds edited)))
                   (doseq [bond (vals (:bonds document)) :let [[a b] (m/ends bond)]]
                     (is (< (abs (- (v/distance (position document a) (position document b))
                                    (v/distance (position edited a) (position edited b)))) 1e-8)))
                   (let [applied (agent/apply-result state (:base request) result)]
                     (is (= 1 (count (get-in applied [:history :past]))))
                     (is (= document (editor/document (editor/undo applied)))))
                   (chemistry/write-smiles edited)))
          (.then (fn [smiles]
                   (is (= "CC(C)([O-])CC[C@@H](O)[C@](C)(O)[C@H]1CC[C@@]2(O)C3=CC(=O)[C@@H]4C[C@@H](O)[C@@H](O)C[C@]4(C)[C@H]3CC[C@]12C" smiles))
                   (agent/apply-plan document selection
                                     (plan document selection [(first commands) (assoc (second commands) :angle 180)]))))
          (.then (fn [_] (is false "The requested branch rotation should fail at the stereocentre") (done)))
          (.catch (fn [error]
                    (is (re-find #"^Command 2: The rotation would cross a stereochemical limit" (.-message error)))
                    (is (= document (editor/document state)))
                    (done)))))))

(deftest invalid-or-stale-plans-leave-the-original-alone
  (async done
    (let [invalid (conj (vec (take 1 ammonium)) {:op "add-bond" :ends ["nitrogen" "missing"]} {:op "select" :items "all"})
          requests [(assoc (plan ethanol #{} []) :base (agent/revision ethanol #{[:nodes 1]}))
                    (plan ethanol #{} invalid)
                    (plan ethanol #{} [{:op "translate" :delta [3 4]}])
                    (plan ethanol #{} [{:op "set-atom" :id 1 :properties {:charge 1.5}}])
                    (plan ethanol #{} [{:op "adjust-charge" :id 3 :delta 2}])
                    (plan ethanol #{} [{:op "rotate-branch" :bond 4 :fixed 3 :angle 30}])
                    (plan ethanol #{} [{:op "add-atom" :pos [1 js/NaN]}])
                    (plan ethanol #{} [{:op "set-bond" :id 4 :properties {:display "unknown"}}])
                    (plan ethanol #{} [{:op "select" :item "all"}])
                    (plan ethanol #{} [{:op "chain" :atom 3 :bonds 0}])
                    (plan ethanol #{} [{:op "chain" :atom 3 :bonds 129}])
                    (plan ethanol #{} [{:op "chain" :atom 3 :bonds 1.5}])
                    (plan ethanol #{} [{:op "chain" :atom 3 :at [0 0] :bonds 2}])
                    (plan ethanol #{} [{:op "chain" :at [0 js/NaN] :bonds 2}])
                    (plan ethanol #{} [{:op "chain" :atom 3 :bonds 2 :flip "yes"}])
                    (plan ethanol #{} [{:op "ring" :at [0 0] :size 2}])
                    (plan ethanol #{} [{:op "ring" :at [0 0] :size (inc construction/max-ring-size)}])
                    (plan ethanol #{} [{:op "ring" :at [0 0] :size 4.5}])
                    (plan ethanol #{} [{:op "ring" :at [0 0] :atom 1}])
                    (plan ethanol #{} [{:op "ring" :at [0 0] :attach-to 1}])
                    (plan ethanol #{} [{:op "ring" :atom 1 :attachment "link"}])
                    (plan ethanol #{} [{:op "ring" :bond 4 :angle 30}])
                    (plan ethanol #{} [{:op "ring" :at [0 0] :side "left"}])
                    (plan ethanol #{} [{:op "ring" :at [0 0] :alternating "yes"}])
                    (plan ethanol #{} [{:op "ring" :at [0 0] :atoms ["a"]}])
                    (plan ethanol #{} [{:op "ring" :atom 999}])
                    (plan ethanol #{} [{:op "template" :name "missing" :at [0 0]}])
                    (plan ethanol #{} [{:op "template" :name "norbornane" :at [0 0] :angle js/Infinity}])
                    (plan ethanol #{} [{:op "template" :name "norbornane" :at [0 0] :atom 1}])
                    (plan ethanol #{} [{:op "template" :name "norbornane" :atom 1 :anchor 999}])
                    (plan ethanol #{} [{:op "template" :name "decalin" :bond 4 :angle 30}])
                    (plan ethanol #{} [{:op "template" :name "decalin" :atom 1 :side "right"}])
                    (plan ethanol #{} [{:op "insert" :text "CCO" :atoms ["incomplete"]}])
                    (plan ethanol #{} [{:op "caption" :text "Label" :pos [0 0] :text-anchor "left"}])
                    (plan ethanol #{} [{:op "set-bond" :id 4 :properties {:display2 "bold"}}])
                    (plan ethanol #{} [{:op "set-bond" :id 4 :properties {:display2 false}}])
                    (plan ethanol #{} [{:op "set-bond" :id 4 :properties {:z-order 32768}}])
                    (plan ethanol #{} [{:op "arrow" :from [0 0] :bend [10 0] :to [20 0]}])
                    (plan ethanol #{} [{:op "arrow" :from [0 0] :bend [10 10] :to [20 0] :control [10 20]}])
                    (plan ethanol #{} [{:op "arrow" :arrow-type "equilibrium" :from [0 0] :to [12 0] :equilibrium-ratio 0}])
                    (plan ethanol #{} [{:op "arrow" :from [50 50] :to [90 50]} {:op "infer-reaction" :items "all"}])
                    (plan ethanol #{} [{:op "style" :scope "document" :properties {:bond-spacing-abs -1}}])]]
      (-> (js/Promise.all
           (clj->js (map-indexed
                     (fn [index request]
                       (-> (agent/apply-plan ethanol #{} request)
                           (.then (fn [_] (is false "Invalid plan was accepted")))
                           (.catch (fn [error]
                                     (is (seq (.-message error)))
                                     (when (= index 1) (is (re-find #"^Command 2: Missing|^Command 2: Unknown" (.-message error)))))))) requests)))
          (.then (fn [_] (is (= 3 (count (:nodes ethanol)))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest invert-one-member-of-an-enhanced-stereo-group
  (async done
    (let [commands [{:op "insert" :text "F[C@H](Cl)[C@H](Br)O" :atoms [nil "left" nil "right" nil nil]}
                    {:op "stereo-group" :group "or14" :items [["nodes" "left"] ["nodes" "right"]]}
                    {:op "invert-stereocentre" :id "left"}]]
      (-> (agent/apply-plan m/blank #{} (plan m/blank #{} commands))
          (.then (fn [{:keys [document ids]}]
                   (is (= {[:or 14] #{(second (ids "left")) (second (ids "right"))}} (m/stereo-groups document)))
                   (js/Promise.all #js [(chemistry/write-smiles document)
                                        (chemistry/canonical-smiles "F[C@@H](Cl)[C@H](Br)O |o1:1,3|")])))
          (.then (fn [smiles] (is (apply = (array-seq smiles))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest invert-selected-tetrahedra-in-one-command
  (async done
    (let [commands [{:op "insert" :text "F[C@H](Cl)[C@H](Br)[C@H](O)/C=C/F"
                     :atoms [nil "left" nil "middle" nil "right" nil nil nil nil]}
                    {:op "stereo-group" :group "or14" :items [["nodes" "left"] ["nodes" "right"]]}]]
      (-> (agent/apply-plan m/blank #{} (plan m/blank #{} commands))
          (.then (fn [{:keys [document ids] :as context}]
                   (let [selection #{(ids "left") (ids "middle")}
                         request {:op "invert-stereocentres" :items [["nodes" "left"] ["nodes" "middle"]]}]
                     (is (= (set (map second selection)) (m/inversion-targets document selection)))
                     (-> (agent/execute context request)
                         (.then (fn [{updated :document}]
                                  (is (= (into {} (map (fn [[id node]] [id (:pos node)])) (:nodes document))
                                         (into {} (map (fn [[id node]] [id (:pos node)])) (:nodes updated))))
                                  (is (= (m/stereo-groups document) (m/stereo-groups updated)))
                                  (is (= (m/stereocentre-bonds document (second (ids "right")))
                                         (m/stereocentre-bonds updated (second (ids "right")))))
                                  (js/Promise.all #js [(chemistry/write-smiles updated)
                                                       (chemistry/canonical-smiles
                                                        "F[C@@H](Cl)[C@@H](Br)[C@H](O)/C=C/F |o1:1,5|")])))))))
          (.then (fn [smiles] (is (apply = (array-seq smiles))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest inversion-rejects-a-wedge-on-an-achiral-atom
  (async done
    (let [commands [{:op "insert" :text "CC" :atoms ["carbon" nil] :bonds ["bond"]}
                    {:op "set-bond" :id "bond" :properties {:display "wedge"}}
                    {:op "invert-stereocentre" :id "carbon"}]]
      (-> (agent/apply-plan m/blank #{} (plan m/blank #{} commands))
          (.then (fn [_] (is false "Inverted an unassigned centre") (done)))
          (.catch (fn [error] (is (re-find #"^Command 3: .*no assigned tetrahedral configuration" (.-message error))) (done)))))))

(deftest unknown-stereocentre-leaves-the-other-relative-centre-assigned
  (async done
    (let [commands [{:op "insert" :text "F[C@H](Cl)[C@H](Br)O" :atoms [nil "left" nil "right" nil nil]}
                    {:op "stereo-group" :group "or14" :items [["nodes" "left"] ["nodes" "right"]]}]]
      (-> (agent/apply-plan m/blank #{} (plan m/blank #{} commands))
          (.then (fn [{:keys [document selection ids]}]
                   (let [center (second (ids "left"))
                         [id wedge] (first (m/stereocentre-bonds document center))
                         reversed (m/edit-bond document id {:ends (vec (reverse (m/ends wedge)))
                                                           :display (m/opposite-wedge-end (:display wedge))})]
                     (-> (agent/apply-plan reversed selection
                                           (plan reversed selection [{:op "mark-stereo-unknown" :id center}]))
                         (.then (fn [{:keys [document]}]
                                  (let [mol (molfile/write document)
                                        reopened (molfile/read mol)]
                                    (is (= {[:or 14] #{(second (ids "right"))}} (m/stereo-groups document)))
                                    (is (= :wavy (get-in document [:bonds id :display])))
                                    (is (= center (first (m/ends (get-in document [:bonds id])))))
                                    (is (str/includes? mol " CFG=2"))
                                    (is (= 1 (count (filter #(= :wavy (:display %)) (vals (:bonds reopened))))))
                                    (js/Promise.all #js [(chemistry/write-smiles document)
                                                         (chemistry/write-smiles reopened)
                                                         (chemistry/canonical-smiles "FC(Cl)[C@H](Br)O |o1:3|")]))))))))
          (.then (fn [smiles] (is (apply = (array-seq smiles))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest assigning-one-relative-group-to-two-stereocentres
  (async done
    (let [commands [{:op "insert" :text "F[C@H](Cl)[C@H](Br)O" :atoms [nil "left" nil "right" nil nil]}
                    {:op "stereo-group" :group "or14" :items [["nodes" "left"] ["nodes" "right"]]}]]
      (-> (agent/apply-plan m/blank #{} (plan m/blank #{} commands))
          (.then (fn [{:keys [document ids]}]
                   (is (= {[:or 14] #{(second (ids "left")) (second (ids "right"))}} (m/stereo-groups document)))
                   (js/Promise.all #js [(chemistry/write-smiles document)
                                        (chemistry/canonical-smiles "F[C@H](Cl)[C@H](Br)O |o1:1,3|")])))
          (.then (fn [smiles] (is (apply = (array-seq smiles))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest a-wedge-alone-does-not-make-an-atom-stereogenic
  (async done
    (let [commands [{:op "insert" :text "CC" :atoms ["carbon" nil] :bonds ["bond"]}
                    {:op "set-bond" :id "bond" :properties {:display "wedge"}}
                    {:op "stereo-group" :group "abs" :items [["nodes" "carbon"]]}]]
      (-> (agent/apply-plan m/blank #{} (plan m/blank #{} commands))
          (.then (fn [_] (is false "Accepted an enhanced stereo group on ethane") (done)))
          (.catch (fn [error] (is (re-find #"^Command 3: .*assigned stereochemistry" (.-message error))) (done)))))))

(deftest flip-alkene-command-requires-assigned-geometry
  (async done
    (let [run (fn [document bond fixed selection]
                (agent/apply-plan document selection
                                  (plan document selection [(cond-> {:op "flip-alkene" :bond bond}
                                                              fixed (assoc :fixed fixed))])))
          source (cdxml/read (fs/readFileSync "test/fixtures/native/flipped-alkene.cdxml" "utf8"))
          bond-stereo (fn [tree]
                        (some #(when (and (= 0x8005 (:tag %)) (= 3 (:id %))) (get-in % [:properties 0x60a]))
                              (source/objects tree)))
          selection #{[:nodes 6]}]
      (is (= [3] (bond-stereo (chemdraw/write source))))
      (-> (run source 3 2 selection)
          (.then (fn [{:keys [document] selected :selection}]
                   (is (= selection selected))
                   (is (= (get-in source [:nodes 6]) (get-in document [:nodes 6])))
                   (is (nil? (bond-stereo (cdx/read (chemdraw/write-binary document)))))
                   (is (nil? (bond-stereo (chemdraw/write (cdxml/read (cdxml/write document))))))
                   (chemistry/write-smiles document)))
          (.then (fn [smiles]
                   (is (= "O[C@H](Cl)/C=C/F" smiles))
                   (chemistry/read-smiles "CC(C)=CC")))
          (.then (fn [document]
                   (let [bond (first (for [[id bond] (:bonds document) :when (= 2 (:order bond))] id))]
                     (-> (run document bond nil #{})
                         (.then (fn [_] (is false "Accepted an alkene without E/Z geometry")))
                         (.catch (fn [error] (is (re-find #"no assigned alkene geometry" (.-message error)))))))))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest attach-a-fused-template-by-atom-and-alias-the-new-bond
  (async done
    (let [request (plan m/blank #{} [{:op "chain" :at [48 60] :bonds 1 :id "ethyl"}
                                     {:op "template" :name "decalin" :atom "ethyl" :anchor 3 :angle 0
                                      :attachment "attachment"}])]
      (-> (agent/apply-plan m/blank #{} request)
          (.then (fn [{:keys [document ids selection]}]
                   (let [id (second (ids "attachment")) target (second (ids "ethyl"))
                         [from to] (m/ends (get-in document [:bonds id]))]
                     (is (= target from))
                     (is (= 4 (count (m/neighbours document to))))
                     (is (contains? selection [:bonds id]))
                     (is (= 12 (count (:nodes document))))
                     (is (= 13 (count (:bonds document))))
                     (is (= 1 (count (m/components document)))))
                   (js/Promise.all #js [(chemistry/canonical-smiles "CCC12CCCCC1CCCC2")
                                        (chemistry/write-smiles document)
                                        (chemistry/write-smiles (cdxml/read (cdxml/write document)))])))
          (.then (fn [smiles] (is (apply = (array-seq smiles))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest template-attachment-chooses-an-angle-clear-of-foreground-artwork
  (let [base (-> (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14.4 0] :elem :O}})
                 (m/connect 1 2))
        operation {:op "template" :name "oxane-chair" :atom 2 :anchor 1 :attachment "link"}
        run (fn [document command] (agent/execute {:document document :selection #{} :ids {}} command))
        link (fn [{:keys [document ids]}]
               (mapv #(get-in document [:nodes % :pos]) (m/ends (get-in document (ids "link")))))
        [from to :as usual] (link (run base operation))
        centre (v/scale (v/translate from to) 0.5)
        panel (assoc (shapes/from-corners :rectangle (v/translate centre [-1.5 -1.5])
                                          (v/translate centre [1.5 1.5])) :filled? true)
        blocked (assoc-in base [:objects 4] panel)
        angle (v/angle (v/displacement from to))
        aimed (assoc operation :angle angle :allow-overlap false)
        alternate (run blocked operation)]
    (is (< 2 (v/distance to (second (link alternate)))))
    (is (= (:objects blocked) (get-in alternate [:document :objects])))
    (try
      (run blocked aimed)
      (is false "The aimed link crosses the panel")
      (catch :default error
        (is (= #{4} (get-in (ex-data error) [:ring-collision :overlapping-artwork])))
        (is (= 7 (count (get-in (ex-data error) [:ring-collision :template-edges]))))))
    (is (< (v/distance to (second (link (run blocked (assoc aimed :allow-overlap true))))) 1e-8))
    (is (= usual (link (run (assoc-in blocked [:objects 4 :layer] -1) operation))))))

(deftest crowded-template-attachment-matches-the-canvas-and-native-saves
  (async done
    (let [authored (cdxml/read (fs/readFileSync "test/fixtures/transfer/three-chair-attachment.cdxml" "utf8"))
          binary (-> (fs/readFileSync "test/fixtures/native/three-chair-attachment-resaved.cdx") cdx/read chemdraw/read)
          xml (cdxml/read (fs/readFileSync "test/fixtures/native/three-chair-attachment-resaved.cdxml" "utf8"))
          attachment-atoms (range 41 47)
          removed (mapv #(vector :nodes %) attachment-atoms)
          bonds #(update-vals (:bonds %) (fn [bond] [(m/ends bond) (:order bond 1) (:display bond :solid)]))
          expected "C1CCC(OC2CCC(OC3CCCOC3)CC2)OC1.C1CCCCC1.C1CCCCC1"
          request (plan authored #{} [{:op "delete" :items removed}
                                      {:op "template" :name "oxane-chair" :atom 13 :anchor 1
                                       :atoms ["ring-1" "ring-2" "ring-3" "ring-4" "ring-5" "ring-6"]
                                       :attachment "link"}])]
      (doseq [[document tolerance] [[binary 0] [xml 0.006]]]
        (is (= (set (keys (:nodes authored))) (set (keys (:nodes document)))))
        (is (= (bonds authored) (bonds document)))
        (is (every? (fn [[id {:keys [pos]}]]
                      (<= (v/distance pos (get-in document [:nodes id :pos])) tolerance))
                    (:nodes authored))))
      (-> (agent/apply-plan authored #{} request)
          (.then (fn [{:keys [document ids]}]
                   (let [pos #(get-in %1 [:nodes %2 :pos])
                         atom-ids (map #(second (ids (str "ring-" %))) (range 1 7))]
                     (is (= [13 (first atom-ids)] (m/ends (get-in document (ids "link")))))
                     (is (every? (fn [[a b]] (< (v/distance (pos authored a) (pos document b)) 0.0001))
                                 (map vector attachment-atoms atom-ids)))
                     ;; Deleting the attachment regenerates the host label before reattaching it.
                     (is (= (apply dissoc (:nodes authored) 13 attachment-atoms)
                            (apply dissoc (:nodes document) 13 atom-ids)))
                     (is (= (pos authored 13) (pos document 13)))
                     (let [before (drawing/label-layout authored 13)
                           after (drawing/label-layout document 13)]
                       (is (= (mapv :text (:runs before)) (mapv :text (:runs after))))
                       (is (every? #(< % 0.012) (map v/distance (:box before) (:box after))))))
                   (js/Promise.all (into-array (map chemistry/write-smiles [document binary xml])))))
          (.then (fn [identities] (is (= [expected expected expected] (vec identities))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest deleting-one-arrow-anchor-refits-the-other-to-its-enlarged-label
  (async done
    (let [original (cdxml/read (fs/readFileSync "test/fixtures/transfer/joined-mechanism-oxygen.cdxml" "utf8"))
          before (get-in original [:objects 8])
          request (plan original #{} [{:op "delete" :items [[:nodes 2] [:nodes 5]]}])]
      (-> (agent/apply-plan original #{} request)
          (.then (fn [{:keys [document]}]
                   (let [arrow (get-in document [:objects 8])]
                     (is (= (:from before) (:from arrow)))
                     (is (> (- (first (:to before)) (first (:to arrow))) 3))
                     (is (= {:to {:item [:nodes 7]}} (:anchors arrow)))
                     (is (= 2 (m/hydrogens document 7))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest assembling-amino-sugar-chairs-keeps-all-stereocentres
  (async done
    (let [label (fn [id] {:op "set-atom" :id id :properties {:label "OH"}})
          place (fn [name at size sites]
                  {:op "template" :name name :at at :atoms (mapv sites (range 1 (inc size)))})
          request (plan m/blank #{} (into
                    [(place "2-deoxystreptamine" [146 114] 11 {7 "left-O" 9 "right-O"})
                     (place "3-amino-3-deoxy-alpha-d-glucopyranose" [53 56] 12 {7 "left-donor"})
                     (place "6-amino-6-deoxy-alpha-d-glucopyranose" [252 56] 12 {7 "right-donor"})]
                    (concat (map label ["left-O" "left-donor" "right-donor"])
                            [{:op "join" :from "left-donor" :to "left-O"}
                             {:op "join" :from "right-donor" :to "right-O"}])))
          authored (cdxml/read (fs/readFileSync "test/fixtures/transfer/kanamycin-chair-assembly.cdxml" "utf8"))
          native-base "test/fixtures/native/kanamycin-chair-assembly-resaved"
          binary (-> (fs/readFileSync (str native-base ".cdx")) cdx/read chemdraw/read)
          xml (cdxml/read (fs/readFileSync (str native-base ".cdxml") "utf8"))
          coordinates #(update-vals (:nodes %) :pos)
          bond-data #(update-vals (:bonds %) (fn [bond] [(m/ends bond) (:order bond 1) (:display bond :solid)]))
          ;; ChEBI:17630 has the complete absolute configuration.
          expected "NC[C@H]1O[C@H](O[C@H]2[C@H](O)[C@@H](O[C@H]3O[C@H](CO)[C@@H](O)[C@H](N)[C@H]3O)[C@H](N)C[C@@H]2N)[C@H](O)[C@@H](O)[C@@H]1O"]
      (doseq [[saved tolerance] [[binary 0] [xml 0.008]]]
        (is (= (bond-data authored) (bond-data saved)))
        (is (every? (fn [[id position]] (<= (v/distance position (get-in saved [:nodes id :pos])) tolerance))
                    (coordinates authored))))
      (-> (agent/apply-plan m/blank #{} request)
          (.then (fn [{:keys [document ids]}]
                   (let [drawn (coordinates document)
                         existing (coordinates authored)
                         delta (v/displacement (drawn 1) (existing 1))]
                     (is (= 33 (count drawn)))
                     (is (= 35 (count (:bonds document))))
                     (is (= 15 (count (keep m/wedged-atom (vals (:bonds document))))))
                     (is (every? (fn [[id pos]] (< (v/distance (v/translate pos delta) (existing id)) 0.0001)) drawn))
                     (is (every? #(zero? (m/hydrogens document (second (ids %)))) ["left-O" "right-O"])))
                   (js/Promise.all (into-array (map chemistry/write-smiles [document authored binary xml])))))
          (.then (fn [identities] (is (= (repeat 4 expected) (seq identities))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest sharing-a-template-atom-keeps-the-host-and-both-stereochemical-bonds
  (async done
    (let [host (agent/execute {:document m/blank :selection #{} :ids {}}
                              {:op "template" :name "ouabagenin" :at [155 190]
                               :atoms (mapv {27 "acceptor"} (range 1 34))})
          acceptor (second (get-in host [:ids "acceptor"]))
          command {:op "template" :name "alpha-l-rhamnose" :atom "acceptor" :share-atom true
                   :atoms (mapv {7 "anomeric-oxygen"} (range 1 12))}
          {:keys [document selection ids]} (agent/execute host command)
          authored (cdxml/read (fs/readFileSync "test/fixtures/transfer/ouabain-assembly.cdxml" "utf8"))
          native-base "test/fixtures/native/ouabain-assembly-resaved"
          binary (-> (fs/readFileSync (str native-base ".cdx")) cdx/read chemdraw/read)
          xml (cdxml/read (fs/readFileSync (str native-base ".cdxml") "utf8"))
          before (:document host)
          positions #(update-vals (:nodes %) :pos)
          graph #(update-vals (:bonds %) (fn [bond] [(:nodes bond) (:order bond 1) (m/wedged-atom bond)]))
          delta (fn [molecule] (v/displacement (get-in authored [:nodes 1 :pos]) (get-in molecule [:nodes 1 :pos])))
          expected "[H][C@@]12CC[C@]3(O)C[C@@H](O[C@@H]4O[C@@H](C)[C@H](O)[C@@H](O)[C@H]4O)C[C@@H](O)[C@]3(CO)[C@@]1([H])[C@H](O)C[C@]1(C)[C@@H](C3=CC(=O)OC3)CC[C@]21O"]
      (is (= [:nodes acceptor] (ids "anomeric-oxygen")))
      (is (= (m/molecular-items document (m/component document acceptor)) selection))
      (is (= (positions before) (select-keys (positions document) (keys (:nodes before)))))
      (is (= 0 (m/hydrogens document acceptor)))
      (is (= 2 (count (keep m/wedged-atom (m/incident-bonds document acceptor)))))
      (is (thrown-with-msg? js/Error #"matching terminal atoms"
                            (agent/execute host (assoc command :atom 1))))
      (doseq [[molecule tolerance] [[document 0.00003] [binary 0.000001] [xml 0.009]]]
        (is (= 43 (count (:nodes molecule))))
        (is (= 48 (count (:bonds molecule))))
        (is (= 15 (count (keep m/wedged-atom (vals (:bonds molecule))))))
        (is (= (graph authored) (graph molecule)))
        (is (every? (fn [[id pos]] (< (v/distance (v/translate pos (delta molecule))
                                                 (get-in molecule [:nodes id :pos])) tolerance))
                    (positions authored))))
      (-> (js/Promise.all (into-array (map chemistry/write-smiles [document authored binary xml])))
          (.then (fn [identities] (is (= (repeat 4 expected) (seq identities))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest stereochemical-template-identities
  (async done
    (let [style (assoc m/default-style :bond-length 22)
          [steroid alpha beta :as fragments] (mapv #(:fragment (templates/find-template % style))
                                                   [:5alpha-androstane :alpha-d-glucose :beta-d-glucose])
          expected ["C[C@@]12CCC[C@H]1[C@@H]3CC[C@H]4CCCC[C@@]4([C@H]3CC2)C"
                    "OC[C@H]1O[C@H](O)[C@H](O)[C@@H](O)[C@@H]1O"
                    "OC[C@H]1O[C@@H](O)[C@H](O)[C@@H](O)[C@@H]1O"]]
      (is (= 19 (count (:nodes steroid))))
      (is (every? #(< (abs (- 22 (m/median-bond-length %))) 1e-8) fragments))
      (is (= (:nodes alpha) (:nodes beta)))
      (is (= [[2 7]] (for [[id bond] (:bonds alpha) :when (not= bond (get-in beta [:bonds id]))] (m/ends bond))))
      (-> (js/Promise.all (into-array (map chemistry/write-smiles fragments)))
          (.then (fn [actual]
                   (-> (js/Promise.all (into-array (map chemistry/canonical-smiles expected)))
                       (.then (fn [canonical] (is (= (vec canonical) (vec actual))) (done))))))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest a-glucose-template-joins-through-its-anomeric-oxygen
  (async done
    (let [request (plan ethanol #{} [{:op "template" :name "beta-d-glucose" :at [200 90]
                                      :atoms [nil nil nil nil "C4" nil nil nil nil "OH4" nil nil]}
                                     {:op "delete" :items [["nodes" "OH4"]]}
                                     {:op "template" :name "beta-d-glucose" :atom "C4" :attachment "link"}
                                     {:op "set-bond" :id "link" :properties {:display "hash"}}])
          expected "CCO.OC[C@H]1O[C@@H](O[C@H]2[C@H](O)[C@@H](O)[C@H](O)O[C@@H]2CO)[C@H](O)[C@@H](O)[C@@H]1O"]
      (-> (agent/apply-plan ethanol #{} request)
          (.then (fn [{:keys [document ids]}]
                   (let [[acceptor donor] (m/ends (get-in document (ids "link")))
                         tree (-> document chemdraw/write cdx/write cdx/read)
                         fragments (filter #(= 0x8003 (:tag %)) (source/objects tree))]
                     (is (= (second (ids "C4")) acceptor))
                     (is (= :O (get-in document [:nodes donor :elem])))
                     (is (= 2 (m/bond-order document donor)))
                     (is (= [3 23] (mapv count (m/components document))))
                     (is (= [0 1] (mapv #(chemdraw/number-prop % 0x501 0) fragments)))
                     (is (= [0 1] (mapv :mol-chiral (molfile/sdf-records (chemistry/write-sdf document)))))
                     (is (= document (svg/read (svg/write document))))
                     (js/Promise.all #js [(chemistry/canonical-smiles expected)
                                          (chemistry/write-smiles document)
                                          (chemistry/write-smiles (chemdraw/read tree))
                                          (chemistry/write-smiles (cdxml/read (cdxml/write document)))]))))
          (.then (fn [smiles] (is (apply = (array-seq smiles))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest annotated-and-fused-ring-templates-at-the-document-bond-length
  (async done
    (let [style (assoc m/reference-style :bond-length 22)
          examples [[:indole "c1ccc2[nH]ccc2c1"]
                    [:benzofuran "c1ccc2occc2c1"]
                    [:benzothiophene "c1ccc2sccc2c1"]
                    [:quinoline "c1ccc2ncccc2c1"]
                    [:isoquinoline "c1ccc2cnccc2c1"]
                    [:naphthalene "c1ccc2ccccc2c1"]
                    [:morpholine "C1COCCN1"]
                    [:piperazine "C1CNCCN1"]]
          fragments (mapv #(-> (templates/find-template (first %) style) :fragment) examples)]
      (doseq [fragment fragments
              bond (vals (:bonds fragment))
              :let [[from to] (map #(get-in fragment [:nodes % :pos]) (m/ends bond))]]
        (is (< (abs (- 22 (v/distance from to))) 1e-8)))
      (-> (js/Promise.all #js [(js/Promise.all (into-array (map chemistry/write-smiles fragments)))
                               (js/Promise.all (into-array (map (comp chemistry/canonical-smiles second) examples)))])
          (.then (fn [[drawn canonical]] (is (= (vec drawn) (vec canonical))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest attach-a-quinoline-template-to-a-written-amine
  (async done
    (let [commands [{:op "template" :name "indole" :at [110 140]
                     :atoms [nil nil nil nil nil nil "indole-C3" nil nil]}
                    {:op "add-atom" :pos [138 158] :id "nitrogen"}
                    {:op "add-bond" :ends ["indole-C3" "nitrogen"]}
                    {:op "set-atom" :id "nitrogen" :properties {:label "NH2"}}
                    {:op "template" :name "quinoline" :atom "nitrogen" :anchor 9 :attachment "N-C2"}]
          expected "c1ccc2nc(Nc3c[nH]c4ccccc34)ccc2c1"]
      (-> (agent/apply-plan m/blank #{} (plan m/blank #{} commands))
          (.then (fn [{:keys [document ids]}]
                   (let [nitrogen (second (ids "nitrogen"))
                         [from to] (m/ends (get-in document (ids "N-C2")))]
                     (is (= 20 (count (:nodes document))))
                     (is (= 23 (count (:bonds document))))
                     (is (= nitrogen from))
                     (is (= 1 (get-in document [:nodes from :hydrogen-count])))
                     (is (some #(= :N (get-in document [:nodes % :elem])) (m/neighbours document to)))
                     (js/Promise.all #js [(chemistry/write-smiles document)
                                          (chemistry/write-smiles (cdxml/read (cdxml/write document)))
                                          (chemistry/write-smiles (chemdraw/read (cdx/read (cdx/write (chemdraw/write document)))))]))))
          (.then (fn [smiles] (is (= [expected expected expected] (vec smiles))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest chemdraw-resaves-the-browser-quinoline-attachment
  (async done
    (let [load-drawing #(cdxml/read (fs/readFileSync (str "test/fixtures/" %) "utf8"))
          drawn (load-drawing "transfer/template-quinoline-amine.cdxml")
          native (load-drawing "native/template-quinoline-amine-native.cdxml")
          endpoints #(into #{} (map (juxt :nodes :order)) (vals (:bonds %)))
          expected "c1ccc2nc(Nc3c[nH]c4ccccc34)ccc2c1"]
      (is (= 20 (count (:nodes drawn)) (count (:nodes native))))
      (is (= 23 (count (endpoints drawn)) (count (endpoints native))))
      (is (= (endpoints drawn) (endpoints native)))
      (is (= [1 1 0] (mapv #(get-in native [:nodes % :hydrogen-count]) [9 20 31])))
      (doseq [[id {:keys [pos]}] (:nodes drawn)]
        (is (< (v/distance pos (get-in native [:nodes id :pos])) 0.007)))
      (-> (chemistry/write-smiles native)
          (.then (fn [actual] (is (= expected actual)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest a-joined-ligand-keeps-its-stereochemical-bonds
  (async done
    (let [request (plan m/blank #{} [{:op "insert" :text "C[C@H](F)Cl" :offset [58 90]
                                      :atoms ["terminal" "chiral" nil nil]}
                                     {:op "ring" :at [154 90] :atoms ["ring-C" nil nil nil nil nil]}
                                     {:op "join" :from "terminal" :to "ring-C" :id "shared"}])]
      (-> (agent/apply-plan m/blank #{} request)
          (.then (fn [{:keys [document ids selection]}]
                   (is (= (ids "ring-C") (ids "shared")))
                   (is (contains? selection (ids "shared")))
                   (is (= 9 (count (:nodes document))))
                   (js/Promise.all #js [(chemistry/canonical-smiles "C1(CCCCC1)[C@H](F)Cl")
                                        (chemistry/write-smiles document)
                                        (chemistry/write-smiles (cdxml/read (cdxml/write document)))])))
          (.then (fn [smiles] (is (apply = (array-seq smiles))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest a-fitted-join-keeps-aliases-for-the-shared-vertex
  (async done
    (let [target [120 78]
          commands [{:op "add-atom" :id "methyl" :pos [27.6 67]}
                    {:op "add-atom" :id "amine" :pos [42 67] :properties {:elem "N" :hydrogen-count 2}}
                    {:op "add-bond" :ends ["methyl" "amine"]}
                    {:op "ring" :at target :atoms ["site" nil nil nil nil nil]}
                    {:op "join" :from "amine" :to "site" :fit true :id "shared"}
                    {:op "set-atom" :id "site" :properties {:style {:color "#435F8D"}}}]]
      (-> (agent/apply-plan m/blank #{} (plan m/blank #{} commands))
          (.then (fn [{:keys [document ids selection]}]
                   (let [vertex (ids "shared")
                         id (second vertex)
                         node (get-in document vertex)]
                     (is (= vertex (ids "amine") (ids "site")))
                     (is (contains? selection vertex))
                     (is (= target (:pos node)))
                     (is (= :N (:elem node)))
                     (is (zero? (m/hydrogens document id)))
                     (is (= "#435F8D" (get-in node [:style :color])))
                     (is (< (abs (- 14.4 (v/distance target (get-in document (conj (ids "methyl") :pos))))) 1e-8))
                     (is (= 7 (count (:nodes document)) (count (:bonds document))))
                     (chemistry/write-smiles document))))
          (.then (fn [smiles] (is (= "CN1CCCCC1" smiles)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest a-fitted-terminal-atom-join-keeps-clear-orientation-and-rotates-out-of-a-stack
  (let [target [120 80]
        length (:bond-length m/default-style)
        left (v/translate target [(- length) 0])
        source [50 80]
        join {:op "join" :from 1 :to 2 :fit true :id "shared"}
        document (fn [element hydrogens direction]
                   (-> (assoc m/blank :nodes
                              {1 {:pos source :elem element}
                               2 {:pos target :elem element :hydrogen-count hydrogens}
                               3 {:pos (v/translate source (v/rotate-degrees [length 0] direction))}
                               4 {:pos left}})
                       (m/connect 1 3) (m/connect 2 4)))
        inspect (fn [document] (agent/execute {:document document} join))]
    (doseq [[element hydrogens] [[:O 1] [:N 2] [:S 1]]
            direction [180 103]]
      (let [base (document element hydrogens direction)
            {joined :document :keys [ids]} (inspect base)
            moved (get-in joined [:nodes 3 :pos])]
        (is (= [:nodes 1] (ids "shared")))
        (is (= #{1 3 4} (set (keys (:nodes joined)))))
        (is (= target (get-in joined [:nodes 1 :pos])))
        (is (= left (get-in joined [:nodes 4 :pos])))
        (is (= (dec hydrogens) (m/hydrogens joined 1)))
        (is (< (abs (- length (v/distance target moved))) 1e-8))
        (if (= direction 180)
          (is (< (abs (- 120 (abs (v/signed-angle (- (v/angle (v/displacement target moved)) 180))))) 1e-8))
          (is (< (v/distance moved (v/translate target (v/rotate-degrees [length 0] direction))) 1e-8)))))
    (let [isotopic (-> (document :O 1 180)
                       (assoc-in [:nodes 1 :isotope] 18)
                       (assoc-in [:nodes 4 :pos] (v/translate left [(- length) 0])))]
      (is (= 18 (get-in (inspect isotopic) [:document :nodes 1 :isotope]))))))

(deftest a-fitted-skeletal-endpoint-replaces-a-written-amine
  (let [site [120 80]
        length (:bond-length m/default-style)
        fixed (v/translate site [(- length) 0])
        upper (v/translate site (v/rotate-degrees [length 0] -60))
        base (-> (assoc m/blank :nodes {1 {:pos [50 80]}
                                       2 {:pos site :elem :N :isotope 15 :hydrogen-count 1}
                                       3 {:pos [(- 50 length) 80]}
                                       4 {:pos fixed} 5 {:pos upper}})
                 (m/connect 1 3) (m/connect 2 4) (m/connect 2 5))
        command {:op "join" :from 1 :to 2 :fit true :id "shared"}
        {joined :document :keys [ids]} (agent/execute {:document base :ids {}} command)
        vertex (get-in joined [:nodes 1])
        moved (get-in joined [:nodes 3 :pos])
        deuterium (-> base (update-in [:nodes 2] dissoc :hydrogen-count)
                      (assoc-in [:nodes 20] {:elem :H :isotope 2 :pos [120 94]})
                      (m/connect 2 20))
        deuterated (:document (agent/execute {:document deuterium} command))]
    (is (= [:nodes 1] (ids "shared")))
    (is (= #{3 4 5} (set (m/neighbours joined 1))))
    (is (= site (:pos vertex)))
    (is (m/skeletal-carbon? vertex))
    (is (= (select-keys (:nodes base) [4 5]) (select-keys (:nodes joined) [4 5])))
    (is (< (v/distance moved (v/translate site (v/rotate-degrees [length 0] 60))) 1e-8))
    (is (= 0 (get-in (construction/join-atoms base 1 2) [:nodes 2 :hydrogen-count])))
    (is (m/skeletal-carbon? (get-in deuterated [:nodes 1])))
    (is (= #{3 4 5 20} (set (m/neighbours deuterated 1))))
    (is (= (get-in deuterium [:nodes 20]) (get-in deuterated [:nodes 20])))))

(deftest a-fitted-join-retains-the-multiple-bond-and-the-dragged-element
  (let [length (:bond-length m/default-style)
        site [120 80]
        end (v/translate site [length 0])
        join {:op "join" :from 1 :to 2 :fit true :id "shared"}
        inspect #(agent/execute {:document % :ids {}} join)]
    (doseq [order [2 3]]
      (let [base (-> (assoc m/blank :nodes {1 {:pos [45 80]}
                                            2 {:pos site}
                                            3 {:pos [45 (+ 80 length)]}
                                            4 {:pos end}})
                     (m/connect 1 3))
            id (m/next-id base)
            base (m/connect base 2 4 {:order order})
            {joined :document :keys [ids]} (inspect base)
            moved (v/displacement site (get-in joined [:nodes 3 :pos]))]
        (is (= [:nodes 2] (ids "shared")))
        (is (= site (get-in joined [:nodes 2 :pos])))
        (is (= end (get-in joined [:nodes 4 :pos])))
        (is (= order (get-in joined [:bonds id :order])))
        (is (< (abs (- length (v/len moved))) 1e-8))
        (is (< (abs (- (if (= order 3) 180 120) (abs (v/angle moved)))) 1e-8))
        (let [{nitrogen :document} (inspect (assoc-in base [:nodes 1 :elem] :N))]
          (is (= :N (get-in nitrogen [:nodes 1 :elem])))
          (is (= (when (= 3 order) 1) (get-in nitrogen [:nodes 1 :charge])))
          (is (= #{1 4} (get-in nitrogen [:bonds id :nodes])))
          (is (= order (get-in nitrogen [:bonds id :order]))))
        (is (thrown-with-msg? js/Error #"compatible attachment atoms"
                              (inspect (assoc-in base [:bonds id :query-order] :single-or-double))))
        (when (= 2 order)
          (is (thrown-with-msg? js/Error #"compatible attachment atoms"
                                (inspect (assoc-in base [:bonds id :mol-stereo] 3)))))))))

(deftest graft-a-template-along-an-existing-bond
  (async done
    (let [request (plan m/blank #{} [{:op "ring" :at [38 66] :angle 30
                                      :bonds [nil nil "shared" nil nil nil]}
                                     {:op "template" :name "decalin" :bond "shared" :edge 20 :side "right"
                                      :atoms ["new-atom" nil nil nil nil nil nil nil]}])]
      (-> (agent/apply-plan m/blank #{} request)
          (.then (fn [{:keys [document selection ids]}]
                   (is (= 14 (count (:nodes document))))
                   (is (= 16 (count (:bonds document))))
                   (is (= 1 (count (m/components document))))
                   (is (contains? selection (ids "new-atom")))
                   (is (not (contains? selection (ids "shared"))))
                   (chemistry/write-smiles document)))
          (.then (fn [smiles] (is (= "C1CCC2CC3CCCCC3CC2C1" smiles)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest circular-arrow-plans-retain-their-native-bend
  (async done
    (let [commands [{:op "arrow" :id "hook" :from [50 50] :bend [80 70] :to [110 50] :arrow-type "fishhook"}]
          request (plan ethanol #{} commands)]
      (-> (agent/apply-plan ethanol #{} request)
          (.then (fn [{:keys [document ids] :as result}]
                   (let [id (second (ids "hook"))
                         restored (cdxml/read (cdxml/write document))
                         arrow (get-in restored [:objects id])
                         {:keys [start sweep position]} (curves/ellipse-frame (:from arrow) (:arc arrow))
                         applied (agent/apply-result (editor/create ethanol) (:base request) result)]
                     (is (= :half-left (:head arrow)))
                     (is (empty? (cdxml/export-warnings document)))
                     ;; Native angular size is encoded in tenths of a degree.
                     (is (< (v/distance [80 70] (position (+ start (/ sweep 2)))) 0.02))
                     (is (= (:nodes ethanol) (:nodes document)))
                     (is (= ethanol (editor/document (editor/undo applied)))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest an-inline-doublet-can-be-moved-and-used-as-a-fishhook-anchor
  (let [source (cdxml/read (fs/readFileSync "test/fixtures/transfer/legacy-keyboard-doublet.cdxml" "utf8"))
        context {:document source :selection #{[:bonds 3]} :ids {}}
        site (fn [document] (->> (:nodes (agent/inspect document #{}))
                                 (some #(when (= 2 (:id %)) (first (:chemical-symbols %))))))
        {:keys [electron-id pos] :as dot} (site source)
        move {:op "move-electron" :id 2 :electron electron-id :at (v/translate pos [-4 -9])}
        moved-alone (:document (agent/execute context move))
        drawn (agent/execute context {:op "arrow" :id "hook" :from [123 65] :to [149 50] :bend [132 51]
                                      :arrow-type "fishhook"})
        hook (second (get-in drawn [:ids "hook"]))
        anchored (agent/execute drawn {:op "attach-arrow" :id "hook" :end "from" :atom 2 :electron electron-id})
        moved (agent/execute anchored move)
        direction #(get-in % [:document :objects hook :from])
        attachment [:objects hook :anchors :from]
        expected {:item [:nodes 2] :electron-id electron-id}]
    (is (:inline? dot))
    (is (= electron-id (:electron-id (site moved-alone))))
    (is (nil? (:inline? (site moved-alone))))
    (is (= pos (:pos (first (drawing/atom-symbols (:document anchored) 2)))))
    (is (= #{[:bonds 3]} (:selection moved)))
    (is (not= (direction anchored) (direction moved)))
    (doseq [document [moved-alone (:document anchored) (:document moved)]]
      (is (= (:bonds source) (:bonds document)))
      (is (= (drawing/visible-bond-axis source 1 2) (drawing/visible-bond-axis document 1 2))))
    (is (= expected (get-in (:document anchored) attachment) (get-in (:document moved) attachment)))
    (doseq [reopened [(cdxml/read (cdxml/write (:document moved)))
                      (-> moved :document chemdraw/write-binary cdx/read chemdraw/read)]]
      (let [anchor (get-in reopened attachment)]
        (is (= :fishhook (get-in reopened [:objects hook :arrow-type])))
        (is (= [:nodes 2] (:item anchor)))
        (is (= (:electron-id (site reopened)) (:electron-id anchor)))))))

(deftest live-result-cannot-overwrite-intervening-work
  (let [state (editor/create ethanol) base (agent/revision ethanol #{}) result {:document m/blank :selection #{}}]
    (is (thrown-with-msg? js/Error #"changed after preview" (agent/apply-result (assoc state :selection #{[:nodes 1]}) base result)))
    (is (thrown-with-msg? js/Error #"changed after preview" (agent/apply-result (editor/commit state m/blank) base result)))
    (is (thrown-with-msg? js/Error #"Finish or cancel" (agent/apply-result (assoc state :text-edit {:value "Draft"}) base result)))))

(deftest chain-commands-extend-an-atom-and-bind-the-endpoint
  (async done
    (let [commands [{:op "add-atom" :id "oxygen" :pos [30 50] :properties {:elem "O"}}
                    {:op "chain" :atom "oxygen" :bonds 4 :id "end"}
                    {:op "chain" :atom "end" :bonds 3 :angle -60 :flip true :id "amine"}
                    {:op "set-atom" :id "amine" :properties {:elem "N"}}]]
      (-> (agent/apply-plan m/blank #{} (plan m/blank #{} commands))
          (.then (fn [{:keys [document selection ids] :as result}]
                   (is (= 8 (count (:nodes document))))
                   (is (= 7 (count (:bonds document))))
                   (is (= :N (get-in document (conj (ids "amine") :elem))))
                   (is (= 7 (count selection)))
                   (let [applied (agent/apply-result (editor/create m/blank) (agent/revision m/blank #{}) result)]
                     (is (= 1 (count (get-in applied [:history :past]))))
                     (is (= m/blank (editor/document (editor/undo applied)))))
                   (chemistry/write-smiles document)))
          (.then (fn [smiles] (is (= "NCCCCCCO" smiles)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest chain-command-can-connect-two-existing-atoms
  (async done
    (let [commands [{:op "add-atom" :id "oxygen" :pos [20 20] :properties {:elem "O" :hydrogen-count 2}}
                    {:op "add-atom" :id "nitrogen" :pos [66 37] :properties {:elem "N" :hydrogen-count 3}}
                    {:op "chain" :atom "oxygen" :join "nitrogen" :bonds 4 :id "end"}]]
      (-> (agent/apply-plan m/blank #{} (plan m/blank #{} commands))
          (.then (fn [{:keys [document ids]}]
                   (is (= 5 (count (:nodes document))))
                   (is (= 4 (count (:bonds document))))
                   (is (= (ids "nitrogen") (ids "end")))
                   (is (= [66 37] (get-in document (conj (ids "nitrogen") :pos))))
                   (is (= 1 (m/hydrogens document (second (ids "oxygen")))))
                   (is (= 2 (m/hydrogens document (second (ids "nitrogen")))))
                   (chemistry/write-smiles document)))
          (.then (fn [smiles] (is (= "NCCCO" smiles)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest ring-commands-bind-shared-atoms-and-bonds
  (async done
    (let [commands [{:op "ring" :at [80 50] :atoms ["a" nil nil nil nil nil]}
                    {:op "ring" :atom "a" :size 5 :atoms ["junction" nil nil nil nil]}
                    {:op "ring" :at [220 50] :alternating true :bonds ["edge" nil nil nil nil nil]}
                    {:op "ring" :bond "edge" :alternating true :bonds ["shared" nil nil nil nil nil]}]]
      (-> (agent/apply-plan m/blank #{} (plan m/blank #{} commands))
          (.then (fn [{:keys [document selection ids] :as result}]
                   (is (= 20 (count (:nodes document))))
                   (is (= 22 (count (:bonds document))))
                   (is (= (ids "a") (ids "junction")))
                   (is (= (ids "edge") (ids "shared")))
                   (is (= 12 (count selection)))
                   (let [applied (agent/apply-result (editor/create m/blank) (agent/revision m/blank #{}) result)]
                     (is (= m/blank (editor/document (editor/undo applied)))))
                   (js/Promise.all #js [(chemistry/write-smiles document)
                                        (chemistry/canonical-smiles "C1CCC2(CC1)CCCC2.c1ccc2ccccc2c1")])))
          (.then (fn [values] (is (= (aget values 0) (aget values 1))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest ring-command-allows-deliberate-bond-crossings
  (let [base (-> (assoc m/blank :nodes {1 {:pos [7 -20]} 2 {:pos [7 20]}}) (m/connect 1 2))
        context {:document base :selection #{} :ids {}}
        command {:op "ring" :at [0 0]}]
    (is (thrown-with-msg? js/Error #"Ring would cross existing bonds" (agent/execute context command)))
    (is (thrown-with-msg? js/Error #"allow-crossings must be true or false"
                          (agent/execute context (assoc command :allow-crossings "true"))))
    (let [{:keys [document]} (agent/execute context (assoc command :allow-crossings true))]
      (is (= 7 (count (:bonds document))))
      (is (= 2 (count (m/components document)))))))

(deftest linked-ring-commands-bind-the-attachment-separately
  (async done
    (let [commands [{:op "ring" :at [30 55] :alternating true :atoms [nil nil nil "aryl" nil nil]}
                    {:op "ring" :attach-to "aryl" :alternating true
                     :atoms ["new-aryl" nil nil nil nil nil]
                     :bonds ["first-edge" nil nil nil nil nil] :attachment "link"}]]
      (-> (agent/apply-plan m/blank #{} (plan m/blank #{} commands))
          (.then (fn [{:keys [document selection ids]}]
                   (is (= 12 (count (:nodes document))))
                   (is (= 13 (count (:bonds document))))
                   (is (not= (ids "first-edge") (ids "link")))
                   (is (contains? selection (ids "link")))
                   (is (= (mapv (comp second ids) ["aryl" "new-aryl"]) (m/ends (get-in document (ids "link")))))
                   (chemistry/write-smiles document)))
          (.then (fn [smiles] (is (= "c1ccc(-c2ccccc2)cc1" smiles)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest styling-updates-imported-runs-and-invalidates-their-measurements
  (let [node {:elem :O :pos [0 0] :label-runs [{:text "OH" :font "Helvetica" :size 10 :face 0}]
              :label-box [[0 0] [5 5]] :label-pos [0 0]}
        result (m/restyle node {:font-size 12 :color "#ff0000"})]
    (is (= {:font-size 12 :color "#ff0000"} (:style result)))
    (is (= 12 (get-in result [:label-runs 0 :size])))
    (is (= "#ff0000" (get-in result [:label-runs 0 :color])))
    (is (= "OH" (get-in result [:label-runs 0 :text])))
    (is (nil? (:label-box result)))
    (is (nil? (:label-pos result)))))

(deftest imported-labels-stay-upright-through-geometry-transforms
  (let [original (cdxml/read (cdxml/write ethanol))
        width (fn [box] (- (get-in box [1 0]) (get-in box [0 0])))
        height (fn [box] (- (get-in box [1 1]) (get-in box [0 1])))
        original-box (:box (drawing/label-layout original 3))]
    (doseq [transform [#(v/rotate-degrees % 90) #(v/scale % 2)]]
      (let [moved (m/transform-selection original (m/all-items original) transform)
            moved-box (:box (drawing/label-layout moved 3))
            exported (cdxml/read (cdxml/write moved))
            exported-box (:box (drawing/label-layout exported 3))]
        (is (< (abs (- (width moved-box) (width original-box))) 0.001))
        (is (< (abs (- (height moved-box) (height original-box))) 0.001))
        (is (< (abs (- (width exported-box) (width moved-box))) 0.001))
        (is (< (abs (- (height exported-box) (height moved-box))) 0.001))))))

(deftest insert-transform-and-clean-retain-chemical-identity
  (async done
    (let [smiles "C[C@@H](O)C(=O)O"
          commands [{:op "insert" :text smiles :offset [100 80]}
                    {:op "translate" :delta [20 -10]}
                    {:op "rotate" :angle 30}
                    {:op "scale" :factor 1.2}
                    {:op "clean"}]]
      (-> (agent/apply-plan m/blank #{} (plan m/blank #{} commands))
          (.then (fn [{:keys [document selection]}]
                   (is (= 6 (count (:nodes document))))
                   (is (seq selection))
                   (chemistry/write-smiles document)))
          (.then #(js/Promise.all #js [(js/Promise.resolve %) (chemistry/canonical-smiles smiles)]))
          (.then (fn [values] (is (= (aget values 0) (aget values 1))) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest inserted-aliases-target-the-new-molecule
  (async done
    (let [commands [{:op "insert" :text "CCO" :offset [90 80] :match-style true
                     :atoms [nil nil "oxygen"] :bonds [nil "attachment"]}
                    {:op "set-atom" :id "oxygen" :properties {:label-alignment "left"}}
                    {:op "style" :items [["bonds" "attachment"]] :properties {:color "#21773F"}}
                    {:op "style" :scope "document" :properties {:line-width 1.25}}]]
      (-> (agent/apply-plan ethanol #{} (plan ethanol #{} commands))
          (.then (fn [{:keys [document ids]}]
                   (let [oxygen (second (ids "oxygen"))
                         attachment (second (ids "attachment"))]
                     (is (= :O (get-in document [:nodes oxygen :elem])))
                     (is (= :left (get-in document [:nodes oxygen :label-alignment])))
                     (is (= "#21773F" (get-in document [:bonds attachment :style :color])))
                     (is (= 1.25 (:line-width (drawing/style document (get-in document [:bonds attachment])))))
                     (is (contains? (get-in document [:bonds attachment :nodes]) oxygen))
                     (is (nil? (get-in document [:nodes 3 :label-alignment])))
                     (done))))
          (.catch (fn [error] (is false (str error)) (done)))))))
