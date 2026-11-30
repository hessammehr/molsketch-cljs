(ns molsketch-cljs.groups-test
  (:require [cljs.test :refer-macros [deftest is]]
            [clojure.set :as set]
            [clojure.string :as str]
            ["fs" :as fs]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.shapes :as shapes]))

(def reaction
  (assoc m/blank :nodes {1 {:pos [20 40] :elem :C} 2 {:pos [34 40] :elem :O}
                        3 {:pos [130 40] :elem :N}}
         :bonds {4 {:nodes #{1 2} :ends [1 2] :order 1}}
         :objects {5 {:kind :arrow :from [55 40] :to [100 40]}
                   6 {:kind :text :pos [70 25] :text "Conditions"}
                   7 {:kind :text :pos [20 70] :text "Step one"}}))

(deftest a-group-moves-as-one-and-keeps-the-rest-of-the-drawing
  (let [[document members id] (m/group-items reaction #{[:nodes 2] [:objects 5] [:objects 6]})
        start (editor/create document)
        down (editor/pointer-down start [60 40] {})
        result (editor/pointer-up down [70 48] {})
        moved (editor/document result)]
    (is (= (get-in document [:groups id]) members #{[:nodes 1] [:nodes 2] [:bonds 4] [:objects 5] [:objects 6]}))
    (is (= members (:selection down)))
    (is (= [30 48] (get-in moved [:nodes 1 :pos])))
    (is (= [65 48] (get-in moved [:objects 5 :from])))
    (is (= [80 33] (get-in moved [:objects 6 :pos])))
    (is (= (:nodes reaction) (assoc (:nodes moved) 1 (get-in reaction [:nodes 1]) 2 (get-in reaction [:nodes 2]))))
    (is (= (get-in reaction [:objects 7]) (get-in moved [:objects 7])))
    (is (= document (editor/document (editor/undo result))))
    (is (empty? (:selection (-> result (editor/pointer-down [30 48] {:shift true})
                                (editor/pointer-up [30 48] {:shift true})))))))

(deftest nested-groups-round-trip-in-drawings-and-chemical-formats
  (let [[inner _ inner-id] (m/group-items reaction #{[:nodes 1] [:objects 5]})
        [outer selected outer-id] (m/group-items inner #{[:groups inner-id] [:objects 6]})
        xml (cdxml/write outer)
        binary (-> outer chemdraw/write cdx/write cdx/read chemdraw/read)
        reopened (cdxml/read xml)
        [released restored-selection] (m/ungroup-items reopened #{[:objects 6]})
        saved (cdxml/write released)
        [duplicate copied] (arrange/duplicate reopened selected [0 65])]
    (is (= #{[:groups inner-id] [:objects 6]} (get-in outer [:groups outer-id])))
    (is (= outer (-> outer native/write native/read) (-> outer svg/write svg/read)))
    (is (str/includes? (svg/write outer) (str "data-group-id=\"" outer-id "\"")))
    (is (not (str/includes? xml "Integral=")))
    (is (str/includes? xml "InterpretChemically=\"no\""))
    (is (= [0] (get-in (chemdraw/write reopened) (conj (get-in reopened [:objects 6 :cdx-path]) :properties 0x708))))
    (is (= (:groups outer) (:groups reopened) (:groups binary)))
    (is (= xml (cdxml/write reopened)))
    (is (= selected restored-selection))
    (is (= {inner-id (get-in outer [:groups inner-id])} (:groups (cdxml/read saved))))
    (is (empty? (set/intersection selected copied)))
    (is (= 4 (count (:groups duplicate))))
    (is (= 4 (count (:groups (cdxml/read (cdxml/write duplicate))))))
    (is (= 2 (count (:groups (svg/read (svg/write (m/selected-document duplicate copied)))))))
    (is (groups/valid? (:groups duplicate) (m/all-items duplicate)))))

(deftest group-membership-follows-connectivity-edits-and-alignment
  (let [[document group-items] (m/group-items reaction #{[:nodes 1] [:objects 5]})
        [larger new-atom] (m/add-atom document [45 46] {:elem :C})
        connected (m/synchronize-groups (m/connect larger 2 new-atom))
        selection (m/expand-selection connected #{[:objects 5] [:objects 6]})
        aligned (arrange/align connected selection :top)
        moved (m/expand-selection connected #{[:objects 5]})
        deleted (m/delete-selection connected moved)]
    (is (contains? moved [:nodes new-atom]))
    (is (= 2 (count (arrange/units connected selection))))
    (is (= (mapv - (get-in aligned [:objects 5 :from]) (get-in connected [:objects 5 :from]))
           (mapv - (get-in aligned [:nodes 1 :pos]) (get-in connected [:nodes 1 :pos]))))
    (is (= group-items (m/expand-selection document #{[:objects 5]})))
    (is (empty? (:groups deleted)))
    (is (= #{3} (set (keys (:nodes deleted)))))))

(deftest explicit-members-retain-their-scope-when-another-group-is-added
  (let [[document _ inner] (m/group-items reaction #{[:nodes 1] [:objects 5]})
        [document all outer] (m/group-items document #{[:groups inner] [:objects 6]})
        [document other _] (m/group-items document #{[:nodes 3] [:objects 7]})
        item [:objects 6]
        items #{item [:objects 5]}
        single (:selection (editor/select-item (editor/create document) item))
        selected (groups/member-selection (:groups document) items)
        mixed (m/expand-selection document (into selected other))
        grouped (m/expand-selection document (conj selected [:groups outer]))]
    (is (= #{item} (m/expand-selection document single)))
    (is (= items (m/expand-selection document selected)))
    (is (= items (groups/selected-members mixed)))
    (is (= (into other items) mixed))
    (is (= #{other #{item} #{[:objects 5]}} (set (arrange/units document mixed))))
    (is (= all grouped))
    (is (empty? (groups/selected-members grouped)))))

(deftest a-painted-ring-keeps-its-backdrop-through-nested-grouping-and-native-release
  (let [face [1 2 3 4]
        ring (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [20 0]} 3 {:pos [20 20]} 4 {:pos [0 20]}})
        panel (assoc (shapes/from-corners :rectangle [-8 -8] [28 28]) :filled? true :layer -1)
        imported (-> ring (m/connect 1 2) (m/connect 2 3) (m/connect 3 4) (m/connect 4 1)
                     (ring-fills/set-fill face "#E1ECF3")
                     (assoc-in [:objects 9] panel) cdxml/write cdxml/read)
        fill-id (get-in imported [:cdx-source :ring-fill-graphics face])
        [inner _ inner-id] (m/group-items imported #{[:nodes 1]})
        [outer selection outer-id] (m/group-items inner #{[:groups inner-id] [:objects 9]})
        moved (arrange/translate outer selection [48 32])
        readback (-> moved chemdraw/write-binary cdx/read chemdraw/read)
        [inner-only] (m/ungroup-items readback #{[:groups outer-id]})
        [ungrouped] (m/ungroup-items inner-only #{[:groups inner-id]})
        fill-owner (fn [tree]
                     (first (filter #(some (fn [child] (= fill-id (:id child))) (:children %)) (source/objects tree))))]
    (is (pos? fill-id))
    (is (= {9 -1} (m/artwork-layers outer) (m/artwork-layers moved) (m/artwork-layers readback)))
    (is (= (:groups outer) (:groups readback)))
    (is (= [48 32] (get-in readback [:nodes 1 :pos])))
    (let [figure (first (nth (drawing/structure readback) 2))
          [back chemical] (nth figure 2)
          [fill & ink] (nth chemical 2)]
      (is (= outer-id (get-in figure [1 :data-group-id])))
      (is (= 9 (get-in back [1 :data-shape])))
      (is (= inner-id (get-in chemical [1 :data-group-id])))
      (is (get-in fill [1 :data-ring-fill]))
      (is (some #(get-in % [1 :data-bond]) ink)))
    (is (= inner-id (:id (fill-owner (chemdraw/write moved)))))
    (is (= 0x8001 (:tag (fill-owner (chemdraw/write ungrouped)))))))

(deftest a-malformed-portable-group-forest-is-rejected
  (doseq [groups [{8 #{[:groups 9]} 9 #{[:groups 8]}}
                  {8 #{[:nodes 1]} 9 #{[:nodes 1]}}
                  {8 #{[:nodes 77]}}]]
    (is (thrown-with-msg? js/Error #"invalid group membership" (native/read (pr-str (assoc reaction :groups groups)))))))

(deftest chem-draw-saved-ungrouped-reaction-keeps-its-caption
  (let [document (cdxml/read (fs/readFileSync "test/fixtures/transfer/grouped-reaction-native-ungrouped.cdxml" "utf8"))]
    (is (empty? (:groups document)))
    (is (= [13 11] (mapv #(count (get document %)) [:nodes :bonds])))
    (is (= #{[:text "MeOH"] [:arrow :normal]}
           (into #{} (map (fn [object] [(:kind object) (or (:text object) (:arrow-type object))])) (vals (:objects document)))))))
