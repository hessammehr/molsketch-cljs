(ns molsketch-cljs.math-formula-test
  (:require [cljs.test :refer-macros [async deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.agent :as agent]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.math-formula :as formula]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.printing :as printing]
            [molsketch-cljs.svg-artwork :as svg-artwork]
            [molsketch-cljs.touch :as touch]
            [molsketch-cljs.util :as v]))

(def tex "\\begin{aligned}\\Delta G &= -RT\\ln K \\\\ k &= \\sqrt{k_1k_2}\\end{aligned}")

(deftest save-source-and-vector-glyphs-with-a-native-placeholder
  (async done
    (-> (formula/typeset tex 10)
        (.then (fn [artwork]
                 (let [object (formula/placed artwork [70 45] nil)
                       document (assoc m/blank :objects {1 object})
                       rendered (svg/write document)]
                   (is (= [:math-formula tex 10 [70 45]] ((juxt :kind :tex :point-size :center) object)))
                   (is (str/includes? rendered "<path "))
                   (is (not (str/includes? rendered "<image ")))
                   (is (str/includes? (printing/page document) "<path "))
                   (is (= document (native/read (native/write document)) (svg/read rendered)))
                   (doseq [restored [(cdxml/read (cdxml/write-for-transfer document))
                                     (chemdraw/read (cdx/read (chemdraw/write-binary document)))]]
                     (is (= [[:shape :rectangle true]]
                            (mapv (juxt :kind :shape :dashed?) (vals (:objects restored))))))
                   (done))))
        (.catch (fn [error] (is false (ex-message error)) (done))))))

(defn- unit-axes [{:keys [center major minor] :as object}]
  (mapv (fn [axis length] (v/scale (v/displacement center axis) (/ 2 length)))
        [major minor] (svg-artwork/size object)))

(deftest edit-math-through-commands-at-the-same-orientation-and-scale
  (async done
    (let [apply-commands (fn [{:keys [document selection]} commands]
                           (agent/apply-plan document selection
                                             {:version 1 :base (agent/revision document selection) :commands commands}))
          old-tex "E=mc^2"]
      (-> (apply-commands {:document m/blank :selection #{}}
                          [{:op "math-formula" :id "eq" :pos [62 48] :tex old-tex :style {:color "#345E5C"}}
                           {:op "rotate" :items [["objects" "eq"]] :angle 30}
                           {:op "scale" :items [["objects" "eq"]] :factor 1.5}])
          (.then (fn [{:keys [document ids] :as context}]
                   (let [item (ids "eq")
                         old (get-in document item)]
                     (-> (apply-commands context [{:op "set-math-formula" :id (second item) :tex tex :point-size 14}])
                         (.then (fn [{updated :document}] [old (get-in updated item) (agent/inspect updated #{})]))))))
          (.then (fn [[old new snapshot]]
                   (is (= [tex 14 "#345E5C"] [(:tex new) (:point-size new) (get-in new [:style :color])]))
                   (is (= (:center old) (:center new)))
                   (is (every? true? (map #(< (v/distance %1 %2) 1e-10) (unit-axes old) (unit-axes new))))
                   (is (= tex (get-in snapshot [:objects 0 :tex])))
                   (is (nil? (get-in snapshot [:objects 0 :artwork])))
                   (done)))
          (.catch (fn [error] (is false (ex-message error)) (done)))))))

(deftest stale-formula-preview-cannot-apply-after-cancelling-or-changing-source
  (let [first-token (js-obj)
        last-token (js-obj)
        draft (-> (editor/create m/blank)
                  (editor/begin-math-edit [50 40] nil)
                  (editor/change-math :tex "x" first-token)
                  (editor/change-math :tex "y" last-token))
        cancelled (editor/cancel draft)]
    (is (= draft (editor/finish-math-preview draft first-token nil "Stale error")))
    (is (= draft (editor/apply-math draft)))
    (is (= cancelled (editor/finish-math-preview cancelled last-token nil "Late error")))
    (is (= m/blank (editor/document cancelled)))
    (let [apply-request (editor/request-math-apply draft)
          dismiss-request (editor/dismiss-item-edit draft :math-edit)
          rejected (editor/finish-math-preview apply-request last-token nil "Invalid LaTeX")
          dismissed (-> dismiss-request
                        (editor/finish-math-preview last-token nil "Invalid LaTeX")
                        editor/place-ready-import)]
      (is (= "Invalid LaTeX" (get-in rejected [:math-edit :error])))
      (is (nil? (:math-edit dismiss-request)))
      (is (nil? (:math-edit dismissed)))
      (is (= "Edit discarded. Invalid LaTeX" (:message dismissed)))
      (is (nil? (get-in (editor/change-math apply-request :tex "z" (js-obj)) [:math-edit :finish-after-preview]))))))

(deftest dismissed-formula-places-after-other-edits-and-cancels-on-undo
  (async done
    (let [token (js-obj)
          tex "G = H - TS"
          start (editor/create m/blank)
          queued (-> start (editor/begin-math-edit [50 40] nil)
                     (editor/change-math :tex tex token) (editor/dismiss-item-edit :math-edit))
          caption {:kind :text :pos [25 30] :text "Workup"}
          other-document (assoc-in m/blank [:objects 1] caption)
          edited (assoc (editor/commit queued other-document) :tool :bond)]
      (-> (formula/typeset tex 10)
          (.then (fn [artwork]
                   (let [ready (editor/finish-math-preview edited token artwork nil)
                         busy (assoc ready :gesture {:mode :bond})
                         placed (editor/place-ready-import ready)
                         doc (editor/document placed)
                         cancelled (editor/undo queued)
                         undone (editor/undo edited)
                         reopened (editor/replace-document queued other-document)]
                     (is (= busy (editor/place-ready-import busy)))
                     (is (= caption (get-in doc [:objects 1])))
                     (is (= tex (get-in doc [:objects 2 :tex])))
                     (is (= :bond (:tool placed)))
                     (is (= other-document (editor/document (editor/undo placed))))
                     (doseq [state [cancelled undone reopened]]
                       (is (= state (editor/finish-math-preview state token artwork nil))))
                     (let [old (get-in doc [:objects 2])
                           next-token (js-obj)
                           draft (-> placed (editor/begin-math-edit nil 2)
                                     (editor/change-math :tex tex next-token)
                                     (editor/dismiss-item-edit :math-edit))
                           changed (assoc-in doc [:objects 2 :point-size] 16)
                           result (-> (editor/commit draft changed)
                                      (editor/finish-math-preview next-token artwork nil)
                                      editor/place-ready-import)]
                       (is (= 10 (:point-size old)))
                       (is (= changed (editor/document result)))
                       (is (= "The formula changed while it was typesetting. Open it again." (:message result))))
                     (done))))
          (.catch (fn [error] (is false (ex-message error)) (done)))))))

(deftest typesetting-waits-for-a-pending-tap-before-applying
  (async done
    (let [document (m/connect (assoc m/blank :nodes {1 {:pos [80 90]} 2 {:pos [116 90]}}) 1 2)
          bond [:bonds (first (keys (:bonds document)))]
          token (js-obj)
          point [98 90]
          pressed (-> (editor/create document)
                      (assoc :view {:x 0 :y 0 :zoom 1} :tool :select)
                      (editor/begin-math-edit [50 40] nil)
                      (editor/change-math :tex "E = h f" token)
                      (editor/dismiss-item-edit :math-edit)
                      (touch/press 7 point {}))]
      (-> (formula/typeset "E = h f" 10)
          (.then (fn [artwork]
                   (let [ready (editor/finish-math-preview pressed token artwork nil)
                         selected (touch/release ready 7 point {})
                         placed (editor/place-ready-import selected)]
                     (is (= ready (editor/place-ready-import ready)))
                     (is (= #{bond} (:selection selected) (:selection placed)))
                     (is (= document (editor/document (editor/undo placed))))
                     (is (= "E = h f" (:tex (first (vals (:objects (editor/document placed))))))))
                   (done)))
          (.catch (fn [error] (is false (ex-message error)) (done)))))))

(deftest formula-definitions-are-local-to-one-source
  (async done
    (-> (formula/typeset "\\DeclareMathOperator{\\customRate}{rate}\\customRate(t)" 10)
        (.then (fn [formula]
                 (is (= :math-formula (:kind formula)))
                 (formula/typeset "\\customRate(t)" 10)))
        (.then (fn [_] (is false "A macro escaped its original formula") (done))
               (fn [error]
                 (is (str/includes? (ex-message error) "Undefined control sequence \\customRate"))
                 (done))))))
