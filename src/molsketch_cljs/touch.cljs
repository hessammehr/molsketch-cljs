(ns molsketch-cljs.touch
  "Turn canvas contacts into a drawing edit or viewport movement."
  (:require [molsketch-cljs.editor :as editor]
            [molsketch-cljs.util :as v]))

(def ^:private drag-distance 4)

(defn- contact-span [points]
  (let [[a b] (vals points)]
    (if b [(v/scale (v/translate a b) 0.5) (v/distance a b)] [a 0])))

(defn- moved-view [{:keys [view] :as state} previous current]
  (let [[from old-gap] (contact-span previous)
        [to gap] (contact-span current)
        factor (if (and (> old-gap 1) (> gap 1)) (/ gap old-gap) 1)
        zoomed (editor/zoomed-view state (editor/view-point view from) factor)
        [dx dy] (v/scale (v/displacement to from) (/ 1 (:zoom zoomed)))]
    (-> zoomed (update :x + dx) (update :y + dy))))

(defn- restore-selection [state]
  (if (= :drawing (get-in state [:touch :mode]))
    (merge (dissoc state :gesture :symbol-selection) (get-in state [:touch :before]))
    state))

(defn clear [state]
  (-> state restore-selection (dissoc :touch)))

(defn press [state id point modifiers]
  (let [{:keys [points] :as touch} (:touch state)]
    (cond
      (contains? points id) state
      touch (-> state restore-selection editor/pointer-leave
                (assoc :touch {:mode :navigate :points (assoc points id point)}))
      (:gesture state) state
      :else (assoc state :touch {:mode :pending :points (sorted-map id point) :start point
                                 :history (:history state) :tool (:tool state) :view (:view state)
                                 :modifiers modifiers}))))

(defn- current-contact? [state {:keys [history tool view]}]
  (and (identical? history (:history state)) (= tool (:tool state)) (= view (:view state))))

(defn held-point [state id start]
  (let [{:keys [mode points] :as touch} (:touch state)]
    ;; Each press gets its own start vector even if the browser reuses the ID.
    (when (and (= :pending mode) (contains? points id) (identical? start (:start touch))
               (current-contact? state touch))
      (editor/view-point (:view state) start))))

(defn- begin-edit [state {:keys [view start modifiers] :as touch} & [moved?]]
  (when (current-contact? state touch)
    (if (and moved? (get-in state [:structure-preview :apply-after-on-dismiss?]) (not (:pan modifiers)))
      (editor/dismiss-structure-preview state)
      (editor/pointer-down state (editor/view-point view start) (assoc modifiers :touch? true)))))

(defn- move-finger [state point modifiers samples]
  (let [to-drawing (partial editor/view-point (:view state))]
    (editor/pointer-move state (to-drawing point) modifiers (mapv to-drawing samples))))

(defn move [state id point modifiers & [samples]]
  (let [{:keys [mode points start] :as touch} (:touch state)]
    (if-not (contains? points id) state
      (let [current (assoc points id point)
            state (assoc-in state [:touch :points] current)]
        (case mode
          :navigate (assoc state :view (moved-view state points current))
          :drawing (if (:gesture state) (move-finger state point modifiers samples) state)
          ;; Dismiss the cleanup comparison on release, leaving time for a pinch to take over.
          :pending (if (and (or (get-in touch [:modifiers :pan])
                                (not (get-in state [:structure-preview :apply-after-on-dismiss?])))
                            (some #(> (v/distance start %) drag-distance) (conj (or samples []) point)))
                     (let [edited (begin-edit state touch)]
                       (if (:gesture edited)
                         (-> edited
                             (update :touch assoc :mode :drawing
                                     :before (select-keys state [:selection :symbol-selection]))
                             (move-finger point modifiers samples))
                         (assoc-in state [:touch :mode] :ignored)))
                     state)
          state)))))

(defn release [state id point modifiers]
  (let [{:keys [mode points start] :as touch} (:touch state)]
    (if-not (contains? points id) state
      (case mode
        :navigate (if-let [remaining (not-empty (dissoc points id))]
                    (assoc-in state [:touch :points] remaining)
                    (dissoc state :touch))
        :drawing (cond-> (dissoc state :touch)
                   (:gesture state) (editor/pointer-up (editor/view-point (:view state) point) modifiers))
        :pending (let [state (dissoc state :touch)
                       moved? (> (v/distance start point) drag-distance)
                       edited (begin-edit state touch moved?)
                       end (if moved? point start)]
                   (if (:gesture edited)
                     (editor/pointer-up edited (editor/view-point (:view state) end) modifiers)
                     (or edited state)))
        (dissoc state :touch)))))

(defn cancel [state id]
  (let [{:keys [mode points]} (:touch state)]
    (cond
      (not (contains? points id)) state
      (= :navigate mode) (release state id nil nil)
      :else (-> state clear editor/pointer-leave))))
