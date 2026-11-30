(ns molsketch-cljs.annotations
  "Place chemical marks in the same drawing geometry used by the editor and command plans."
  (:require [clojure.set :as set]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.label-annotations :as label-annotations]
            [molsketch-cljs.mechanism-arrows :as mechanism-arrows]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.util :as v]))

(defn circled-charge? [node]
  (boolean (some (comp symbols/circled-charges :symbol) (symbols/marks node))))

(defn- charge-notation [node circled?]
  (let [charge (:charge node 0)
        charge-mark? (comp symbols/charge-signs :symbol)
        signs (filter charge-mark? (:chemical-symbols node))
        existing (first (filter #(= charge (charge-mark? %)) signs))
        glyph (symbols/unit-charge-symbol charge circled?)
        replacement (when (and glyph (or circled? (:offset existing)))
                      (cond-> (assoc existing :symbol glyph)
                        (and (:span existing) (not= (boolean (symbols/circled-charges (:symbol existing))) circled?))
                        (update :span v/scale (if circled? symbols/circled-charge-scale (/ 1 symbols/circled-charge-scale)))))]
    (if (= signs (if replacement [replacement] [])) node
        (assoc node :chemical-symbols (cond-> (filterv (complement charge-mark?) (:chemical-symbols node))
                                       replacement (conj replacement))))))

(defn adjust-charge [document id delta circled?]
  (let [node (atoms/adjust-charge document id delta)]
    (m/edit-atom document id (cond-> node (some? circled?) (charge-notation circled?)))))

(defn toggle-doublet [document id]
  (let [before (get-in document [:nodes id])
        radical (if (= 2 (:radical before)) 0 2)
        after (atoms/update-atom document id {:radical radical})]
    (m/edit-atom document id (cond-> after (= 2 radical) symbols/with-electron))))

(defn overall-charge [document point charge]
  {:kind :text :pos (v/translate point [0 (/ (get-in document [:style :font-size]) 4)])
   :overall-charge? true :text-anchor "middle"
   :text (str (when (> (abs charge) 1) (abs charge)) (if (pos? charge) "+" "-"))})

(def ^:private valence-electrons
  {:H 1 :B 3 :C 4 :Si 4 :N 5 :P 5 :As 5 :O 6 :S 6 :Se 6 :Te 6 :F 7 :Cl 7 :Br 7 :I 7})

(defn lone-pair-capacity [document id]
  (let [{:keys [elem charge abbreviation] :or {elem :C charge 0} :as node} (get-in document [:nodes id])
        aromatic (m/aromatic-bond-count document id)
        electrons (valence-electrons elem)]
    (when (and node electrons (not abbreviation) (atoms/simple-label? node)
               (or (zero? aromatic) (and (= elem :N) (= 2 aromatic) (<= -1 charge 1)))
               (not-any? m/dative-bond? (m/incident-bonds document id)))
      (let [shared (+ (m/covalent-bond-order document id) (m/hydrogens document id))
            unpaired (symbols/unpaired-count node)]
        (max 0 (int (/ (- electrons charge shared unpaired) 2)))))))

(defn- pairs [marks] (filter #(= :lone-pair (:symbol %)) marks))

(defn can-add-pair? [document id]
  (when-let [atom (get-in document [:nodes id])]
    (let [limit (lone-pair-capacity document id)]
      (or (nil? limit) (< (count (pairs (:chemical-symbols atom))) limit)))))

(def lone-pair-limit-message "Another lone pair needs a different charge or hydrogen count")

(defn retain-lone-pairs [before after]
  (if (and (identical? (:nodes before) (:nodes after)) (identical? (:bonds before) (:bonds after)))
    after
    (let [attached (into #{} (for [[_ {:keys [anchors]}] (:objects after)
                                   {:keys [item pair-id]} (vals anchors) :when pair-id]
                               [(second item) pair-id]))]
      (reduce-kv (fn [document id {:keys [chemical-symbols] :as node}]
                   (let [shown (keep-indexed #(when (= :lone-pair (:symbol %2)) [%1 %2]) chemical-symbols)]
                     (if (empty? shown) document
                       (let [limit (lone-pair-capacity after id)]
                         (if (or (nil? limit) (>= limit (count shown))
                                 (= limit (lone-pair-capacity before id)))
                           document
                           (let [keep (into #{} (map first)
                                            (take limit (sort-by #(not (attached [id (:pair-id (second %))])) shown)))
                                 symbols (into [] (keep-indexed #(when (or (not= :lone-pair (:symbol %2)) (keep %1)) %2))
                                               chemical-symbols)]
                             (m/edit-atom document id (assoc node :chemical-symbols symbols))))))))
                 after (:nodes after)))))

(defn- pair-tangent [[x y :as offset] axis]
  (if (zero? (v/len-squared offset)) axis
    (let [tangent (v/normalize [(- y) x] (v/len axis))]
      (if (neg? (v/inner-product tangent axis)) (v/invert tangent) tangent))))

(defn attachment-reach [document id]
  (let [node (get-in document [:nodes id])
        pos (:pos node)
        {:keys [bond-length font-size line-width]} (drawing/style document node)
        box (or (:box (drawing/label-layout document id)) [pos pos])
        label-radius (reduce max 0 (map #(v/distance pos %) (v/box-corners (into (first box) (second box)))))]
    ;; Wide labels need room for the mark's own ink beyond their last glyph.
    (max (* 1.6 bond-length) (+ label-radius (* 0.4 font-size) (* 2 line-width)))))

(defn- contain-offset [document id offset]
  (let [limit (attachment-reach document id)]
    (if (> (v/len-squared offset) (* limit limit)) (v/normalize offset limit) offset)))

(defn- lone-pair-placement [document id point moving]
  (let [node (get-in document [:nodes id])
        pos (:pos node)
        box (or (:box (drawing/label-layout document id)) [pos pos])
        {:keys [font-size line-width]} (drawing/style document node)
        direction (v/displacement pos point)
        [x y :as axis] (if (> (v/len direction) 1.25) (v/normalize direction 1) [0 -1])
        spacing (if (or (:separation moving) (:span moving)) (v/len (symbols/lone-pair-separation moving))
                    (* 0.3 font-size))
        separation (v/scale [(- y) x] spacing)
        padding (+ (symbols/lone-pair-radius separation) (* 1.4 line-width))
        padded (v/segment-box box padding)
        reach (+ 1 spacing padding (reduce max (map #(v/distance pos %) (v/box-corners padded))))
        ray (v/scale axis reach)
        exit (fn [start] (or (second (v/segment-box-interval start (v/translate start ray) padded)) 0))
        distance (reduce max padding (map #(* reach (exit %)) (symbols/dot-centres {:pos pos :separation separation})))]
    {:offset (contain-offset document id (v/scale axis distance)) :separation separation}))

(defn pair-at [node point radius]
  (->> (for [{:keys [symbol offset] :as mark} (:chemical-symbols node)
             :when (and (= symbol :lone-pair) offset)
             :let [distance (v/distance point (v/translate (:pos node) offset))]
             :when (<= distance radius)]
         [distance mark])
       (sort-by first) first second))

(defn- save-pairs [document id node marks moving?]
  (let [updated (m/retain-arrow-anchors
                  (m/edit-atom document id (symbols/identify-lone-pairs (assoc node :chemical-symbols marks))))]
    (mechanism-arrows/reflow-edited-ink document updated {:require-mark-clearance? moving?})))

(defn- rendered-pair [document id mark]
  (when mark
    (some (fn [[raw drawn]] (when (= raw mark) drawn))
          (map vector (symbols/marks (get-in document [:nodes id])) (drawing/atom-symbols document id)))))

(defn- pair-ink [pair]
  (let [radius (symbols/lone-pair-radius (symbols/lone-pair-separation pair))]
    (mapv (fn [point]
            (let [axis [point point]]
              {:axis axis :radius radius :box (v/segment-box axis radius)}))
          (symbols/dot-centres pair))))

(defn- pair-obstructions [document id {:keys [offset pos] :as pair} moving]
  (if-let [centre (if offset (v/translate (get-in document [:nodes id :pos]) offset) pos)]
    (let [dots (pair-ink (assoc pair :pos centre))
          incident (keep (fn [[key bond]] (when (contains? (:nodes bond) id) key)) (:bonds document))
          covered-pairs (for [[index mark] (map-indexed vector (drawing/atom-symbols document id))
                              :when (and (= :lone-pair (:symbol mark)) (not= moving mark))
                              :let [other-dots (pair-ink mark)]
                              :when (some (fn [dot] (some #(drawing/ink-contact? dot %) other-dots)) dots)]
                          [:lone-pairs [id index]])]
      (into (into #{} (map #(vector :nodes %)) (drawing/atom-label-contact document dots #{} [id]))
            (concat covered-pairs (map #(vector :bonds %) (drawing/bond-ink-contact document dots #{} incident nil)))))
    #{}))

(defn- check-pair-placement! [document id previous pair]
  (when-let [contacts (not-empty (pair-obstructions document id pair previous))]
    ;; Preserve overlaps already present in authored native artwork.
    (when-let [blocked (not-empty (set/difference contacts (pair-obstructions document id previous previous)))]
      (throw (ex-info (str "Lone pair would overlap " (mechanism-arrows/obstruction-description blocked))
                      {:feature :annotation-clearance :obstacles blocked})))))

(defn- automatic-lone-pair-placements [document id moving]
  (let [pos (get-in document [:nodes id :pos])
        previous (rendered-pair document id moving)
        occupied (map symbols/bounds (remove #(= :lone-pair (:symbol %)) (drawing/atom-symbols document id)))
        slot (fn [direction]
               (let [{:keys [offset separation] :as mark} (lone-pair-placement document id (v/translate pos direction) moving)
                     center (v/translate pos offset)
                     dots (symbols/dot-centres {:pos center :separation separation})
                     radius (symbols/lone-pair-radius separation)
                     over-mark? (some (fn [box]
                                        (let [[l t r b] (v/segment-box box radius)]
                                          (some (fn [[x y]] (and (<= l x r) (<= t y b))) dots)))
                                      occupied)]
                 (when-not (or over-mark? (seq (pair-obstructions document id mark previous))
                               (seq (drawing/foreground-artwork-contact document (pair-ink (assoc mark :pos center)))))
                   (assoc mark :symbol :lone-pair))))]
    (keep slot [[0 -2] [0 2] [2 0] [-2 0] [2 -2] [-2 -2] [2 2] [-2 2]])))

(defn add-lone-pair [document id]
  (when-not (can-add-pair? document id)
    (throw (ex-info lone-pair-limit-message {:atom id})))
  (if-let [mark (first (automatic-lone-pair-placements document id nil))]
    (let [{:keys [chemical-symbols] :as node} (get-in document [:nodes id])]
      (save-pairs document id node (conj (vec chemical-symbols) mark) false))
    document))

(defn reset-lone-pair-position [document id index]
  (let [{:keys [chemical-symbols] :as node} (get-in document [:nodes id])
        moving (get chemical-symbols index)]
    (when-not (= :lone-pair (:symbol moving))
      (throw (ex-info "Choose a lone pair to reposition" {:atom id})))
    (or (some (fn [placement]
                (try
                  (save-pairs document id node (update chemical-symbols index merge placement) true)
                  (catch cljs.core.ExceptionInfo error
                    (when-not (= :mechanism-clearance (:feature (ex-data error)))
                      (throw error)))))
              (automatic-lone-pair-placements document id moving))
        (throw (ex-info "There is no clear automatic position for this lone pair" {:atom id})))))

(defn set-lone-pair
  "Place or remove a pair at a point, or edit an exact mark."
  [document id point enabled & [moving {:keys [allow-overlap?]}]]
  (let [node (get-in document [:nodes id])
        {:keys [offset] :as placement} (when point (lone-pair-placement document id point moving))
        mark (assoc placement :symbol :lone-pair)
        found (when point (or (pair-at node point 2.8) (pair-at node (v/translate (:pos node) offset) 2.8)))
        marks (vec (:chemical-symbols node))
        updated (cond
                  (false? enabled) (filterv #(not= (or moving found) %) marks)
                  moving (mapv #(if (= moving %) (merge % placement) %) marks)
                  (nil? found) (conj marks mark)
                  :else marks)]
    (when (and (> (count updated) (count marks)) (not (can-add-pair? document id)))
      (throw (ex-info lone-pair-limit-message {:atom id})))
    (when (and (not= updated marks) (not (false? enabled)) (not allow-overlap?))
      (check-pair-placement! document id (rendered-pair document id moving) mark))
    (save-pairs document id node updated (and moving (not (false? enabled))))))

(defonce ^:private pick-cache (js/WeakMap.))

(defn- atom-targets [document id node]
  (let [indices (keep-indexed #(when (symbols/visible? node %2) %1) (:chemical-symbols node))
        inline (keep identity [(drawing/inline-unit-charge document id) (drawing/inline-doublet document id)])]
    (into (mapv (fn [index {:keys [symbol pos pair-id electron-id] :as artwork}]
                    (let [style (drawing/style document artwork)
                          dot-radius (symbols/electron-radius style)
                          box (if (= :electron symbol)
                                [(v/translate pos [(- dot-radius) (- dot-radius)])
                                 (v/translate pos [dot-radius dot-radius])]
                                (symbols/bounds artwork))]
                      (cond-> {:atom id :index index :symbol symbol :pos pos :box box}
                        pair-id (assoc :pair-id pair-id)
                        electron-id (assoc :electron-id electron-id)
                        (= :electron symbol) (assoc :dot-radius dot-radius)
                        (= :lone-pair symbol) (assoc :dots (symbols/dot-centres artwork)
                                                     :dot-radius (symbols/lone-pair-radius
                                                                  (symbols/lone-pair-separation artwork))))))
                 indices (drawing/atom-symbols document id))
          (map (fn [{[a b] :box :as mark}] (assoc mark :atom id :pos (v/box-center (into a b)))))
          inline)))

(defn- bracket-target [document id]
  (let [mark (get-in document [:objects id])]
    (when (= :bracket (:kind mark))
      (when-let [{:keys [pos box]} (drawing/bracket-annotation document mark)]
        {:bracket id :symbol :bracket-annotation :pos pos :box box}))))

(defn- targets [document]
  (or (.get pick-cache document)
      (let [entries (into (into [] (mapcat (fn [[id node]] (atom-targets document id node))) (:nodes document))
                          (keep #(bracket-target document %)) (keys (:objects document)))]
        (.set pick-cache document entries)
        entries)))

(defn- box-distance [[[left top] [right bottom]] [x y]]
  (v/len [(max 0 (- left x) (- x right)) (max 0 (- top y) (- y bottom))]))

(defn at [document point zoom]
  (let [padding (min 1.4 (/ 3 zoom))]
    (->> (targets document)
         (keep (fn [{:keys [box pos dot-radius] [a b] :dots :as target}]
                 (let [distance (if a (max 0 (- (v/distance-line-section a b point) dot-radius))
                                    (box-distance box point))]
                   (when (<= distance padding)
                     [[distance (v/distance-squared pos point) (or (:atom target) (:bracket target))] target]))))
         (sort-by first) first second)))

(defn resolve-mark [document {:keys [atom bracket index symbol pair-id electron-id] :as key}]
  (when key
    (if bracket
      (bracket-target document bracket)
      (some (fn [target]
              (when (and (= symbol (:symbol target))
                         (cond pair-id (= pair-id (:pair-id target))
                               electron-id (= electron-id (:electron-id target))
                               (some? index) (= index (:index target))
                               :else true))
                target))
            (atom-targets document atom (get-in document [:nodes atom]))))))

(defn remove-mark [document {:keys [atom bracket index symbol]}]
  (case symbol
    :bracket-annotation (update-in document [:objects bracket] dissoc :bracket-charge :transition-state? :annotation-pos)
    :lone-pair (set-lone-pair document atom nil false (get-in document [:nodes atom :chemical-symbols index]))
    :electron (let [node (get-in document [:nodes atom])]
                (if (= 3 (:radical node))
                  (let [marks (into [] (keep-indexed #(when (not= index %1) %2)) (:chemical-symbols node))]
                    (m/edit-atom document atom
                                 (assoc (atoms/update-atom document atom {:radical 2}) :chemical-symbols marks)))
                  (toggle-doublet document atom)))
    (adjust-charge document atom (- (get-in document [:nodes atom :charge])) false)))

(defn remove-marks [document marks]
  ;; Marks are picked against the same drawing throughout a stroke. Remove
  ;; pairs in reverse index order before a charge or radical can shift them.
  (let [order (juxt #(not= :lone-pair (:symbol %)) :atom #(- (:index % -1)))]
    (reduce (fn [document {:keys [atom bracket symbol] :as mark}]
              (let [node (get-in document [:nodes atom])
                    target (cond
                             bracket (resolve-mark document mark)
                             (and (= :electron symbol) (= 3 (:radical node)))
                             (some #(when (and (= :electron (:symbol %)) (= (:pos mark) (:pos %))) %)
                                   (atom-targets document atom node))
                             node (resolve-mark document (cond-> mark (not= :lone-pair symbol) (dissoc :index))))]
                (if target
                  (remove-mark document target)
                  document)))
            document (sort-by order marks))))

(defn mark-name [symbol]
  (case symbol :lone-pair "lone pair" :electron "radical dot" :bracket-annotation "bracket annotation" "charge"))

(defn- separate-charge [document id node {:keys [run symbol box]} offset]
  (let [style (drawing/style document node)
        [width height] (apply v/displacement box)
        thickness (* 0.79 (:line-width style))
        span [(max thickness (- width thickness))
              (if (= :minus symbol) (max thickness width) (max thickness (- height thickness)))]
        mark (cond-> {:symbol symbol :offset offset :span span}
               (:color run) (assoc :style {:color (:color run)}))
        runs (vec (:label-runs node))
        index (last (keep-indexed #(when (= run %2) %1) runs))
        runs (when index (into (subvec runs 0 index) (subvec runs (inc index))))
        updated (cond-> (-> node (update :chemical-symbols (fnil conj []) mark) (dissoc :label-box))
                  runs (assoc :label-runs runs :label (apply str (map :text runs))))]
    (label-annotations/keep-label-position document id updated #(= (:text run) (js/String.fromCodePoint %)))))

(defn set-charge-notation [document id circled?]
  (let [node (get-in document [:nodes id])
        inline (when (and circled? (seq (:label-runs node))) (drawing/inline-unit-charge document id))
        node (if inline
               (separate-charge document id node inline
                                (v/displacement (:pos node) (v/box-center (apply into (:box inline)))))
               node)]
    (m/edit-atom document id (charge-notation node circled?))))

(defn- move-atom-mark [document {:keys [atom index run pos symbol] :as target} delta allow-overlap?]
  (let [node (get-in document [:nodes atom])
        pair (when (= :lone-pair symbol) (rendered-pair document atom (get (:chemical-symbols node) index)))
        offset (contain-offset document atom (v/displacement (:pos node) (v/translate pos delta)))
        offset (if (= :electron symbol) (drawing/owned-electron-offset document atom offset) offset)
        updated (cond
                  (and run (= :electron symbol)) (label-annotations/detach-electron document atom target (v/translate (:pos node) offset))
                  run (separate-charge document atom node target offset)
                  :else
                    (update-in node [:chemical-symbols index]
                               (fn [mark]
                                 (cond-> (assoc mark :offset offset)
                                   (= :lone-pair (:symbol mark))
                                   (assoc :separation (pair-tangent offset (symbols/lone-pair-separation (or pair mark))))))))]
    (when (and pair (not allow-overlap?))
      (check-pair-placement! document atom pair (get (:chemical-symbols updated) index)))
    (mechanism-arrows/reflow-edited-ink document (m/edit-atom document atom updated)
                                       {:require-mark-clearance? (#{:lone-pair :electron} symbol)})))

(defn move-mark [document {:keys [bracket pos] :as target} delta & [{:keys [allow-overlap?]}]]
  (if bracket
    (let [item [:objects bracket]
          object (get-in document item)
          anchor (:pos (drawing/bracket-annotation document (dissoc object :annotation-pos)))
          displacement (v/displacement anchor (v/translate pos delta))
          limit (* 2 (:bond-length (drawing/style document object)))]
      (update-in document item assoc :annotation-pos
                 (v/translate anchor (if (> (v/len-squared displacement) (* limit limit))
                                       (v/normalize displacement limit) displacement))))
    (move-atom-mark document target delta allow-overlap?)))
