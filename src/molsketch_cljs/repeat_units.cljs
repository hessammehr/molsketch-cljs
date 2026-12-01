(ns molsketch-cljs.repeat-units
  (:require [clojure.string :as str]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.brackets :as brackets]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(def shapes #{:square :round :curly})
(def connectivities #{:head-to-tail :head-to-head :either})

(def defaults {:shape :square :label "n" :connectivity :head-to-tail})

(defn inside-atoms [mark]
  (into #{} (keep (fn [[kind id]] (when (= kind :nodes) id))) (:bracket-members mark)))

(defn selected-marks [document selection]
  (let [selection (into #{} (mapcat #(groups/leaves (:groups document) %)) selection)
        atoms (m/selection-nodes document selection)
        ;; Area selection carries structural brackets through their atoms.
        whole-molecule? (delay (and (every? (comp #{:nodes :bonds} first) selection)
                                    (= atoms (m/component document (first atoms)))))]
    (filter (fn [[id mark]]
              (and (= :bracket (:kind mark)) (seq (:bracket-peers mark))
                   (or (selection [:objects id])
                       (let [inside (inside-atoms mark)]
                         (and (seq inside)
                              (or (= atoms inside)
                                  (and (every? atoms inside) @whole-molecule?)))))))
            (:objects document))))

(defn- selected-peer-sets [document selection]
  (into #{} (map (comp :bracket-peers second)) (selected-marks document selection)))

(defn selected-unit [document selection]
  (let [peers (selected-peer-sets document selection)]
    (when (next peers)
      (throw (ex-info "Select a single repeat unit" {})))
    (some->> (first peers) seq (sort) (mapv (:objects document)))))

(defn removable-units [document selection]
  (let [units (selected-peer-sets document selection)]
    (case (count units)
      0 nil
      1 (let [peers (first units)
              atoms (inside-atoms (get-in document [:objects (first peers)]))
              picked-atoms (m/selection-nodes document selection)]
          (when (and (every? (fn [[kind id]]
                               (case kind
                                 (:nodes :bonds) true
                                 :objects (peers id)
                                 false))
                             selection)
                     (or (every? atoms picked-atoms)
                         (every? (m/component document (first atoms)) picked-atoms)))
            units))
      ;; Multiple units need an explicit selection of their bracket marks.
      (let [brackets (into #{} cat units)]
        (when (every? (fn [[kind id]] (and (= :objects kind) (brackets id))) selection)
          units)))))

(defn remove-units [document units]
  (let [selection (into #{} (comp cat (map #(vector :objects %))) units)
        removed (m/delete-selection document selection)
        interiors (into #{} (comp (map #(get-in document [:objects (first (sort %))]))
                                  (map inside-atoms) (filter seq)) units)
        remaining (into #{} (comp (filter #(seq (:bracket-peers %))) (map inside-atoms))
                        (vals (:objects removed)))
        cleared (into #{} (remove remaining) interiors)]
    (cond-> removed
      (and (seq cleared) (contains? removed :warnings))
      (update :warnings (fn [warnings]
                          (filterv (fn [{:keys [feature items unrendered-brackets?]}]
                                     (not (and (= :bracketed-group feature) (not unrendered-brackets?)
                                               (cleared (m/selection-nodes document items)))))
                                   warnings))))))

(defn remove-unit [document selection]
  (if-let [mark (first (selected-unit document selection))]
    (remove-units document #{(:bracket-peers mark)})
    (throw (ex-info "Select an existing repeat unit" {}))))

(defn settings [marks]
  (if-let [{:keys [bracket-type repeat-label repeat-connectivity]} (first marks)]
    {:shape (if (every? #(= bracket-type (:bracket-type %)) marks) bracket-type :mixed)
     :label (or repeat-label (:label defaults))
     :connectivity (or repeat-connectivity (:connectivity defaults))}
    defaults))

(defn crossing-geometry [document atoms]
  (for [[id inner] (m/crossing-bonds document atoms)
        :let [outer (first (remove atoms (m/ends (get-in document [:bonds id]))))
              a (get-in document [:nodes inner :pos]) b (get-in document [:nodes outer :pos])]]
    {:bond id :inner inner :outer outer :axis [a b] :midpoint (v/scale (v/translate a b) 0.5)}))

(defn atom-points [document id]
  (let [{:keys [runs box]} (drawing/label-layout document id)]
    (if (seq runs)
      (let [[[l t] [r b]] box] [[l t] [r t] [r b] [l b]])
      [(get-in document [:nodes id :pos])])))

(defn opposed-brackets [along shape lo hi top bottom left right]
  (let [across (arrows/normal along)
        point (fn [x y] (v/translate (v/scale along x) (v/scale across y)))
        lip (v/scale along (/ (- bottom top) (if (= :square shape) 12 6)))]
    [{:from (point lo bottom) :to (point lo top) :lip lip :crossings left}
     {:from (point hi top) :to (point hi bottom) :lip (v/invert lip) :crossings right}]))

(defn linear-brackets [document atoms crossings shape]
  (let [[left right] crossings
        delta (v/displacement (:midpoint left) (:midpoint right))
        along (v/normalize delta 1)
        across (arrows/normal along)
        x #(v/inner-product % along) y #(v/inner-product % across)
        points (mapcat #(atom-points document %) atoms)
        {:keys [line-width bond-length margin]} (drawing/style document {})
        clearance (max margin line-width)
        lower (min (x (:midpoint left)) (- (apply min (map x points)) clearance))
        upper (max (x (:midpoint right)) (+ (apply max (map x points)) clearance))
        outside (map (fn [{:keys [outer]}] (map x (atom-points document outer))) crossings)
        padding (max clearance (* 0.55 bond-length))
        ys (map y (concat points (map :midpoint crossings)))
        top (- (apply min ys) padding) bottom (+ (apply max ys) padding)]
    (when-not (and (> (v/len delta) 1e-8)
                   (< (+ (apply max (first outside)) (/ line-width 2)) lower upper
                      (- (apply min (second outside)) (/ line-width 2))))
      (throw (ex-info "Make room between the selected unit and the atoms on either side" {})))
    (opposed-brackets along shape lower upper top bottom [left] [right])))

(defn bracket-axes [exits]
  (let [midpoints (mapv :midpoint exits)
        directions (for [i (range (count midpoints)) j (range (inc i) (count midpoints))
                         :let [delta (v/displacement (midpoints i) (midpoints j))]
                         :when (> (v/len delta) 1e-8)]
                     (v/normalize delta (if (neg? (first delta)) -1 1)))]
    (concat [[1 0] [0 1]] directions
            (map #(v/rotate-degrees [1 0] %) (range -85 90 5)))))

(defn mark-crosses-bond? [outline [inner outer :as bond]]
  (or (some #(crossings/crossing-point [bond %]) (partition 2 1 outline))
      ;; A bond can meet two adjoining curve samples at their shared endpoint.
      (some #(< (v/distance-line-section inner outer %) 1e-6) outline)))

(defn bracket-outline [shape mark]
  (let [{:keys [polyline curves]} (brackets/geometry (assoc mark :bracket-type shape))]
    (or polyline (curves/samples curves))))

(defn valid-bracket? [shape mark]
  (let [outline (bracket-outline shape mark)]
    (every? #(mark-crosses-bond? outline (:axis %)) (:crossings mark))))

(defn parallel-brackets [points exits along shape clearance padding]
  (let [across (arrows/normal along)
        x #(v/inner-product % along) y #(v/inner-product % across)
        inside (map x points)
        left-limit (- (apply min inside) clearance)
        right-limit (+ (apply max inside) clearance)
        exits (map (fn [exit]
                     (let [outside (map x (:outside exit))
                           left (+ (apply max outside) clearance)
                           right (- (apply min outside) clearance)]
                       (cond (< left left-limit) (assoc exit :side :left :limit left)
                             (> right right-limit) (assoc exit :side :right :limit right)
                             :else exit))) exits)
        {:keys [left right] unresolved nil} (group-by :side exits)]
    (when (and (seq left) (seq right) (empty? unresolved))
      (let [average (fn [links] (/ (reduce + (map (comp x :midpoint) links)) (count links)))
            lo (max (apply max (map :limit left)) (min left-limit (average left)))
            hi (min (apply min (map :limit right)) (max right-limit (average right)))
            cross-point (fn [bound {:keys [axis]}]
                          (let [[inner outer] axis t (/ (- bound (x inner)) (- (x outer) (x inner)))]
                            (curves/interpolate inner outer t)))
            ys (map y (concat points (map #(cross-point lo %) left) (map #(cross-point hi %) right)))
            top (- (apply min ys) padding) bottom (+ (apply max ys) padding)
            marks (opposed-brackets along shape lo hi top bottom left right)]
        (when (every? #(valid-bracket? shape %) marks) marks)))))

(defn branched-brackets [document atoms exits shape]
  (let [{:keys [line-width bond-length margin]} (drawing/style document {})
        clearance (max margin line-width)
        padding (max clearance (* 0.55 bond-length))
        points (vec (mapcat #(atom-points document %) atoms))
        exits (mapv #(assoc % :outside (atom-points document (:outer %))) exits)]
    (or (some #(parallel-brackets points exits % shape clearance padding) (bracket-axes exits))
        (throw (ex-info "Arrange the crossing bonds so two brackets can meet every exit with room for atom labels" {})))))

(defn install [document items geometry {:keys [shape label connectivity head-bonds bond-pairs]}]
  (let [start (m/next-id document)
        ids (vec (range start (+ start (count geometry))))
        crossings (mapcat :crossings geometry)
        members (into items (map #(vector :bonds (:bond %))) crossings)
        bracket (cond-> {:kind :bracket :bracket-type shape :bracket-members members
                         :bracket-peers (set ids) :repeat-label label}
                  connectivity (assoc :repeat-connectivity connectivity)
                  (seq head-bonds) (assoc :repeat-head-bonds head-bonds)
                  (seq bond-pairs) (assoc :repeat-bond-pairs bond-pairs))]
    (when (some #(= members (:bracket-members %)) (vals (:objects document)))
      (throw (ex-info "This unit already has repeat brackets" {})))
    (-> document
        (update :objects into
                (map (fn [id {:keys [crossings] :as placement}]
                       [id (assoc (merge bracket (dissoc placement :crossings))
                                  :bracket-crossings (mapv (fn [{:keys [bond inner]}] [[:bonds bond] [:nodes inner]]) crossings))])
                     ids geometry))
        (update :warnings (fnil conj [])
                {:kind :unsupported-chemistry :feature :bracketed-group :items items
                 :message "This drawing includes bracketed chemistry. Keep the repeat in a drawing or connection-table file."}))))

(defn layout-brackets [document atoms crossings shape]
  ((if (= 2 (count crossings)) linear-brackets branched-brackets) document atoms crossings shape))

(defn validate-settings [{:keys [shape label connectivity]} allowed-shapes]
  (when-not (allowed-shapes shape) (throw (ex-info "Choose square, round or curly brackets" {})))
  (when-not (and (string? label) (not (str/blank? label)))
    (throw (ex-info "Enter a repeat label" {})))
  (when-not (connectivities connectivity)
    (throw (ex-info "Choose a repeat connectivity" {}))))

(defn- creation-site [document selection]
  (let [atoms (m/selection-nodes document selection)]
    (when (and (seq atoms) (<= 2 (count (m/crossing-bonds document atoms))))
      (let [items (m/molecular-items document atoms)
            bonds (into {} (for [[kind id] items :when (= kind :bonds)] [id (get-in document [kind id])]))]
        (when (= atoms (m/component {:bonds bonds} (first atoms)))
          {:atoms atoms :items items})))))

(defn selection-mode [document selection]
  (when (seq selection)
    (let [peers (selected-peer-sets document selection)]
      (cond
        (= 1 (count peers)) :edit
        (empty? peers)
        (let [items (m/expand-selection document selection)]
          (when (and (next items) (every? (fn [[kind]] (#{:nodes :bonds} kind)) items)
                     (creation-site document items))
            :create))))))

(defn create [document selection shape label & [connectivity]]
  (validate-settings {:shape shape :label label :connectivity (or connectivity (:connectivity defaults))} shapes)
  (let [{:keys [atoms items]} (or (creation-site document (m/expand-selection document selection))
                                 (throw (ex-info "Select a connected repeat unit with at least two bonds leaving it" {})))
        crossings (vec (crossing-geometry document atoms))]
    (install document items (layout-brackets document atoms crossings shape)
             {:shape shape :label (str/trim label) :connectivity connectivity})))

(defn change-shape [mark shape exits]
  (if (= shape (:bracket-type mark))
    mark
    (let [width (fn [type] (if (= :square type) 1 2))
          mark (-> mark
                   (update :lip v/scale (/ (width shape) (width (:bracket-type mark))))
                   (assoc :bracket-type shape))
          outline (bracket-outline shape mark)
          crossing-bonds (into #{} (keep #(when (mark-crosses-bond? outline (:axis %)) (:bond %))) exits)]
      (when-not (= crossing-bonds (set (map (comp second first) (m/bracket-crossings mark))))
        (throw (ex-info "This shape would change which bonds cross the bracket" {})))
      mark)))

(defn revise [document marks {:keys [shape label connectivity]}]
  (let [mark (first marks)
        ids (sort (:bracket-peers mark))
        members (:bracket-members mark)]
    (when-not (and (= 2 (count marks)) (every? #(seq (m/bracket-crossings %)) marks)
                   (every? #(and (= members (:bracket-members %))
                                 (= (:bracket-peers mark) (:bracket-peers %))) marks)
                   (m/repeat-links-current? document members (mapcat m/bracket-crossings marks)))
      (throw (ex-info "This repeat has unsupported native annotations or incomplete attachments" {})))
    (let [exits (vec (crossing-geometry document (inside-atoms mark)))]
      (update document :objects into
              (map (fn [id mark]
                     [id (cond-> (assoc (change-shape mark (if (= :mixed shape) (:bracket-type mark) shape) exits)
                                        :repeat-label (str/trim label))
                           (not= connectivity (:connectivity (settings [mark])))
                           (assoc :repeat-connectivity connectivity))])
                   ids marks)))))

(defn save [document selection changes]
  (let [marks (selected-unit document selection)
        original (settings marks)
        options (merge original changes)]
    (if (seq marks)
      (do (validate-settings options (cond-> shapes (= :mixed (:shape original)) (conj :mixed)))
          (revise document marks options))
      (let [{:keys [shape label connectivity]} options]
        (create document selection shape label (when (contains? changes :connectivity) connectivity))))))
