(ns molsketch-cljs.abbreviations
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(defn fragment
  "A one-ended group in bond-length units, with its connection at the first atom."
  [atoms bonds]
  {:attachment 1 :direction [1 0]
   :nodes (into {} (map-indexed (fn [index [element x y]] [(inc index) {:elem element :pos [x y]}]) atoms))
   :bonds (into {} (map-indexed (fn [index [a b order]] [(inc index) {:nodes #{a b} :ends [a b] :order (or order 1)}]) bonds))})

(def standard
  (let [h (/ (Math/sqrt 3) 2)
        phenyl [[:C 0 0] [:C 0.5 h] [:C 1.5 h] [:C 2 0] [:C 1.5 (- h)] [:C 0.5 (- h)]]
        ring [[1 2 2] [2 3] [3 4 2] [4 5] [5 6 2] [6 1]]
        tert-butyl [[:C 0 0] [:C 0.5 h] [:C 1 0] [:C 0.5 (- h)]]]
    {"Me" (fragment [[:C 0 0]] [])
     "Et" (fragment [[:C 0 0] [:C 0.5 h]] [[1 2]])
     "iPr" (fragment (subvec tert-butyl 0 3) [[1 2] [1 3]])
     "tBu" (fragment tert-butyl [[1 2] [1 3] [1 4]])
     "Ph" (fragment phenyl ring)
     "Bn" (fragment (into [[:C 0 0]] (map (fn [[elem x y]] [elem (+ 0.5 x) (+ h y)]) phenyl))
                    (into [[1 2]] (map (fn [[a b order]] [(inc a) (inc b) order]) ring)))
     "OMe" (fragment [[:O 0 0] [:C 0.5 h]] [[1 2]])
     "OEt" (fragment [[:O 0 0] [:C 0.5 h] [:C 1.5 h]] [[1 2] [2 3]])
     "Boc" (fragment [[:C 0 0] [:O 0.5 (- h)] [:O 0.5 h] [:C 1.5 h]
                       [:C 2 0] [:C 2 (* 2 h)] [:C 2.5 h]] [[1 2 2] [1 3] [3 4] [4 5] [4 6] [4 7]])
     "CO2H" (fragment [[:C 0 0] [:O 0.5 (- h)] [:O 0.5 h]] [[1 2 2] [1 3]])
     "CO2Me" (fragment [[:C 0 0] [:O 0.5 (- h)] [:O 0.5 h] [:C 1.5 h]] [[1 2 2] [1 3] [3 4]])
     "TMS" (fragment (assoc-in tert-butyl [0 0] :Si) [[1 2] [1 3] [1 4]])}))

(defn condense-label [label]
  (let [label (some-> label str/trim)]
    (when-not (and (seq label) (<= (count label) 40) (not (re-find #"[\r\n\t]" label)))
      (throw (ex-info "Enter a single-line abbreviation of up to 40 characters" {})))
    label))

(defn linked-hidden-atoms [document hidden]
  (some hidden (for [[_ steps] (:schemes document)
                    step steps role m/reaction-map-roles pair (get step role) id pair] id)))

(defn fragment-selection [document selection requested-root]
  (let [ids (m/selection-nodes document selection)
        parts (group-by (fn [[_ bond]] (count (filter ids (m/ends bond)))) (:bonds document))
        internal (get parts 2)
        [[_ external] & others] (get parts 1)
        nodes (select-keys (:nodes document) ids)
        position #(:pos (get nodes %))
        anchored (when external (first (filter ids (m/ends external))))
        root (or anchored requested-root (first (sort-by (fn [id] [(position id) id]) ids)))
        outside (when external (first (remove ids (m/ends external))))
        hidden (disj ids root)
        affected (into (m/molecular-items document ids) (map (fn [[id _]] [:bonds id])) (get parts 1))]
    (when-not (and root (ids root) (or (nil? requested-root) (= requested-root root)))
      (throw (ex-info "Select the fragment and use its attachment atom as the anchor" {})))
    (when (or others (and external (or (not= 1 (:order external 1))
                                       (not (#{:solid :bold} (:display external :solid))))))
      (throw (ex-info "Condense a fragment with at most one plain single attachment bond" {})))
    (when-not (= ids (m/component {:bonds (into {} internal)} root))
      (throw (ex-info "Select a connected fragment to condense" {})))
    (when (some :abbreviation (vals nodes))
      (throw (ex-info "Expand selected abbreviations before condensing them together" {})))
    (when (or (some #(some % [:mass-difference :valence :mol-parity :atom-map]) (vals nodes))
              (some #(and (or (:chemical? %) (#{:unsupported-chemistry :unsupported-mol} (:kind %)))
                          (or (nil? (:items %)) (some affected (:items %)))) (:warnings document)))
      (throw (ex-info "The selection contains chemical annotations that cannot be condensed safely" {})))
    (when (linked-hidden-atoms document hidden)
      (throw (ex-info "Keep mapped reaction atoms visible when condensing a fragment" {})))
    (let [origin (position root)
          direction (if outside (v/displacement (get-in document [:nodes outside :pos]) origin)
                        (v/displacement origin (v/scale (reduce v/translate [0 0] (map position (sort ids))) (/ 1 (count ids)))))
          direction (if (< (v/len direction) 1e-8) [1 0] direction)]
      {:root root :nodes nodes :bonds (into {} internal) :hidden hidden :direction direction})))

(defn condense
  "Store one selected connected fragment behind its label, retaining the attachment atom and bond."
  [document selection label requested-root]
  (let [label (condense-label label)
        ids (m/selection-nodes document selection)
        selected (when (= 1 (count ids)) (first ids))]
    (if (and (get-in document [:nodes selected :abbreviation])
             (or (nil? requested-root) (= requested-root selected)))
      [(update-in document [:nodes selected]
                  #(-> % (assoc :label label) (dissoc :label-runs :label-pos :label-box :label-anchor :label-reverse?)))
       selected]
      (let [{:keys [root nodes bonds hidden direction]} (fragment-selection document selection requested-root)
            node (get nodes root)
            origin (:pos node)
            length (get-in document [:style :bond-length])
            local #(v/scale (v/rotate-degrees (v/displacement origin %) (- (v/angle direction))) (/ 1 length))
            graph {:attachment root :direction [1 0]
                   :nodes (update-vals nodes #(-> % (dissoc :cdx-path :replace-source-atom?) (m/transform-node local)))
                   :bonds (update-vals bonds #(dissoc % :cdx-path))}
            removed (into (set (map #(vector :nodes %) hidden)) (map #(vector :bonds %) (keys bonds)))
            shell (assoc (select-keys node [:pos :elem :style :cdx-path]) :label label :abbreviation graph
                         :abbreviation-axis (v/translate origin (v/normalize direction length)) :replace-source-atom? true)]
        [(cond-> (-> (m/delete-selection document removed)
                     (assoc-in [:nodes root] shell)
                     m/retain-aromatic)
           (:records document) (update :records #(mapv (fn [record] (update record :nodes set/difference hidden)) %)))
         root]))))

(defn placement [document id]
  (let [{:keys [pos label abbreviation abbreviation-axis charge isotope radical hydrogen-count]} (get-in document [:nodes id])
        external (filter #(contains? (:nodes %) id) (vals (:bonds document)))
        neighbour (first (m/neighbours document id))
        axis (when abbreviation-axis (v/displacement pos abbreviation-axis))
        direction (if neighbour (v/displacement (get-in document [:nodes neighbour :pos]) pos) (or axis [1 0]))
        direction (if (< (v/len direction) 1e-9) [1 0] direction)
        angle (- (v/angle direction) (v/angle (:direction abbreviation)))
        length (if (and axis (> (v/len axis) 1e-9)) (v/len axis) (get-in document [:style :bond-length]))]
    (when (or (> (count external) 1) (some #(not= 1 (:order % 1)) external))
      (throw (ex-info (str label " supports a single attachment bond") {:atom id})))
    (when (or (not (zero? (or charge 0))) isotope (pos? (or radical 0)) (some? hydrogen-count))
      (throw (ex-info (str "Expand " label " before editing its charge, isotope, radical or hydrogen count") {:atom id})))
    {:point #(v/translate pos (v/rotate-degrees (v/scale % length) angle))
     :port (v/translate pos (v/normalize direction (- length)))}))

(defn expand
  "Replace a displayed group while keeping the attachment atom's ID and its external bond."
  [document id]
  (let [{:keys [abbreviation style cdx-path]} (get-in document [:nodes id])
        {:keys [nodes bonds attachment]} abbreviation
        {:keys [point]} (placement document id)
        start (m/next-id document)
        ids (assoc (zipmap (sort (remove #{attachment} (keys nodes))) (range start (+ start (dec (count nodes))))) attachment id)
        nodes (into {} (map (fn [[key node]]
                              [(ids key) (cond-> (update node :pos point)
                                           style (update :style #(merge style %))
                                           (= key attachment) (assoc :replace-source-atom? true)
                                           (and (= key attachment) cdx-path) (assoc :cdx-path cdx-path))]) nodes))
        bond-start (+ start (dec (count nodes)))
        bonds (into {} (map-indexed (fn [index [_ bond]]
                                      (let [ends (mapv ids (m/ends bond))]
                                        [(+ bond-start index) (assoc bond :nodes (set ends) :ends ends)])) (sort-by key bonds)))]
    (cond-> (-> document (update :nodes merge nodes) (update :bonds merge bonds))
      (:records document) (update :records (fn [records]
                                             (mapv #(if (contains? (:nodes %) id) (update % :nodes into (keys nodes)) %) records))))))

(defn reflect-hidden [node]
  (if-let [group (:abbreviation node)]
    (let [angle (v/angle (:direction group))
          reflect (fn [point]
                    (let [[x y] (v/rotate-degrees point (- angle))]
                      (v/rotate-degrees [x (- y)] angle)))]
      (-> node (assoc :replace-source-atom? true)
          (update-in [:abbreviation :nodes] #(update-vals % (fn [atom] (m/transform-node atom reflect))))
          (update-in [:abbreviation :bonds] #(update-vals % m/reverse-wedge))))
    node))

(defn expandable-ids [document items]
  (sort (filter #(get-in document [:nodes % :abbreviation]) (m/selection-nodes document items))))

(defn expand-all [document]
  (reduce expand document (expandable-ids document (m/all-items document))))

(defn chemical-nodes [document]
  (mapcat #(if-let [group (:abbreviation %)] (vals (:nodes group)) [%]) (vals (:nodes document))))

(defn chemical-bonds [document]
  (concat (vals (:bonds document))
          (mapcat #(vals (get-in % [:abbreviation :bonds])) (vals (:nodes document)))))
