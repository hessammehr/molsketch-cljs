(ns molsketch-cljs.abbreviations
  (:require [molsketch-cljs.model :as m]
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

(defn placement [document id]
  (let [{:keys [pos label abbreviation charge isotope radical hydrogen-count]} (get-in document [:nodes id])
        external (filter #(contains? (:nodes %) id) (vals (:bonds document)))
        neighbour (first (m/neighbours document id))
        direction (if neighbour (v/displacement (get-in document [:nodes neighbour :pos]) pos) [1 0])
        direction (if (< (v/len direction) 1e-9) [1 0] direction)
        angle (- (v/angle direction) (v/angle (:direction abbreviation)))
        length (get-in document [:style :bond-length])]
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

(defn expandable-ids [document items]
  (sort (filter #(get-in document [:nodes % :abbreviation]) (m/selection-nodes document items))))

(defn expand-all [document]
  (reduce expand document (expandable-ids document (m/all-items document))))

(defn chemical-nodes [document]
  (mapcat #(if-let [group (:abbreviation %)] (vals (:nodes group)) [%]) (vals (:nodes document))))
