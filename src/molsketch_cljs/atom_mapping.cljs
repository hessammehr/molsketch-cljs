(ns molsketch-cljs.atom-mapping
  "Suggest atom pairs from conserved connectivity and existing reaction maps."
  (:require [clojure.set :as set]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reactions :as reactions]))

(defn atom-kind [{:keys [elem isotope mass-difference abbreviation generic-nickname] :or {elem :C} :as node}]
  (when (and node (atoms/element-set elem) (not (or abbreviation generic-nickname mass-difference))
             (atoms/simple-label? node))
    [elem (or isotope 0)]))

(defn connectivity [document ids]
  (reduce (fn [graph bond]
            (let [[a b] (m/ends bond)]
              (if (and (ids a) (ids b))
                (-> graph (update a conj b) (update b conj a)) graph)))
          (zipmap ids (repeat #{})) (vals (:bonds document))))

(defn colours [signatures]
  (let [palette (zipmap (distinct (vals signatures)) (range))]
    (update-vals signatures palette)))

(defn neighbourhoods [graph kinds anchors]
  ;; Compare both sides in the same palette. A change in bond order can retain
  ;; both atoms, and the phase of a Kekulé drawing must never break a tie.
  (let [paired (into {} (mapcat (fn [[a b]] [[a [:pair a]] [b [:pair a]]])) anchors)
        initial (colours (into {} (map (fn [[id kind]] [id (or (paired id) kind [:opaque id])])) kinds))
        refine (fn [current]
                 (colours (into {} (for [[id neighbours] graph]
                                     [id [(current id) (sort (map current neighbours))]]))))]
    (vec (take 5 (rest (iterate refine initial))))))

(defn confidence [graph shapes anchors reverse-anchors unique? a b]
  (let [left (graph a)
        right (graph b)
        matched-left (into #{} (keep anchors) left)
        matched-right (into #{} (keep reverse-anchors) right)
        conserved (count (set/intersection right matched-left))
        broken (- (+ (count matched-left) (count matched-right)) (* 2 conserved))
        depth (count (take-while #(= (% a) (% b)) shapes))]
    (when (or (pos? conserved)
              (and (zero? broken) (or (pos? depth) (and unique? (or (empty? left) (empty? right))))))
      [conserved (- broken) depth])))

(defn best-match [previous {:keys [score] :as candidate}]
  (let [order (if previous (compare score (:score previous)) 1)]
    (cond (pos? order) candidate
          (zero? order) (assoc previous :tied? true)
          :else previous)))

(defn mutual-pairs [graph shapes kinds left right anchors]
  (let [reverse-anchors (set/map-invert anchors)
        by-kind (group-by kinds (remove reverse-anchors right))
        left-counts (frequencies (map kinds left))
        right-counts (frequencies (map kinds right))
        candidates (for [a (remove anchors left) :let [kind (kinds a)]
                         b (by-kind kind)
                         :let [score (confidence graph shapes anchors reverse-anchors
                                                 (= 1 (left-counts kind) (right-counts kind)) a b)]
                         :when score]
                     {:pair [a b] :score score})
        matches (reduce (fn [results {[a b] :pair :as candidate}]
                          (-> results (update a best-match candidate) (update b best-match candidate))) {} candidates)]
    (into [] (keep (fn [a]
                     (let [{:keys [pair tied?] :as match} (matches a)]
                       (when (and (not tied?) pair (= match (matches (second pair)))) pair)))) left)))

(defn suggest [document step]
  (let [[left right :as sides] (reactions/atom-roles step)
        existing (reactions/mapped-pairs step)]
    (when (seq (set/intersection left right))
      (throw (ex-info "Use different molecules on the two sides of each step" {})))
    (when (or (not (every? (partial reactions/valid-pair? sides) existing))
              (not= (count existing) (count (into #{} (map first) existing)) (count (into #{} (map second) existing))))
      (throw (ex-info "Resolve conflicting atom pairs before suggesting more maps" {})))
    (let [ids (set/union left right)
          opaque (into #{} (comp (filter #(#{:atom-type :atom-query} (:feature %))) (mapcat :items))
                       (:warnings (m/retain-warnings document)))
          kinds (into {} (map (fn [id]
                               [id (when-not (opaque [:nodes id]) (atom-kind (get-in document [:nodes id])))])) ids)
          graph (connectivity document ids)
          left (into #{} (filter kinds) left)
          right (into #{} (filter kinds) right)]
      (loop [anchors (into {} existing) suggested []]
        (let [pairs (mutual-pairs graph (neighbourhoods graph kinds anchors) kinds left right anchors)]
          (if (seq pairs)
            (recur (into anchors pairs) (into suggested pairs))
            (vec (sort suggested))))))))

(defn fill-step [document step]
  (if-let [pairs (seq (suggest document step))]
    (-> step (update :atom-map (fnil into []) pairs) (update :auto-map (fnil into []) pairs))
    step))

(defn through-intermediate
  "Carry existing atom pairs through a uniquely matched intermediate atom."
  [document original upstream downstream]
  (when-let [pairs (seq (reactions/mapped-pairs original))]
    (let [into-middle (into {} (suggest document upstream))
          out-of-middle (into {} (suggest document downstream))
          left-counts (frequencies (map first pairs))
          right-counts (frequencies (map second pairs))
          ;; Both proposed pairs must compose to the original, unique pair.
          paths (into [] (keep (fn [[a b]]
                                (when-let [middle (into-middle a)]
                                  (when (and (= b (out-of-middle middle)) (= 1 (left-counts a) (right-counts b)))
                                    [a middle b])))) pairs)]
      {:upstream (mapv (fn [[a middle _]] [a middle]) paths)
       :downstream (mapv (fn [[_ middle b]] [middle b]) paths)
       :unresolved (- (count pairs) (count paths))})))
