(ns molsketch-cljs.alternative-groups
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.util :as v]))

(defn- terminal-placeholder? [document id]
  (let [node (get-in document [:nodes id])
        [bond & other] (m/incident-bonds document id)]
    (and node bond (empty? other) (= 1 (:order bond 1)) (= :solid (:display bond :solid))
         (not (m/dative-bond? bond))
         (= :C (:elem node :C))
         (or (nil? (:label node)) (= "R" (:label node) (:generic-nickname node)))
         (not-any? node [:abbreviation :charge :isotope :radical :hydrogen-count :valence :mass-difference
                         :stereo-group :mol-parity :atom-map :attachment-point]))))

(defn- reserved-atoms [document]
  (into (into #{} (mapcat m/step-atoms) (mapcat val (:schemes document)))
        (concat (mapcat :queries (:alternative-definitions document))
                (m/selection-nodes document (mapcat :items (:alternative-definitions document)))
                (m/selection-nodes document (keys (groups/parent-index (:groups document))))
                (m/selection-nodes document (mapcat :items (filter #(or (:chemical? %) (= :unsupported-chemistry (:kind %)))
                                                                   (:warnings document))))
                (keep (fn [[id node]] (when (m/attachment-point? node) id)) (:nodes document)))))

(defn query-site? [document id]
  (and (terminal-placeholder? document id)
       (not-any? (reserved-atoms document) (m/component document id))))

(defn alternative-sites [document query]
  (let [reserved (conj (reserved-atoms document) query)
        stereo (m/correlated-stereo-groups document)]
    (into {}
          (for [atoms (m/components document)
                :when (and (not-any? reserved atoms)
                           (every? #(or (not-any? atoms %) (set/subset? % atoms)) stereo))
                id atoms :when (terminal-placeholder? document id)]
            [id atoms]))))

(defn next-name [document]
  (let [used (into #{} (keep #(get-in document (conj (:title %) :text))) (:alternative-definitions document))]
    (first (remove used (map #(str "R" %) (iterate inc 1))))))

(defn frame-layout [document title atoms]
  (let [[left top right bottom] (drawing/bounds document atoms [])
        {:keys [font-size]} (drawing/style document title)
        pad (* font-size 0.5)
        seam (- top pad)
        pos [left (- seam pad)]
        [_ [name-right _]] (typography/bounds (drawing/style document title) title [{:text (:text title)}] pos)
        l (- left pad) r (+ (max right name-right) pad)]
    {:pos pos :frames [[l (- seam font-size pad) r seam] [l seam r (+ bottom pad)]]}))

(defn preview [document query ports name]
  (let [query-node (get-in document [:nodes query])
        document (assoc-in document [:nodes query]
                           (-> query-node
                               (dissoc :label-pos :label-box :label-anchor :label-reverse? :replace-source-atom?)
                               (assoc :label name :generic-nickname "R"
                                      :label-runs (mapv #(assoc % :formula? true) (drawing/formula-runs name)))))
        document (reduce (fn [doc id]
                           (update-in doc [:nodes id]
                                      #(-> % (dissoc :label :generic-nickname :label-runs :label-pos :label-box
                                                      :replace-source-atom?)
                                           (assoc :attachment-point 1))))
                         document ports)]
    (if (empty? ports)
      {:document document}
      (let [atoms (into #{} (mapcat #(m/component document %)) ports)
            title [:objects (m/next-id document)]
            caption {:kind :text :text name}
            {:keys [pos frames]} (frame-layout document caption atoms)
            definition {:title title :items (conj (m/molecular-items document atoms) title)
                        :queries #{query} :frames (mapv #(v/offset-box % (v/invert pos)) frames)}]
        {:document (-> document
                       (assoc-in title (assoc caption :pos pos))
                       (update :alternative-definitions (fnil conj []) definition))
         :title title}))))

(defn define-group [document query ports name]
  (let [sites (alternative-sites document query)
        fragments (map sites ports)
        name (or name (next-name document))]
    (when-not (query-site? document query)
      (throw (ex-info "Choose a terminal carbon or R on the query molecule" {:atom query})))
    (when-not (and (<= 2 (count ports)) (every? some? fragments) (apply distinct? fragments))
      (throw (ex-info "Choose one terminal carbon or R on each of at least two separate alternatives" {:ports ports})))
    (when-not (and (string? name) (re-matches #"R[1-9][0-9]*" name)
                   (not-any? #(= name (get-in document (conj (:title %) :text))) (:alternative-definitions document)))
      (throw (ex-info "Choose a unique R-group name, such as R1" {:name name})))
    (preview document query ports name)))

(defn update-title [document {:keys [title queries]} caption]
  (let [name (captions/text (captions/editing-runs caption))
        old-name (get-in document (conj title :text))
        document (assoc-in document title caption)
        updated (if (= name old-name) document
                  (reduce (fn [doc id]
                            (let [{:keys [label-runs replace-source-atom?] :as node} (get-in doc [:nodes id])]
                              (if (and node (not replace-source-atom?))
                                (let [first-run (first label-runs)
                                      runs (if (:formula? first-run)
                                             (mapv (fn [run]
                                                     (-> (merge first-run run)
                                                         (update :face #(bit-or (bit-and (:face first-run 0) 31) %))))
                                                   (drawing/formula-runs name))
                                             (captions/change-text label-runs name))]
                                  (assoc-in doc [:nodes id] (-> node (assoc :label name :label-runs runs) (dissoc :label-box))))
                                doc))) document queries))
        style (drawing/style updated caption)
        [[left _] [right _]] (typography/bounds style caption (captions/editing-runs caption) [0 0])
        pad (* (:font-size style) 0.5)]
    (when (str/blank? name) (throw (ex-info "Enter a name for the R-group" {})))
    (update updated :alternative-definitions
            (fn [definitions]
              (mapv (fn [definition]
                      (cond-> definition
                        (= title (:title definition))
                        (update :frames #(mapv (fn [box] (-> box (update 0 min (- left pad))
                                                              (update 2 max (+ right pad)))) %)))) definitions)))))
