(ns molsketch-cljs.formats.mol-repeats
  "Map CTfile structural repeating units to linked drawing brackets."
  (:require [clojure.set :as set]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.formats.mol-sgroups :as sgroups]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.repeat-units :as units]
            [molsketch-cljs.util :as v]))

(defn bracket-mark [shape center [from to]]
  (let [axis (v/displacement from to)
        normal (v/scale (arrows/normal axis) (if (= :square shape) (/ 1 12) (/ 1 6)))
        middle (v/scale (v/translate from to) 0.5)]
    (when (<= (v/len axis) 1e-8)
      (throw (ex-info "A repeat bracket has no length" {})))
    {:from from :to to :lip (if (neg? (v/inner-product normal (v/displacement middle center)))
                             (v/invert normal) normal)
     :crossings []}))

(defn attach-crossings [marks shape crossings]
  (let [outlines (mapv #(units/bracket-outline shape %) marks)
        attached (reduce (fn [marks {:keys [axis] :as crossing}]
                           (let [owners (keep-indexed (fn [i outline]
                                                        (when (units/mark-crosses-bond? outline axis) i))
                                                      outlines)]
                             (if (= 1 (count owners))
                               (update-in marks [(first owners) :crossings] conj crossing)
                               (reduced nil))))
                         marks crossings)]
    (when (and attached (every? (comp seq :crossings) attached)) attached)))

(defn valid-pairing? [geometry head-bonds bond-pairs]
  (let [sides (mapv #(set (map :bond (:crossings %))) geometry)]
    (and (or (empty? head-bonds) (some #(set/subset? (set head-bonds) %) sides))
         (every? (fn [[a b]] (not-any? #(and (% a) (% b)) sides)) bond-pairs)
         (or (empty? head-bonds) (every? #(= 1 (count (filter (set head-bonds) %))) bond-pairs)))))

(defn display [document {:keys [atoms shape brackets label connectivity head-bonds bond-pairs]}]
  (let [atoms (set atoms)
        crossings (vec (units/crossing-geometry document atoms))
        shape (or shape :square)
        scale (molfile/scale-factor document)
        point (fn [[x y]] [(* x scale) (* (- y) scale)])
        geometry (if (seq brackets)
                   (let [center (aromatic/center (map #(get-in document [:nodes % :pos]) atoms))
                         marks (mapv #(bracket-mark shape center (mapv point %)) brackets)]
                     (attach-crossings marks shape crossings))
                   (units/layout-brackets document atoms crossings shape))]
    (when-not geometry
      (throw (ex-info "Each crossing bond must meet exactly one repeat bracket" {})))
    (when-not (valid-pairing? geometry head-bonds bond-pairs)
      (throw (ex-info "The repeat correspondence disagrees with its bracket attachments" {})))
    (units/install document (m/molecular-items document atoms) geometry
                   {:shape shape :label (or label "n") :connectivity (or connectivity :either)
                    :head-bonds head-bonds :bond-pairs bond-pairs})))

(defn geometry-matches-links? [document atoms marks shape head-bonds bond-pairs]
  (let [center (aromatic/center (map #(get-in document [:nodes % :pos]) atoms))
        outlines (mapv #(bracket-mark shape center [(:from %) (:to %)]) marks)
        attached (attach-crossings outlines shape (units/crossing-geometry document atoms))]
    (and (= (mapv #(set (map :bond (:crossings %))) attached)
            (mapv #(set (map (comp second first) (m/bracket-crossings %))) marks))
         (valid-pairing? attached head-bonds bond-pairs))))

(defn export-groups [document]
  (let [objects (:objects document)
        scale (molfile/scale-factor document)
        point (fn [[x y]] [(/ x scale) (/ (- y) scale)])]
    (into []
          (keep (fn [[id {:keys [bracket-peers bracket-members repeat-label repeat-connectivity
                                 repeat-head-bonds repeat-bond-pairs] :as mark}]]
                  (when (and (seq (m/bracket-crossings mark)) (seq bracket-peers) (= id (apply min bracket-peers)))
                    (let [marks (mapv objects (sort bracket-peers))
                          links (vec (mapcat m/bracket-crossings marks))
                          shapes (set (map :bracket-type marks))
                          shape (if (= #{:round} shapes) :round :square)
                          atoms (into #{} (keep (fn [[kind id]] (when (= kind :nodes) id))) bracket-members)]
                      (when (and (every? some? marks) (= 2 (count marks))
                                 (sgroups/display-label? repeat-label)
                                 (m/repeat-links-current? document bracket-members links)
                                 (geometry-matches-links? document atoms marks shape repeat-head-bonds repeat-bond-pairs))
                        {:type "SRU" :bracket-id id :atoms atoms :bonds (into #{} (map (comp second first)) links)
                         :label repeat-label :connectivity (or repeat-connectivity :head-to-tail)
                         :shape shape
                         :shape-changed? (not (#{#{:square} #{:round}} shapes))
                         :brackets (mapv (fn [{:keys [from to]}] [(point from) (point to)]) marks)
                         :head-bonds repeat-head-bonds :bond-pairs repeat-bond-pairs
                         :items (m/molecular-items document atoms)})))))
          (sort-by key objects))))

(defn represented? [document groups]
  (let [expected (frequencies (map :items (filter #(= :bracketed-group (:feature %)) (:warnings document))))
        retained (frequencies (map :items groups))
        marks (into #{} (keep (fn [[id mark]]
                                (when (seq (m/bracket-crossings mark))
                                  (apply min (or (seq (:bracket-peers mark)) [id])))))
                    (:objects document))]
    (and (= marks (set (map :bracket-id groups)))
         (every? (fn [[members count]] (<= count (get retained members 0))) expected))))
