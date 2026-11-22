(ns molsketch-cljs.formats.cdx-label-margins
  (:require [clojure.string :as str]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]))

(def ^:private prefix "/molsketch/label-margin/")
(def ^:private prefix-bytes (text/utf8 prefix))

(defn tag-name? [name] (str/starts-with? name prefix))
(defn tag-bytes? [bytes] (= prefix-bytes (vec (take (count prefix-bytes) bytes))))

(defn- mark-name [tag]
  (when (= 0x8011 (:tag tag))
    (let [data (get-in tag [:properties 0x8])]
      (when (tag-bytes? data) (text/decode data 65001)))))

(defn- mark-values [object]
  (keep (fn [tag]
          (when-let [name (mark-name tag)]
            (when-let [[_ original projected] (re-matches #"([^/]+)/([^/]+)" (subs name (count prefix)))]
              (let [values (mapv js/Number [original projected])]
                (when (every? #(and (js/Number.isFinite %) (<= 0 %)) values) values)))))
        (:children object)))

(defn- labelled-bonds [document]
  (keep (fn [[id bond]]
          (let [ends (filter #(seq (drawing/atom-runs document %)) (m/ends bond))]
            (when (seq ends)
              [id (map #(or (get-in bond [:style :margin])
                            (:margin (drawing/style document (get-in document [:nodes %])))) ends)])))
        (:bonds document)))

(defn custom? [document]
  (let [default (:margin (drawing/style document {}))]
    (or (some (fn [[_ margins]] (some #(not= default %) margins)) (labelled-bonds document))
        (some (fn [node]
                (some #(and (some? %) (not= default %))
                      (map #(get-in % [:style :margin]) (vals (get-in node [:abbreviation :bonds])))))
              (vals (:nodes document))))))

(defn- uniform-projection [document]
  (let [bonds (labelled-bonds document)
        [margin :as margins] (distinct (mapcat second bonds))
        default (:margin (drawing/style document {}))]
    (when (and (= 1 (count margins)) (number? margin) (not= default margin)
               (not-any? :abbreviation (vals (:nodes document)))
               (not-any? #(or (:chemical? %) (= :unsupported-chemistry (:kind %))) (:warnings document))
               (every? #(= margin (:margin (drawing/style document (get-in document [:bonds %]))))
                       (map :under (drawing/bond-crossings document))))
      {:ids (into #{} (map first) bonds) :margin margin :default default})))

(defn restore [tree document]
  (let [bonds (filter #(= 0x8005 (:tag %)) (source/objects tree))
        tagged (keep (fn [bond] (when-let [values (seq (mark-values bond))] [(:id bond) values])) bonds)
        [[original projected] & others] (distinct (mapcat second tagged))
        recorded (:margin (drawing/style document {}))]
    ;; ChemDraw rounds CDXML coordinates to hundredths and removes overrides
    ;; equal to the drawing default. A changed native default takes precedence.
    (if (and projected (empty? others) (< (abs (- recorded projected)) 0.0051))
      (reduce (fn [doc id]
                (if (and (contains? (:bonds doc) id) (nil? (get-in doc [:bonds id :style :margin])))
                  (assoc-in doc [:bonds id :style :margin] projected)
                  doc))
              (assoc-in document [:style :margin] original)
              (into (set (map first tagged)) (map first) (labelled-bonds document)))
      document)))

(defn project [tree document]
  (let [{:keys [ids margin default]} (uniform-projection document)
        previous? (some #(some mark-name (:children %)) (source/objects tree))]
    (if (or margin previous?)
      (let [mark {:tag 0x8011 :id 0 :children []
                  :properties {0x8 (text/utf8 (str prefix default "/" margin)) 0xd00 [3 0] 0xd04 [1]}}]
        (letfn [(visit [{:keys [id tag children] :as object}]
                  (cond-> object
                    (seq children) (update :children #(into [] (comp (remove mark-name) (map visit)) %))
                    (and (= tag 0x8005) (contains? ids id)) (update :children (fnil conj []) mark)))]
          (cond-> (-> (visit tree)
                      (assoc-in [:properties 0x808] (cdx/coordinate (or margin (:margin (drawing/style document {}))))))
            margin (assoc :projected-label-margin? true))))
      tree)))
