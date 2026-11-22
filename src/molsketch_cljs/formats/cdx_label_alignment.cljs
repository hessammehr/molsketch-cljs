(ns molsketch-cljs.formats.cdx-label-alignment
  (:require [clojure.string :as str]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(def tag-prefix "/molsketch/stacked-atom-label/")
(def ^:private prefix-bytes (text/utf8 tag-prefix))

(defn tag-name? [name] (str/starts-with? name tag-prefix))
(defn tag-bytes? [bytes] (= prefix-bytes (vec (take (count prefix-bytes) bytes))))

(defn- marker? [object]
  (and (= 0x8011 (:tag object)) (tag-bytes? (get-in object [:properties 0x8]))))

(defn- formula-fingerprint [document id]
  (let [{:keys [elem charge isotope radical]} (get-in document [:nodes id])]
    (hash [elem (or charge 0) (or isotope 0) (or radical 0) (m/hydrogens document id)
           (apply str (map :text (drawing/atom-runs document id)))])))

(defn- bond-offsets [document id]
  (let [position #(get-in document [:nodes % :pos])]
    (sort (map (fn [neighbour]
                 (mapv #(js/Math.round (* 100 %)) (v/displacement (position id) (position neighbour))))
               (m/neighbours document id)))))

(defn- alignment [document id]
  (when (some #(pos? (bit-and 96 (:face % 0))) (drawing/atom-runs document id))
    (let [{:keys [style alignment]} (drawing/label-layout document id)]
      (when (:line-origins style) alignment))))

(defn- marker [document id alignment]
  (let [offsets (str/join "/" (mapcat identity (bond-offsets document id)))
        name (str tag-prefix (name alignment) "/" (formula-fingerprint document id) "/" offsets)]
    {:tag 0x8011 :id 0 :children []
     :properties {0x8 (text/utf8 name) 0xd00 [3 0] 0xd04 [1]}}))

(defn- same-offsets? [saved current]
  (and (= (count saved) (count current))
       (every? (fn [[x y]] (some (fn [[a b]] (and (<= (abs (- x a)) 1) (<= (abs (- y b)) 1))) current)) saved)))

(defn- saved-alignment [tree document id node]
  (let [[tag & others] (filter marker? (:children (get-in tree (:cdx-path node))))]
    (when (and tag (empty? others) (not (#{:above :below} (:label-alignment node))))
      (let [raw (apply str (map char (drop (count prefix-bytes) (get-in tag [:properties 0x8]))))
            [_ side fingerprint offsets] (re-matches #"(above|below)/(-?[0-9]{1,10})/((?:-?[0-9]{1,9}/-?[0-9]{1,9})(?:/-?[0-9]{1,9}/-?[0-9]{1,9})*)" raw)]
        (when (and fingerprint (= fingerprint (str (formula-fingerprint document id)))
                   (same-offsets? (partition 2 (map js/Number (str/split offsets #"/"))) (bond-offsets document id)))
          (keyword side))))))

(defn restore-stacks [tree document]
  (reduce-kv (fn [document id node]
               (if-let [side (saved-alignment tree document id node)]
                 (update-in document [:nodes id]
                            #(-> % (dissoc :label-pos :label-box :label-reverse?)
                                 (assoc :label-anchor :start :label-alignment side)))
                 document)) document (:nodes document)))

(defn write-stacks [tree document]
  (letfn [(visit [object]
            (update object :children
                    (fn [children]
                      (if (and (= 0x8004 (:tag object)) (get-in document [:nodes (:id object)]))
                        (let [id (:id object)
                              side (alignment document id)]
                          (cond-> (into [] (comp (remove marker?) (map visit)) children)
                            (and side (seq (m/neighbours document id))) (conj (marker document id side))))
                        (mapv visit children)))))]
    (visit tree)))

(defn warnings [document]
  (when (some (partial alignment document) (keys (:nodes document)))
    ["ChemDraw can reflow stacked atom labels. Molsketch restores the saved orientation when the formula and bond directions match. SVG keeps the displayed layout."]))
