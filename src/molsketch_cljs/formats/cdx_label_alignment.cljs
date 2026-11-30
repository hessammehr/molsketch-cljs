(ns molsketch-cljs.formats.cdx-label-alignment
  (:require [clojure.string :as str]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(def tag-prefix "/molsketch/stacked-atom-label/")
(def ^:private prefix-bytes (text/utf8 tag-prefix))
(def ^:private centre-prefix "/molsketch/centred-abbreviation/")
(def ^:private centre-bytes (text/utf8 centre-prefix))

(defn tag-name? [name] (some #(str/starts-with? name %) [tag-prefix centre-prefix]))
(defn- starts-with-bytes? [prefix bytes] (= prefix (vec (take (count prefix) bytes))))
(defn tag-bytes? [bytes] (some #(starts-with-bytes? % bytes) [prefix-bytes centre-bytes]))

(defn- marker? [prefix object]
  (and (= 0x8011 (:tag object)) (starts-with-bytes? prefix (get-in object [:properties 0x8]))))

(defn- formula-fingerprint [document id]
  (let [{:keys [elem charge isotope radical]} (get-in document [:nodes id])]
    (hash [elem (or charge 0) (or isotope 0) (or radical 0) (m/hydrogens document id)
           (apply str (map :text (drawing/atom-runs document id)))])))

(defn- offset [document id neighbour]
  (let [position #(get-in document [:nodes % :pos])]
    (mapv #(js/Math.round (* 100 %)) (v/displacement (position id) (position neighbour)))))

(defn- bond-offsets [document id]
  (sort (map #(offset document id %) (m/neighbours document id))))

(defn- alignment [document id]
  (when (some #(pos? (bit-and 96 (:face % 0))) (drawing/atom-runs document id))
    (let [{:keys [style alignment]} (drawing/label-layout document id)]
      (when (:line-origins style) alignment))))

(defn- marker [name]
  {:tag 0x8011 :id 0 :children []
   :properties {0x8 (text/utf8 name) 0xd00 [3 0] 0xd04 [1]}})

(defn- encode-offsets [offsets] (str/join "/" (mapcat identity offsets)))
(defn- decode-offsets [offsets] (partition 2 (map js/Number (str/split offsets #"/"))))

(defn- close-offset? [[x y] [a b]]
  (and (<= (abs (- x a)) 1) (<= (abs (- y b)) 1)))

(defn- same-offsets? [saved current]
  (and (= (count saved) (count current))
       (every? (fn [point] (some #(close-offset? point %) current)) saved)))

(defn- tag-value [prefix object]
  (let [[tag & others] (filter #(marker? prefix %) (:children object))]
    (when (and tag (empty? others))
      (apply str (map char (drop (count prefix) (get-in tag [:properties 0x8])))))))

(defn- saved-stack [object document id node]
  (when-let [raw (and (not (#{:above :below} (:label-alignment node))) (tag-value prefix-bytes object))]
    (let [[_ side fingerprint offsets] (re-matches #"(above|below)/(-?[0-9]{1,10})/((?:-?[0-9]{1,9}/-?[0-9]{1,9})(?:/-?[0-9]{1,9}/-?[0-9]{1,9})*)" raw)]
      (when (and fingerprint (= fingerprint (str (formula-fingerprint document id)))
                 (same-offsets? (decode-offsets offsets) (bond-offsets document id)))
        (keyword side)))))

(defn- abbreviation-attachments [document id]
  (let [ports (get-in document [:nodes id :abbreviation :ports])
        external (m/incident-bonds document id)
        indexed (into {} (map (juxt #(m/bond-port % id) identity)) external)]
    (when (and (< 1 (count ports)) (= (count ports) (count external))
               (= (set (range (count ports))) (set (keys indexed))))
      (mapv (fn [index] (first (remove #{id} (m/ends (indexed index))))) (range (count ports))))))

(defn- centre-fingerprint [document id rendered]
  (let [{:keys [nodes ports]} (get-in document [:nodes id :abbreviation])]
    (hash [rendered (mapv (fn [{:keys [atom]}]
                           (let [{:keys [elem charge isotope radical]} (nodes atom)]
                             [elem (or charge 0) (or isotope 0) (or radical 0)])) ports)])))

(defn- saved-centre? [object document id node]
  (when-let [raw (tag-value centre-bytes object)]
    (when-let [attachments (abbreviation-attachments document id)]
      (let [[_ fingerprint offsets] (re-matches #"(-?[0-9]{1,10})/((?:-?[0-9]{1,9}/-?[0-9]{1,9})(?:/-?[0-9]{1,9}/-?[0-9]{1,9})+)" raw)]
        (when (= fingerprint (str (centre-fingerprint document id (:label node))))
          (let [saved (decode-offsets offsets)]
            ;; The attachment order distinguishes the two ends of an asymmetric linker.
            (and (= (count saved) (count attachments))
                 (every? true? (map close-offset? saved (map #(offset document id %) attachments))))))))))

(defn- clear-cached-label [node]
  (dissoc node :label-pos :label-box :label-reverse?))

(defn restore [tree document]
  (reduce-kv (fn [document id node]
               (let [object (get-in tree (:cdx-path node))]
                 (if (saved-centre? object document id node)
                   (assoc-in document [:nodes id]
                             (-> (clear-cached-label node)
                                 (assoc :label-anchor :middle :label-alignment :center)
                                 (update :style dissoc :line-height)))
                   (if-let [side (saved-stack object document id node)]
                     (assoc-in document [:nodes id] (assoc (clear-cached-label node) :label-anchor :start :label-alignment side))
                     document)))) document (:nodes document)))

(defn- authored-centre? [document id]
  (when (< 1 (count (get-in document [:nodes id :abbreviation :ports])))
    (let [{:keys [anchor alignment]} (drawing/label-layout document id)]
      (and (= :center alignment) (= "middle" anchor)))))

(defn- centre-marker [document id]
  (when (authored-centre? document id)
    (when-let [attachments (abbreviation-attachments document id)]
      (let [rendered (apply str (map :text (drawing/atom-runs document id)))]
        (marker (str centre-prefix (centre-fingerprint document id rendered) "/"
                     (encode-offsets (map #(offset document id %) attachments))))))))

(defn write [tree document]
  (letfn [(visit [object]
            (update object :children
                    (fn [children]
                      (if (and (= 0x8004 (:tag object)) (get-in document [:nodes (:id object)]))
                        (let [id (:id object)
                              side (alignment document id)
                              neighbours (when side (bond-offsets document id))
                              centre (centre-marker document id)]
                          (cond-> (into [] (comp (remove #(and (= 0x8011 (:tag %)) (tag-bytes? (get-in % [:properties 0x8]))))
                                                (map visit)) children)
                            (and side (seq neighbours))
                            (conj (marker (str tag-prefix (name side) "/" (formula-fingerprint document id) "/" (encode-offsets neighbours))))
                            centre (conj centre)))
                        (mapv visit children)))))]
    (visit tree)))

(defn warnings [document]
  (cond-> []
    (some (partial alignment document) (keys (:nodes document)))
    (conj "ChemDraw can reflow stacked atom labels. Molsketch restores the saved orientation when the formula and bond directions match. SVG keeps the displayed layout.")
    (some atoms/literal-label-runs (vals (:nodes document)))
    (conj "ChemDraw can discard an atom's identity behind a custom label and move its text. Editable SVG keeps the atom and label.")))

(defn centre-warning [document]
  (let [nodes (:nodes document)]
    (when (some (fn [[id node]]
                  (and (< 1 (count (:label node)))
                       (seq (get-in node [:abbreviation :ports]))
                       (< 1 (count (m/neighbours document id)))
                       (= "middle" (:anchor (drawing/label-layout document id))))) nodes)
      (str "ChemDraw 18 can shift centred abbreviations with multiple attachments or stack their text. "
           (when (some #(and (authored-centre? document %) (abbreviation-attachments document %)) (keys nodes))
             "Molsketch restores saved centring when the label and its attachments match. ")
           "Editable SVG retains their layout."))))
