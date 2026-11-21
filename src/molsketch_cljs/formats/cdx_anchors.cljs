(ns molsketch-cljs.formats.cdx-anchors
  (:require [clojure.string :as str]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(def tag-prefix "/molsketch/arrow-anchor/")
(def tag-prefix-bytes (text/utf8 tag-prefix))
(def ^:private standalone-bytes (text/utf8 (str tag-prefix "standalone")))

(defn tag-name? [name] (str/starts-with? name tag-prefix))
(defn tag-bytes? [data] (= tag-prefix-bytes (vec (take (count tag-prefix-bytes) data))))

(defn- anchor-tag? [object]
  (and (= 0x8011 (:tag object)) (tag-bytes? (get-in object [:properties 0x8]))))

(defn standalone-marked? [object]
  (some #(and (= 0x8011 (:tag %)) (= standalone-bytes (get-in % [:properties 0x8])))
        (:children object)))

(defn- token [child]
  (when (anchor-tag? child)
    (apply str (map char (drop (count tag-prefix-bytes) (get-in child [:properties 0x8]))))))

(defn- tokens [object]
  (into #{} (keep #(some->> (token %) (re-matches #"(?:from|to)/[1-9][0-9]{0,9}")))
        (:children object)))

(defn- placement-token [{:keys [from to]}]
  (str "standalone/" (str/join "/" (map #(js/Math.round (* 100 %)) (concat from to)))))

(defn same-standalone-placement? [object {:keys [from to]}]
  (let [[recorded & others] (into #{} (comp (keep token)
                                           (keep #(second (re-matches #"standalone/(-?[0-9]{1,12}(?:/-?[0-9]{1,12}){3})" %))))
                                  (:children object))
        current (concat from to)]
    (when (and recorded (empty? others) (= 4 (count current)))
      (every? #(<= % 0.015)
              (map (fn [saved current] (abs (- (/ (js/Number saved) 100) current)))
                   (str/split recorded #"/") current)))))

(defn- bond-fraction [document id point]
  (let [[a b] (mapv #(get-in document [:nodes % :pos]) (m/ends (get-in document [:bonds id])))
        axis (when (and a b) (v/displacement a b))
        size (when axis (v/len-squared axis))]
    (when (and size (> size 1e-12))
      (max 0 (min 1 (/ (v/inner-product axis (v/displacement a point)) size))))))

(defn- target-site [{:keys [id tag]} symbol-attachments]
  (let [{:keys [atom mark]} (when (= 0x8007 tag) (symbol-attachments id))]
    (case tag
      0x8004 {:item [:nodes id]}
      0x8005 {:item [:bonds id]}
      0x8007 (when (= :lone-pair (:symbol mark)) {:item [:nodes atom] :pair-id id})
      nil)))

(defn restore [tree document symbol-attachments]
  (let [sites (reduce (fn [index object]
                        (if-let [site (target-site object symbol-attachments)]
                          (reduce #(update %1 %2 (fnil conj #{}) site) index (tokens object))
                          index)) {} (source/objects tree))]
    (if (empty? sites) document
      (let [arrows (reduce-kv (fn [index id {:keys [kind cdx-path]}]
                                ;; ChemDraw can write a legacy graphic alongside the modern arrow.
                                (if (= :arrow kind)
                                  (reduce #(update %1 %2 (fnil conj #{}) id) index (tokens (get-in tree cdx-path)))
                                  index)) {} (:objects document))]
        (reduce-kv (fn [doc token candidates]
                     (let [targets (sites token)]
                       (if (and (= 1 (count candidates)) (= 1 (count targets)))
                         (let [id (first candidates)
                               end (if (str/starts-with? token "from/") :from :to)
                               {[kind target :as item] :item :as site} (first targets)
                               fraction (when (= kind :bonds) (bond-fraction doc target (get-in doc [:objects id end])))]
                           (if (and (get-in doc item) (or (= :nodes kind) (some? fraction)))
                             (assoc-in doc [:objects id :anchors end] (cond-> site fraction (assoc :fraction fraction)))
                             doc))
                         doc))) document arrows)))))

(defn- tag-tree [token]
  {:tag 0x8011 :id 0 :children []
   :properties {0x8 (text/utf8 (str tag-prefix token)) 0xd00 [3 0] 0xd04 [1]}})

(def entity-kinds {0x8004 :nodes 0x8005 :bonds 0x8008 :objects 0x8021 :objects 0x8027 :objects})

(defn write-tags [tree document baseline]
  (if-not (some :anchors (concat (vals (:objects document)) (vals (:objects baseline)))) tree
    (let [reaction-arrows (into #{} (mapcat :arrows) (mapcat val (:schemes document)))
          tags (reduce (fn [index [id {:keys [anchors] :as arrow}]]
                         (let [standalone? (and (seq anchors) (not (reaction-arrows id)))
                               index (cond-> index
                                       standalone? (update [:objects id] (fnil conj []) "standalone")
                                       (and standalone? (= 1 (count anchors)))
                                       (update [:objects id] conj (placement-token arrow)))]
                           (reduce (fn [index [end {:keys [item pair-id]}]]
                                     (let [token (str (name end) "/" id)
                                           target (if pair-id [:pairs (second item) pair-id] item)]
                                       (-> index (update [:objects id] (fnil conj []) token)
                                           (update target (fnil conj []) token))))
                                   index (sort-by key anchors))))
                       {} (sort-by key (:objects (m/retain-arrow-anchors document))))]
      (letfn [(visit [{:keys [tag id children pair-site] :as object}]
                (let [kind (if (and (= 0x8002 tag) (get-in document [:objects id])) :objects (entity-kinds tag))
                      new (tags (or pair-site [kind id]))]
                  (cond-> object
                    (or (seq children) (seq new))
                    (assoc :children (into (into [] (comp (remove anchor-tag?) (map visit)) children)
                                           (map tag-tree) new)))))]
        (visit tree)))))
