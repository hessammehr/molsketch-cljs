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

(defn- fragment-tokens [object]
  (into #{} (keep (fn [child]
                   (when-let [[_ name fraction] (some->> (token child)
                                                       (re-matches #"fragment/((?:from|to)/[1-9][0-9]{0,9})(?:/([0-9.e+-]+))?"))]
                     [name (some-> fraction js/Number)])))
        (:children object)))

(defn- electron-tokens [object]
  (into #{} (keep #(some->> (token %) (re-matches #"electron/[1-9][0-9]{0,9}/[1-9][0-9]{0,9}")))
        (:children object)))

(defn tagged-electron? [object]
  (or (seq (tokens object)) (seq (electron-tokens object)) (seq (fragment-tokens object))))

(defn electron-owners [tree]
  (let [objects (source/objects tree)
        owners (reduce (fn [index {:keys [tag id] :as object}]
                         (if (= 0x8004 tag)
                           (reduce #(update %1 %2 (fnil conj #{}) id) index (electron-tokens object))
                           index))
                       {} objects)
        dots (group-by (comp first electron-tokens)
                       (filter #(and (= 0x8007 (:tag %)) (= 1 (count (electron-tokens %)))) objects))]
    (into {} (keep (fn [[name [object :as matches]]]
                     (when (and (= 1 (count matches)) (= 1 (count (owners name))))
                       [(:id object) (first (owners name))])))
          dots)))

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
      0x8007 (case (:symbol mark)
               :lone-pair {:item [:nodes atom] :pair-id id}
               :electron {:item [:nodes atom] :electron-id id}
               nil)
      nil)))

(defn- add-anchor [arrow end site]
  (let [{:keys [arrow-type head tail no-go]} arrow]
    (cond-> (assoc-in arrow [:anchors end] site)
      ;; An electron attachment distinguishes a fishhook from a native half head.
      (and (or (:electron-id site) (:electron-id (:fragment-site site))) (= :normal arrow-type)
           (#{:half-left :half-right} head) (= :none tail) (nil? no-go))
      (assoc :arrow-type :fishhook))))

(defn restore [tree document symbol-attachments]
  (let [objects (source/objects tree)
        sites (reduce (fn [index object]
                        (if-let [site (target-site object symbol-attachments)]
                          (reduce #(update %1 %2 (fnil conj #{}) site) index (tokens object))
                          index)) {} objects)
        inner-sites (reduce (fn [index object]
                              (if-let [site (target-site object symbol-attachments)]
                                (reduce (fn [index [name fraction]]
                                          (update index name (fnil conj #{}) (cond-> site (some? fraction) (assoc :fraction fraction))))
                                        index (fragment-tokens object))
                                index)) {} objects)]
    (if (and (empty? sites) (empty? inner-sites)) {:document document}
      (let [arrows (reduce-kv (fn [index id {:keys [kind cdx-path]}]
                                ;; ChemDraw can write a legacy graphic alongside the modern arrow.
                                (if (= :arrow kind)
                                  (reduce #(update %1 %2 (fnil conj #{}) id) index (tokens (get-in tree cdx-path)))
                                  index)) {} (:objects document))]
        (reduce-kv (fn [result token candidates]
                     (if (= 1 (count candidates))
                       (let [id (first candidates)
                             end (if (str/starts-with? token "from/") :from :to)
                             targets (sites token)
                             inside (inner-sites token)
                             inner (when (= 1 (count inside)) (first inside))
                             {[kind target] :item :as site} (when (= 1 (count targets)) (first targets))
                             fraction (when (= kind :bonds)
                                        (bond-fraction document target (get-in document [:objects id end])))
                             compound (assoc site :fragment-site inner)
                             site (cond-> site
                                    (and inner (m/arrow-anchor? document compound)) (assoc :fragment-site inner)
                                    (some? fraction) (assoc :fraction fraction))]
                         (cond
                           (m/arrow-anchor? document site)
                           (update-in result [:document :objects id] add-anchor end site)

                           ;; Expand Label removes the proxy tag and exposes the original site.
                           (and (empty? targets) (m/arrow-anchor? document inner))
                           (-> result
                               (update-in [:document :objects id] add-anchor end inner)
                               (update-in [:expanded-ends id] (fnil conj #{}) end))

                           :else result))
                       result))
                   {:document document} arrows)))))

(defn- tag-tree [token]
  {:tag 0x8011 :id 0 :children []
   :properties {0x8 (text/utf8 (str tag-prefix token)) 0xd00 [3 0] 0xd04 [1]}})

(def entity-kinds {0x8004 :nodes 0x8005 :bonds 0x8008 :objects 0x8021 :objects 0x8027 :objects})

(defn- anchor-target [{:keys [item pair-id electron-id]}]
  (cond
    pair-id [:pairs (second item) pair-id]
    electron-id [:electrons (second item) electron-id]
    :else item))

(defn write-tags [tree document baseline]
  (let [electron-tags (for [[atom node] (sort-by key (:nodes document))
                            {:keys [electron-id]} (:chemical-symbols node) :when electron-id]
                        [[:nodes atom] [:electrons atom electron-id] (str "electron/" atom "/" electron-id)])
        anchor-tags? (some :anchors (concat (vals (:objects document)) (vals (:objects baseline))))
        old-electron-tags? (some #(some :electron-id (:chemical-symbols %)) (vals (:nodes baseline)))]
    (if-not (or (seq electron-tags) anchor-tags? old-electron-tags?) tree
      (let [reaction-arrows (into #{} (mapcat :arrows) (mapcat val (:schemes document)))
            sites (reduce (fn [index [atom dot token]]
                            (-> index (update atom (fnil conj []) token) (update dot (fnil conj []) token)))
                          {} electron-tags)
            tags (reduce (fn [index [id {:keys [anchors] :as arrow}]]
                           (let [standalone? (and (seq anchors) (not (reaction-arrows id)))
                                 index (cond-> index
                                         standalone? (update [:objects id] (fnil conj []) "standalone")
                                         (and standalone? (= 1 (count anchors)))
                                         (update [:objects id] conj (placement-token arrow)))]
                             (reduce (fn [index [end {:keys [item fragment-site] :as anchor}]]
                                       (let [token (str (name end) "/" id)]
                                         (cond-> (-> index (update [:objects id] (fnil conj []) token)
                                                     (update (anchor-target anchor) (fnil conj []) token))
                                           fragment-site
                                           (update [:fragment (second item) (anchor-target fragment-site)] (fnil conj [])
                                                   (str "fragment/" token
                                                        (when-let [fraction (:fraction fragment-site)] (str "/" fraction)))))))
                                     index (sort-by key anchors))))
                         sites (sort-by key (:objects (m/retain-arrow-anchors document))))]
        (letfn [(visit [{:keys [tag id children anchor-site] :as object}]
                  (let [kind (if (and (= 0x8002 tag) (get-in document [:objects id])) :objects (entity-kinds tag))
                        new (tags (or anchor-site [kind id]))]
                    (cond-> object
                      (or (seq children) (seq new))
                      (assoc :children (into (into [] (comp (remove anchor-tag?) (map visit)) children)
                                             (map tag-tree) new)))))]
          (visit tree))))))
