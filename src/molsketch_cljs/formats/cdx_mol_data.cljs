(ns molsketch-cljs.formats.cdx-mol-data
  "Keep CTfile data assignments alongside the editable captions ChemDraw displays."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.pick-bounds :as pick]
            [molsketch-cljs.util :as v]))

(def ^:private prefix "/molsketch/mol-data/1/")
(def ^:private prefix-bytes (text/utf8 prefix))
(def ^:private kinds {0x8004 :nodes 0x8005 :bonds 0x8006 :objects})

(defn tag-name? [name] (str/starts-with? name prefix))
(defn tag-bytes? [bytes] (= prefix-bytes (vec (take (count prefix-bytes) bytes))))

(defn- marker? [{:keys [tag properties]}]
  (and (= tag 0x8011) (tag-bytes? (get properties 0x8))))

(defn- item [{:keys [id tag]}]
  (when-let [kind (kinds tag)]
    (when (pos? id) [kind id])))

(defn- caption-token [token]
  (when-let [[_ key atoms bonds placement encoded] (re-matches #"t/([1-9][0-9]{0,9})/([0-9]{1,9})/([0-9]{1,9})/(r|p)/(.+)" token)]
    (try
      [key {:atoms (js/Number atoms) :bonds (js/Number bonds) :relative? (= placement "r")
            :field (js/decodeURIComponent encoded)}]
      (catch :default _ nil))))

(defn- collect-tags [tree document]
  (reduce (fn [groups [[kind id :as item] token]]
            (if (= :objects kind)
              (if-let [[key basis] (when (= :text (:kind (get-in document item))) (caption-token token))]
                (update-in groups [key :captions] (fnil conj #{}) [id basis]) groups)
              (if-let [[_ role key] (re-matches #"(m|a)/([1-9][0-9]{0,9})" token)]
                (cond
                  (= role "m") (update-in groups [key kind] (fnil conj #{}) id)
                  (= kind :nodes) (update-in groups [key :anchors] (fnil conj #{}) id)
                  :else groups) groups)))
          {}
          (for [object (source/objects tree)
                :let [site (item object)] :when (and site (get-in document site))
                marker (:children object) :when (marker? marker)
                :let [bytes (get-in marker [:properties 0x8])]]
            [site (text/decode (subvec bytes (count prefix-bytes)) 65001)])))

(defn- assignment [{:keys [field atoms relative?] bond-count :bonds} nodes bonds anchors]
  (let [anchor (first anchors)]
    (when (and (seq field) (or (seq nodes) (seq bonds))
               (= atoms (count nodes)) (= bond-count (count bonds))
               (if relative? (and (= 1 (count anchors)) (contains? nodes anchor)) (empty? anchors)))
      (cond-> {:field field :atoms (or nodes #{})}
        (seq bonds) (assoc :bonds bonds)
        relative? (assoc :anchor anchor)))))

;; CDXML re-saves can round both the caption positions and the member positions.
(def ^:private copy-tolerance 0.03)

(defn- member-sites [document kind id]
  (let [atoms (if (= kind :nodes) [id] (m/ends (get-in document [:bonds id])))
        sites (mapv #(get-in document [:nodes % :pos]) atoms)]
    (when (and (seq sites) (every? some? sites))
      {:id id :sites sites :centre (v/box-center (v/points-box sites))})))

(defn- translated-member [index {:keys [sites centre]} delta]
  (let [translated (mapv #(v/translate % delta) sites)
        matches? (fn [points]
                   (and (= (count translated) (count points))
                        (every? #(<= % copy-tolerance) (map v/distance translated points))))
        [match other] (filter #(or (matches? (:sites %)) (matches? (rseq (:sites %))))
                              (pick/nearby index (v/translate centre delta) copy-tolerance))]
    (when-not other (:id match))))

(defn- copy-members [document kind ids shifts expected]
  (when (= (count ids) (* expected (count shifts)))
    (let [members (keep #(member-sites document kind %) ids)
          index (pick/index (fn [{[x y] :centre}] [x y x y]) members)
          families (into [] (keep (fn [member]
                                    (let [copies (mapv #(translated-member index member %) shifts)]
                                      (when (every? some? copies) copies)))) members)]
      ;; Every marked member must belong to exactly one complete copy.
      (when (and (= expected (count families)) (= (count ids) (count (into #{} cat families))))
        (if (seq families) (apply mapv hash-set families) (mapv (constantly #{}) shifts))))))

(defn- copied-assignments [document captions {:keys [nodes bonds anchors]}]
  (let [[_ {:keys [atoms relative?] bond-count :bonds :as basis}] (first captions)
        positions (mapv (fn [[id]] (get-in document [:objects id :pos])) captions)]
    (when (and (every? #(= basis (second %)) captions) (every? some? positions)
               (= (count anchors) (if relative? (count captions) 0)))
      (let [shifts (mapv #(v/displacement (first positions) %) positions)
            nodes-by-copy (copy-members document :nodes nodes shifts atoms)
            bonds-by-copy (copy-members document :bonds bonds shifts bond-count)]
        (when (and nodes-by-copy bonds-by-copy)
          (let [data (mapv #(assignment basis %1 %2 (set/intersection anchors %1)) nodes-by-copy bonds-by-copy)]
            (when (every? some? data) data)))))))

(defn restore [tree document]
  (reduce (fn [doc {:keys [captions nodes bonds anchors] :as group}]
            (if (seq captions)
              (let [ordered (sort-by first captions)
                    data (if (next ordered)
                           (copied-assignments doc ordered group)
                           (when-let [data (assignment (second (first ordered)) nodes bonds anchors)]
                             [data]))]
                (if data
                  (reduce (fn [d [[id] basis]] (assoc-in d [:objects id :mol-data] basis)) doc (map vector ordered data))
                  (update doc :warnings (fnil conj [])
                          {:kind :incomplete-mol-data :items (into #{} (map #(vector :objects (first %))) captions)
                           :message "Kept a MOL data caption whose saved atom or bond assignments are incomplete or ambiguous."})))
              doc))
          document (vals (collect-tags tree document))))

(defn- marker [token]
  {:tag 0x8011 :id 0 :children []
   :properties {0x8 (text/utf8 (str prefix token)) 0xd00 [3 0] 0xd04 [1]}})

(defn- assign [index visible id {:keys [field atoms bonds anchor]}]
  (let [caption [:objects id]
        members (into (mapv #(vector :nodes %) (sort atoms)) (map #(vector :bonds %)) (sort bonds))]
    (if (and (string? field) (seq field) (visible caption) (seq members) (every? visible members)
             (or (nil? anchor) (contains? atoms anchor)))
      (let [token (str "t/" id "/" (count atoms) "/" (count bonds) "/"
                       (if anchor "r/" "p/") (js/encodeURIComponent field))]
        (reduce #(update %1 %2 (fnil conj []) (str "m/" id))
                (cond-> (update index caption (fnil conj []) token)
                  anchor (update [:nodes anchor] (fnil conj []) (str "a/" id)))
                members))
      index)))

(defn write-tags [tree document]
  (let [objects (source/objects tree)
        captions (filter (comp :mol-data val) (:objects document))]
    (if (or (seq captions) (some marker? objects))
      (let [visible (into #{} (keep item) objects)
            tags (reduce (fn [index [id caption]] (assign index visible id (:mol-data caption)))
                         {} (sort-by key captions))]
        (letfn [(visit [object]
                  (let [tokens (tags (item object))]
                    (if (or (seq (:children object)) (seq tokens))
                      (assoc object :children (into (into [] (comp (remove marker?) (map visit)) (:children object))
                                                    (map marker) tokens))
                      object)))]
          (visit tree)))
      tree)))
