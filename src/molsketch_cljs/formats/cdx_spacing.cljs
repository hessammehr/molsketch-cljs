(ns molsketch-cljs.formats.cdx-spacing
  (:require [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(def tag-prefix "/molsketch/bond-point-spacing/")
(def ^:private tag-prefix-bytes (text/utf8 tag-prefix))

(defn tag-name? [name] (str/starts-with? name tag-prefix))
(defn tag-bytes? [data] (= tag-prefix-bytes (vec (take (count tag-prefix-bytes) data))))

(defn- spacing-tag? [object]
  (and (= 0x8011 (:tag object)) (tag-bytes? (get-in object [:properties 0x8]))))

(defn- nonnegative-number [value]
  (when (and value (not= "-" value))
    (let [number (js/Number value)]
      (when (and (js/Number.isFinite number) (<= 0 number)) number))))

(defn restore [bond style]
  (let [tags (when (= 0x8005 (:tag bond)) (filter spacing-tag? (:children bond)))
        property (get-in bond [:properties 0x804])]
    (if (and (= 1 (count tags)) property (nil? (:bond-spacing-abs style)))
      (let [bytes (get-in (first tags) [:properties 0x8])
            raw-tag (apply str (map char (drop (count tag-prefix-bytes) bytes)))
            [_ expected point ratio] (re-matches #"(\d{1,5})/([^/]+)/([^/]+)" raw-tag)
            point-value (nonnegative-number point)
            ratio-value (nonnegative-number ratio)]
        ;; The native percentage is also the fingerprint. Keep an explicit
        ;; spacing edit made in ChemDraw if it no longer matches the tag.
        (if (and expected (= (js/Number expected) (cdx/integer property true))
                 (or (= "-" point) (some? point-value))
                 (or (= "-" ratio) (m/relative-spacing? ratio-value)))
          (cond-> (dissoc style :bond-spacing)
            point-value (assoc :bond-spacing-abs point-value)
            ratio-value (assoc :bond-spacing ratio-value))
          style))
      style)))

(defn- spacing-tag [native {:keys [bond-spacing-abs bond-spacing]}]
  (let [token (str native "/" (or bond-spacing-abs "-") "/"
                   (if (m/relative-spacing? bond-spacing) bond-spacing "-"))]
    {:tag 0x8011 :id 0 :children []
     :properties {0x8 (text/utf8 (str tag-prefix token)) 0xd00 [3 0] 0xd04 [1]}}))

(defn- rounded-relative? [{:keys [bond-spacing bond-spacing-abs]}]
  (and (nil? bond-spacing-abs) (m/relative-spacing? bond-spacing)
       (> (abs (- bond-spacing (/ (js/Math.round (* 1000 bond-spacing)) 1000))) 1e-12)))

(defn preserve-relative
  "Store the full local percentage beside the rounded native property."
  [object {:keys [bond-spacing] :as style}]
  (if (rounded-relative? style)
    (update object :children conj (spacing-tag (js/Math.round (* 1000 bond-spacing)) style))
    object))

(defn point-bonds [document]
  (into {} (keep (fn [[id bond]]
                   (when (> (:order bond 1) 1)
                     (let [{gap :bond-spacing-abs width :line-width} (drawing/style document bond)]
                       (when (some? gap)
                         (let [length (apply v/distance (map #(get-in document [:nodes % :pos]) (m/ends bond)))
                               units (when (> length 1e-8) (js/Math.round (/ (* 1000 gap) length)))]
                           [id {:native (when (some? units) (max 0 (min 32767 units)))
                                :limited? (or (nil? units) (> units 32767) (< gap (* 2.5 width)))}]))))))
        (:bonds document)))

(defn encoded? [tree]
  (some spacing-tag? (tree-seq #(seq (:children %)) :children tree)))

(defn warnings [document tree]
  (let [bonds (point-bonds document)]
    (cond-> []
      (seq bonds)
      (conj (if (encoded? tree)
              "Absolute bond spacing uses per-bond percentages in ChemDraw. Molsketch restores the point settings on reopen."
              "Absolute bond spacing is retained as source format data. ChemDraw 18 can display these gaps differently. Use SVG for the exact artwork."))
      (some :limited? (vals bonds))
      (conj "Some point gaps fall outside ChemDraw's supported range. Use SVG for the exact artwork.")
      (some (comp rounded-relative? :style)
            (abbreviations/chemical-bonds document))
      (conj "ChemDraw rounds local bond-spacing percentages. Molsketch restores their full precision on reopen.")
      (some (fn [node]
              (some #(and (> (:order % 1) 1)
                          (:bond-spacing-abs (drawing/style document %)))
                    (vals (get-in node [:abbreviation :bonds])))) (vals (:nodes document)))
      (conj "ChemDraw can display point spacing differently on bonds inside expanded abbreviations."))))

(defn- original-spacing [properties {:keys [bond-spacing bond-spacing-abs]}]
  (cond-> (dissoc properties 0x804 0x822)
    (m/relative-spacing? bond-spacing) (assoc 0x804 (cdx/bytes (* 1000 bond-spacing) 2))
    (some? bond-spacing-abs) (assoc 0x822 (cdx/coordinate bond-spacing-abs))))

(defn write-bonds [tree document]
  (let [bonds (:bonds document)
        points (point-bonds document)]
    (if (and (empty? points) (not-any? (comp rounded-relative? :style) (vals bonds)) (not (encoded? tree)))
      tree
      (letfn [(visit [{:keys [tag id children] :as object}]
                (if-let [bond (when (= tag 0x8005) (bonds id))]
                  (let [native (get-in points [id :native])
                        tags? (some spacing-tag? children)
                        object (if tags? (update object :children #(filterv (complement spacing-tag?) %)) object)]
                    (if (some? native)
                      ;; ChemDraw 18 needs the local absolute field absent to
                      ;; render the percentage. The drawing default stays in place.
                      (-> object
                          (update :properties #(-> % (dissoc 0x822) (assoc 0x804 (cdx/bytes native 2))))
                          (update :children conj (spacing-tag native (:style bond))))
                      (preserve-relative (if tags? (update object :properties original-spacing (:style bond)) object)
                                         (:style bond))))
                  (cond-> object (seq children) (update :children #(mapv visit %)))))]
        (visit tree)))))
