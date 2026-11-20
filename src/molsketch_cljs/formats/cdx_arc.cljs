(ns molsketch-cljs.formats.cdx-arc
  (:require [clojure.string :as str]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.util :as v]))

(def tag-prefix "/molsketch/arrow-arc/")
(def tag-prefix-bytes (text/utf8 tag-prefix))
(defn tag-name? [name] (str/starts-with? name tag-prefix))
(defn tag-bytes? [data] (= tag-prefix-bytes (vec (take (count tag-prefix-bytes) data))))
(defn tagged? [object] (and (= 0x8011 (:tag object)) (tag-bytes? (get-in object [:properties 0x8]))))

(def axis-keys [:center :major :minor])

(defn- native-point? [point]
  (and (= 2 (count point)) (every? #(<= -32768 % (- 32768 (/ 1 65536))) point)))

(defn- fitting-frame [{:keys [center] :as arc}]
  (when (and arc (native-point? center))
    ;; Reversing both axes represents the same ellipse with a shifted phase.
    (first (filter #(every? native-point? ((juxt :major :minor) %))
                   [arc (reduce (fn [arc key]
                                  (update arc key #(v/translate center (v/displacement % center))))
                                arc [:major :minor])]))))

(defn native-arc [{:keys [arc] :as arrow}]
  (when-let [angle (:angle arc)]
    (let [rounded (/ (js/Math.round (* 10 angle)) 10)]
      (when (< 0 (abs rounded) 360)
        (fitting-frame (if (= rounded angle) arc (arrows/fit-arc-sweep arrow rounded)))))))

(defn- midpoint [arrow] (curves/point (arrows/path arrow) 0.5))

(defn- compact-ellipse [{:keys [from to] :as arrow} sweep]
  (let [half (v/degree-to-radian (/ sweep 2))
        chord-mid (curves/interpolate from to 0.5)
        mid (midpoint arrow)
        across (v/scale (v/displacement chord-mid mid) (/ 1 (- 1 (js/Math.cos half))))
        along (v/scale (v/displacement from to) (/ 1 (* 2 (js/Math.sin half))))
        center (v/translate mid (v/invert across))
        ;; Rotate the parameter axes onto the ellipse's perpendicular principal axes.
        phase (* 0.5 (js/Math.atan2 (* 2 (v/inner-product across along))
                                    (- (v/len-squared across) (v/len-squared along))))
        axis-a (v/translate (v/scale across (js/Math.cos phase)) (v/scale along (js/Math.sin phase)))
        axis-b (v/translate (v/scale across (- (js/Math.sin phase))) (v/scale along (js/Math.cos phase)))
        handedness (js/Math.sign (v/inner-product (arrows/normal axis-a) axis-b))]
    (when-not (zero? handedness)
      {:center center :major (v/translate center axis-a)
       :minor (v/translate center (v/scale axis-b handedness)) :angle (* (- handedness) sweep)})))

(defn- follows-path? [arrow arc]
  (let [sections (partition 2 1 (curves/samples (arrows/path arrow)))
        candidate (curves/samples (arrows/path (assoc arrow :arc arc)))]
    (every? (fn [point] (some (fn [[a b]] (< (v/distance-line-section a b point) 0.02)) sections)) candidate)))

(defn- bounded-circle [{:keys [from to arc] :as arrow}]
  (let [sign (js/Math.sign (:angle arc))
        narrowest (max 1 (js/Math.floor (* 20 (v/radian-to-degree
                                             (js/Math.asin (min 1 (/ (v/distance from to) 65536)))))))]
    (some #(fitting-frame (arrows/fit-arc-sweep (dissoc arrow :arc) (* sign (/ % 10))))
          (range narrowest 901))))

(defn- tag-tree [arrow replacement]
  (let [normalized (m/fit-arrow-ends arrow [[0 0] [1 0]])
        proxy (m/fit-arrow-ends (assoc arrow :arc replacement) [[0 0] [1 0]])
        arc (:arc normalized)
        values (concat [(:angle arc)] (mapcat arc axis-keys) [(get-in proxy [:arc :angle])] (midpoint proxy))]
    {:tag 0x8011 :id 0 :children []
     :properties {0x8 (text/utf8 (str tag-prefix (str/join "/" values))) 0xd00 [3 0] 0xd04 [1]}}))

(defn export-arc [{:keys [from to arc arrow-type] :as arrow}]
  (when (and arc (not (zero? (:angle arc))))
    (when-not (every? native-point? [from to])
      (throw (ex-info "This arrow extends beyond ChemDraw's coordinate range. Save an editable drawing or SVG." {})))
    (if-let [native (native-arc arrow)]
      {:arc native}
      (if-let [replacement (if (= :equilibrium arrow-type)
                             ;; ChemDraw shortens shafts on very eccentric equilibrium ellipses.
                             (bounded-circle arrow)
                             (some (fn [sweep]
                                     (when-let [candidate (fitting-frame (compact-ellipse arrow sweep))]
                                       (when (follows-path? arrow candidate) candidate)))
                                   [4 8 16 32]))]
        {:arc replacement :tag (tag-tree arrow replacement)}
        (throw (ex-info "This arrow exceeds the native curve range. Save an editable drawing or SVG." {}))))))

(defn restore [object {:keys [from to arc] :as arrow}]
  (if-let [tag (when (and from to arc (not= from to)) (first (filter tagged? (:children object))))]
    (let [name (apply str (map char (drop (count tag-prefix-bytes) (get-in tag [:properties 0x8]))))
          values (str/split name #"/" -1)]
      (if (and (= 10 (count values)) (every? #(re-matches #"[+-]?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?" %) values))
        (let [[angle cx cy ax ay bx by sweep mx my :as numbers] (mapv js/Number values)
              source {:from [0 0] :to [1 0] :arc {:angle angle :center [cx cy] :major [ax ay] :minor [bx by]}}
              fit (v/xform-from-to [1 0] (v/displacement from to))
              expected (v/translate from (fit [mx my]))]
          ;; Native translations, rotations and uniform scaling keep the tagged bend valid.
          (if (and (every? js/Number.isFinite numbers) (< 0 (abs angle) 360)
                   (< (abs (- sweep (:angle arc))) 1e-8) (< (v/distance expected (midpoint arrow)) 0.025))
            (assoc arrow :arc (:arc (m/fit-arrow-ends source [from to])))
            arrow))
        arrow))
    arrow))
