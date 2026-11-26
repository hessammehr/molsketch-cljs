(ns molsketch-cljs.formats.ket
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.typography :as typography]))

(defn require! [condition message]
  (when-not condition (throw (ex-info (str "KET: " message) {}))))

(defn check-fields [record fields kind]
  (require! (map? record) (str "Invalid " kind))
  (when-let [unknown (seq (sort (set/difference (set (keys record)) fields)))]
    (require! false (str "Unsupported " kind " fields " (str/join ", " (map name unknown))))))

(defn parse-json [text]
  (js->clj (js/JSON.parse text) :keywordize-keys true))

(defn point [scale location]
  (let [[x y z] (if (map? location) ((juxt :x :y :z) location) location)]
    (require! (and (js/Number.isFinite x) (js/Number.isFinite y) (or (nil? z) (= 0 z)))
              "Expected a finite 2D coordinate")
    [(* scale x) (* (- scale) y)]))

(def atom-fields {:charge :charge :isotope :isotope :radical :radical :mapping :atom-map
                  :explicitValence :valence :implicitHCount :hydrogen-count :stereoParity :mol-parity})

(defn atom-record [scale {:keys [label location] :as record}]
  (check-fields record (into #{:label :location :selected} (keys atom-fields)) "atom")
  (let [element (some-> label keyword)]
    (require! (atoms/element-set element) "Unsupported atom label or query")
    (reduce-kv (fn [atom source target]
                 (if (contains? record source)
                   (let [value (get record source)]
                     (require! (js/Number.isInteger value) "Invalid atom property")
                     (if (and (= -1 value) (#{:explicitValence :implicitHCount} source))
                       atom (assoc atom target value)))
                   atom))
               {:elem element :pos (point scale location)} atom-fields)))

(defn add-molecule [scale document {:keys [atoms bonds sgroups] :as molecule}]
  (check-fields molecule #{:type :atoms :bonds :sgroups :stereoFlagPosition :selected} "molecule")
  (require! (and (vector? atoms) (or (nil? bonds) (vector? bonds))) "Invalid molecule graph")
  (require! (empty? sgroups) "Structural groups require a separate conversion")
  (let [offset (m/next-id document)
        ids (mapv #(+ offset %) (range (count atoms)))
        document (update document :nodes into (map vector ids (map #(atom-record scale %) atoms)))]
    (reduce (fn [document {:keys [type atoms stereo] :or {stereo 0} :as bond}]
              (check-fields bond #{:type :atoms :stereo :selected} "bond")
              (require! (and (= 2 (count atoms)) (every? #(and (int? %) (<= 0 %) (< % (count ids))) atoms)
                             (apply not= atoms)) "Invalid bond endpoints")
              (require! (and (#{1 2 3 4} type)
                             (or (= 0 stereo) (and (= type 1) (#{1 4 6} stereo))
                                 (and (= type 2) (= stereo 3)))) "Unsupported bond order or stereo")
              (let [[a b] (map ids atoms)]
                (require! (not ((m/neighbours document a) b)) "Duplicate bond")
                (assoc-in document [:bonds (m/next-id document)] (molfile/bond a b type stereo))))
            document bonds)))

(def text-faces {"BOLD" 1 "ITALIC" 2 "UNDERLINE" 4 "SUPERSCRIPT" 64 "SUBSCRIPT" 32})

(defn text-appearance [font-size style]
  (if-let [face (text-faces style)]
    {:face face}
    (let [[_ px] (re-matches #"CUSTOM_FONT_SIZE_(\d+(?:\.\d+)?)px" style)]
      (require! (some? px) "Unsupported caption formatting")
      ;; Preserve explicit sizes relative to Ketcher's unstyled 14 px text.
      {:size (* font-size (/ (js/Number px) 14))})))

(defn line-runs [font-size {:keys [text type depth inlineStyleRanges entityRanges data]}]
  (require! (and (string? text) (= "unstyled" type) (zero? (or depth 0))
                 (empty? entityRanges) (empty? data)) "Unsupported caption block")
  (let [styles (mapv (fn [{:keys [offset length style]}]
                       (require! (and (int? offset) (int? length) (<= 0 offset (+ offset length) (count text)))
                                 "Invalid caption range")
                       [offset (+ offset length) (text-appearance font-size style)])
                     inlineStyleRanges)
        points (sort (into #{0 (count text)} (mapcat #(take 2 %) styles)))]
    (for [[start end] (partition 2 1 points)]
      (reduce (fn [run [from to {:keys [face size]}]]
                (cond-> run
                  (and (<= from start) (<= end to) face) (update :face (fnil bit-or 0) face)
                  (and (<= from start) (<= end to) size) (assoc :size size)))
              {:text (subs text start end)} styles))))

(defn caption [scale {:keys [content position]}]
  (let [{:keys [blocks entityMap]} (parse-json content)
        _ (require! (and (vector? blocks) (empty? entityMap)) "Unsupported caption content")
        {:keys [font-size] :as style} m/default-style
        lines (mapv #(line-runs font-size %) blocks)
        runs (captions/compact (apply concat (interpose [{:text "\n"}] lines)))
        size #(or (:size %) font-size)
        tallest (when-let [line (seq (first lines))] (apply max-key size line))
        {:keys [ascent descent units]} (:metrics (typography/font style tallest))
        ;; Ketcher's ReText centres the first SVG line box at the model position.
        baseline (* (size tallest) (/ (+ ascent descent) (* 2 units)))
        [x y] (point scale position)]
    (captions/with-runs (cond-> {:kind :text :pos [x (+ y baseline)]}
                          (next lines) (assoc :style {:line-spacing :auto}))
                        runs)))

(defn drawing-object [scale {:keys [type data location prop] :as object}]
  (case type
    "arrow" (let [{:keys [mode pos]} data]
              (check-fields object #{:type :data :selected} "arrow")
              (check-fields data #{:mode :pos} "arrow data")
              (require! (and (#{"open-angle" "filled-triangle"} mode) (= 2 (count pos)))
                        "Unsupported arrow style")
              (let [[from to] (map #(point scale %) pos)]
                (require! (not= from to) "Coincident arrow endpoints")
                {:kind :arrow :from from :to to :head-type (if (= mode "open-angle") :open :solid)}))
    "plus" (do (check-fields object #{:type :location :prop :selected} "reaction plus")
               (require! (empty? prop) "Unsupported reaction plus properties")
               (m/plus-mark m/blank (point scale location)))
    "text" (do (check-fields object #{:type :data :selected} "text")
               (check-fields data #{:content :position :pos} "text data")
               (caption scale data))
    (throw (ex-info "KET: Unsupported drawing object" {}))))

(defn read [text]
  (let [{:keys [root] :as ket} (parse-json (str/trim text))
        {:keys [nodes connections templates]} root
        _ (check-fields root #{:nodes :connections :templates} "root")
        _ (require! (and (vector? nodes) (empty? connections) (empty? templates))
                    "Unsupported connections or templates")
        entries (mapv (fn [entry]
                        (let [object (if-let [reference (:$ref entry)] (get ket (keyword reference)) entry)]
                          (require! (map? object) "Missing drawing object")
                          object)) nodes)
        groups (group-by :type entries)
        chemistry (reduce #(add-molecule 1 %1 %2) m/blank (get groups "molecule"))
        scale (/ (get-in m/blank [:style :bond-length]) (or (m/median-bond-length chemistry) 1))
        scaled (update chemistry :nodes update-vals #(update % :pos (fn [p] (mapv (partial * scale) p))))]
    (molfile/validate
     (reduce (fn [document object]
               (assoc-in document [:objects (m/next-id document)] (drawing-object scale object)))
             scaled (remove #(= "molecule" (:type %)) entries)))))
