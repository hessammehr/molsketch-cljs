(ns molsketch-cljs.reaction-smiles
  "Daylight reaction SMILES with one independent reaction step per record."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-layout :as layout]
            [molsketch-cljs.reactions :as reactions]))

(defn sections [text]
  (let [[token suffix] (str/split (str/replace (str/trim text) #"\s*>\s*" ">") #"\s+" 2)
        ;; RDKit also reads coordinate bonds such as N->[Cu].
        separators (into [] (keep-indexed (fn [i ch] (when (and (= ch ">") (not= "-" (get token (dec i)))) i))) token)]
    (when (seq separators)
      (when (str/starts-with? (or suffix "") "|")
        (throw (ex-info "Reaction CXSMILES annotations are unsupported. Use reaction SMILES or CDXML." {})))
      (when-not (= 2 (count separators))
        (throw (ex-info "Reaction SMILES needs two separators: reactants>agents>products" {})))
      (let [[a b] separators parts [(subs token 0 a) (subs token (inc a) b) (subs token (inc b))]]
        (when (and (empty? (first parts)) (empty? (peek parts)))
          (throw (ex-info "Reaction SMILES needs at least one reactant or product" {})))
        parts))))

(defn place-component [document fragment x y]
  (if-not fragment
    [document []]
    (let [components (m/components fragment)
          gap (* 0.6 (get-in document [:style :bond-length]))
          row (layout/row fragment (map #(layout/atom-items fragment %) components) gap)
          placed (layout/place-row fragment row x y)
          [document _ ids] (m/append-document document placed [0 0])]
      [document (mapv (fn [atoms] (vec (sort (map #(ids [:nodes %]) atoms)))) components)])))

(defn add-pluses [document molecules]
  (let [ordered (layout/sort-in-place document (map #(layout/atom-items document %) molecules))
        centers (map #(first (arrange/center (arrange/bounds document %))) ordered)
        start (m/next-id document)
        objects (into {} (map-indexed (fn [i [x y]] [(+ start i) (m/plus-mark document [(/ (+ x y) 2) 0])]))
                      (partition 2 1 centers))]
    [(update document :objects merge objects) (vec (sort (keys objects)))]))

(defn numbered-atoms [document ids]
  (group-by #(get-in document [:nodes % :atom-map]) (sort ids)))

(defn read-pairs [document reactants products]
  (let [left (numbered-atoms document (mapcat identity reactants))
        right (numbered-atoms document (mapcat identity products))]
    (into [] (for [[number atoms] (sort-by key (dissoc left nil)) a atoms b (right number)] [a b]))))

(defn reaction-drawing [[left agents right] style]
  (let [style (m/inherit-style m/default-style style)
        unit (:bond-length style)
        canvas (m/with-import-style-mode (assoc m/blank :style style) :generated)
        [canvas reactants] (place-component canvas left 0 0)
        x (if left (+ unit (nth (drawing/bounds canvas) 2)) 0)
        [canvas reagents] (place-component canvas agents (+ x unit) (* -2 unit))
        [canvas products] (place-component canvas right (+ x (* 4 unit)) 0)
        arrow (m/next-id canvas)
        canvas (assoc-in canvas [:objects arrow] {:kind :arrow :from [x 0] :to [(+ x (* 3 unit)) 0]})
        [canvas left-pluses] (add-pluses canvas reactants)
        [canvas right-pluses] (add-pluses canvas products)
        step {:reactants reactants :products products :above (mapv #(hash-map :atoms %) reagents)
              :arrows [arrow] :pluses (into left-pluses right-pluses) :atom-map (read-pairs canvas reactants products)}
        [canvas id] (reactions/save-scheme canvas nil [step])]
    (layout/arrange-horizontal canvas (get-in canvas [:schemes id]))))

(defn read-record [line style]
  (-> (js/Promise.resolve nil)
      (.then (fn []
               (if-let [parts (sections line)]
                 (-> (js/Promise.all (into-array (map #(when (seq %) (chemistry/read-smiles % style)) parts)))
                     (.then #(reaction-drawing (vec (array-seq %)) style)))
                 (chemistry/read-smiles line style))))))

(defn steps [document] (mapcat val (sort-by key (:schemes document))))

(defn selection-document [document selection]
  (let [selection (m/expand-selection document selection)
        selected (filter (fn [step] (some #(selection [:objects %]) (:arrows step))) (steps document))]
    (m/selected-document document
                         (into selection (mapcat (fn [step]
                                                   (concat (map #(vector :nodes %) (m/step-atoms step))
                                                           (map #(vector :objects %) (m/step-objects step)))))
                               selected))))

(defn map-classes [document sides pairs]
  (let [[left right] sides
        mapped (set (mapcat identity pairs))
        classes (m/coalesce-components (mapv hash-set (sort mapped)) (map set pairs))
        pairs (set pairs)
        one-sided (for [side sides [number ids] (numbered-atoms document (remove mapped side)) :when number] (set ids))]
    (doseq [ids classes]
      (when-not (every? pairs (for [a (set/intersection ids left) b (set/intersection ids right)] [a b]))
        (throw (ex-info "These atom pairs cannot share SMILES map classes. Use CDXML or edit the conflicting pairs." {}))))
    (sort-by #(apply min %) (concat classes one-sided))))

(defn step-numbers [document sides pairs]
  (when-not (every? (partial reactions/valid-pair? sides) pairs)
    (throw (ex-info "Map each reactant atom to a product atom before exporting SMILES" {})))
  (let [preferred (fn [ids] (let [numbers (set (map #(get-in document [:nodes % :atom-map]) ids))]
                              (when (= 1 (count numbers)) (first numbers))))
        classes (mapv #(vector % (preferred %)) (map-classes document sides pairs))
        reserved (into #{} (keep second) classes)]
    (first
     (reduce (fn [[result used fresh] [ids old]]
               (if (and old (not (used old)))
                 [(into result (map #(vector % old)) ids) (conj used old) fresh]
                 (let [number (first fresh)]
                   [(into result (map #(vector % number)) ids) used (rest fresh)])))
             [{} #{} (remove reserved (iterate inc 1))] classes))))

(defn molecule-doc [document ids]
  (m/selected-document document (into #{} (map #(vector :nodes %)) ids)))

(defn write-role [document ids numbers]
  (if (empty? ids)
    (js/Promise.resolve "")
    (let [part (molecule-doc document ids)
          part (update part :nodes
                       (fn [nodes] (into {} (map (fn [[id node]]
                                                  [id (if-let [number (numbers id)] (assoc node :atom-map number)
                                                          (dissoc node :atom-map))])) nodes)))]
      (-> (js/Promise.resolve part)
          (.then chemistry/export-smiles)
          (.then (fn [text]
                   (when (str/includes? text " |")
                     (throw (ex-info "Use CDXML to keep enhanced stereochemistry in a reaction" {})))
                   text))))))

(defn write-step [document step]
  (when-let [error (reactions/step-error document step)] (throw (ex-info error {})))
  (let [[left right :as sides] (reactions/atom-roles step)
        agents (set/difference (into #{} (mapcat :atoms) (mapcat step m/reaction-condition-roles)) left right)
        numbers (step-numbers document sides (reactions/mapped-pairs step))]
    (-> (js/Promise.all (into-array [(write-role document left numbers) (write-role document agents {})
                                   (write-role document right numbers)]))
        (.then #(str/join ">" %)))))

(defn write [document]
  (if-let [records (seq (steps document))]
    (let [standalone (set/difference (set (keys (:nodes document))) (set (mapcat m/step-atoms records)))
          lines (cond-> (mapv (fn [step] (.then (js/Promise.resolve step) #(write-step document %))) records)
                  (seq standalone) (conj (.then (js/Promise.resolve (molecule-doc document standalone)) chemistry/export-smiles)))]
      (-> (js/Promise.all (into-array lines)) (.then #(str/join "\n" %))))
    (chemistry/export-smiles document)))

(defn warnings [document]
  (let [records (steps document)]
    (cond-> (vec (chemistry/smiles-warnings document))
      (seq records) (conj "Reaction SMILES omits drawing geometry, captions and the distinction between manual and automatic pairs.")
      (> (count records) 1) (conj "Each step reopens as its own reaction with its own copy of any shared intermediate.")
      (and (empty? records) (seq (:objects document))) (conj "Molecule SMILES omits drawing objects."))))
