(ns molsketch-cljs.abbreviations
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.util :as v]))

(defn fragment
  "A one-ended group in bond-length units, with its connection at the first atom."
  [atoms bonds]
  {:attachment 1 :direction [1 0]
   :nodes (into {} (map-indexed (fn [index [atom x y]]
                                [(inc index) (assoc (if (map? atom) atom {:elem atom}) :pos [x y])]) atoms))
   :bonds (into {} (map-indexed (fn [index [a b order]] [(inc index) {:nodes #{a b} :ends [a b] :order (or order 1)}]) bonds))})

(def r-group {:label "R" :generic-nickname "R"})

(defn r-group? [node] (= "R" (:generic-nickname node)))

(defn- append-fragment
  "Join two standard fragments along a unit vector from a named parent atom."
  [parent atom direction child & [angle order]]
  (let [offset (count (:nodes parent))
        root (get-in parent [:nodes atom :pos])
        angle (or angle (v/angle direction))
        place #(v/translate (v/translate root direction) (v/rotate-degrees % angle))
        nodes (into (:nodes parent)
                    (map (fn [[id node]] [(+ offset id) (m/transform-node node place)])) (:nodes child))
        bonds (into [[atom (+ offset (:attachment child)) (or order 1)]]
                    (map (fn [[_ bond]] (conj (mapv #(+ offset %) (m/ends bond)) (:order bond))))
                    (sort-by key (:bonds child)))
        start (count (:bonds parent))]
    (assoc parent :nodes nodes
           :bonds (into (:bonds parent)
                        (map-indexed (fn [index [a b order]]
                                       [(+ start index 1) {:nodes #{a b} :ends [a b] :order order}])) bonds))))

(def ^:private pentagon-radius (/ 1 (* 2 (Math/sin (/ Math/PI 5)))))

(defn- pentagon [elements]
  (mapv (fn [index element]
          (let [[x y] (v/rotate-degrees [(- pentagon-radius) 0] (* -72 index))]
            [element (+ pentagon-radius x) y]))
        (range 5) elements))

(defn- fluorenyl [benzene-atoms]
  (let [core (pentagon (repeat 5 :C))
        outer-ring (fn [start end]
                     (let [a (subvec (core start) 1)
                           b (subvec (core end) 1)
                           fit (v/xform-from-to (subvec (benzene-atoms 1) 1) (v/displacement a b))]
                       (map (fn [[element x y]] (into [element] (v/translate a (fit [x y]))))
                            (subvec benzene-atoms 2))))]
    (fragment (into core (concat (outer-ring 1 2) (outer-ring 3 4)))
              [[1 2] [2 3 2] [3 4] [4 5 2] [5 1]
               [3 6] [6 7 2] [7 8] [8 9 2] [9 2]
               [5 10] [10 11 2] [11 12] [12 13 2] [13 4]])))

(defn- pinacolboron []
  (let [ring (pentagon [:B :O :C :C :O])
        methyls (for [[_ x y] (subvec ring 2 4)
                      angle [-40 40]
                      :let [out (v/normalize [(- x pentagon-radius) y] 1)]]
                  (into [:C] (v/translate [x y] (v/rotate-degrees out angle))))]
    (fragment (into ring methyls)
              [[1 2] [2 3] [3 4] [4 5] [5 1] [3 6] [3 7] [4 8] [4 9]])))

(def ^:private group-prefixes
  {"NHBoc" "NH" "NHCbz" "NH" "NHFmoc" "NH" "NHAlloc" "NH"
   "OAc" "O" "OBz" "O" "OBn" "O" "OMs" "O" "OTs" "O" "OTf" "O"
   "OTMS" "O" "OTBS" "O" "OTBDMS" "O" "OTIPS" "O"})

(defn- reversed-label [label]
  (when-let [prefix (group-prefixes label)]
    (str (subs label (count prefix)) (apply str (reverse prefix)))))

(def ^:private forward-labels
  (into {} (map (fn [label] [(reversed-label label) label])) (keys group-prefixes)))

(defn canonical-label [label] (get forward-labels label label))

(def standard
  (let [h (/ (Math/sqrt 3) 2)
        phenyl [[:C 0 0] [:C 0.5 h] [:C 1.5 h] [:C 2 0] [:C 1.5 (- h)] [:C 0.5 (- h)]]
        ring [[1 2 2] [2 3] [3 4 2] [4 5] [5 6 2] [6 1]]
        tert-butyl [[:C 0 0] [:C 0.5 h] [:C 1 0] [:C 0.5 (- h)]]
        methylamine (assoc-in (fragment [[:N 0 0] [:C 0.5 h]] [[1 2]]) [:nodes 1 :hydrogen-count] 1)
        methoxy (fragment [[:O 0 0] [:C 0.5 h]] [[1 2]])
        carbonyl (fn [ligand] (fragment [[:C 0 0] [:O 0.5 (- h)] [ligand 0.5 h]] [[1 2 2] [1 3]]))
        sulfonyl (fn [ligand] (fragment [[:S 0 0] [:O 0.5 (- h)] [:O 0.5 h] [ligand 1 0]] [[1 2 2] [1 3 2] [1 4]]))
        linked-cyano (fn [atom] (fragment [[atom 0 0] [:C 0.5 h] [:N 1 (* 2 h)]] [[1 2] [2 3 3]]))
        cumulene (fn [center tail span]
                   (fragment [[:N 0 0] [center (* span 0.5) (* span h)] [tail span (* span 2 h)]]
                             [[1 2 2] [2 3 2]]))
        trihalomethyl (fn [element] (fragment [[:C 0 0] [element 0.5 h] [element 1 0] [element 0.5 (- h)]]
                                             [[1 2] [1 3] [1 4]]))
        acyl-methyl (carbonyl :C)
        methylsulfonyl (sulfonyl :C)
        phenyl-group (fragment phenyl ring)
        methyl (fragment [[:C 0 0]] [])
        right [1 0]
        down [0.5 h]
        up [0.5 (- h)]
        benzyl (append-fragment methyl 1 down phenyl-group 0)
        benzoyl (append-fragment (fragment [[:C 0 0] [:O 0.5 (- h)]] [[1 2 2]]) 1 down phenyl-group)
        ester (fragment [[:C 0 0] [:O 0.5 (- h)] [:O 0.5 h]] [[1 2 2] [1 3]])
        ester-methyl (append-fragment ester 3 right methyl)
        boc (fragment [[:C 0 0] [:O 0.5 (- h)] [:O 0.5 h] [:C 1.5 h]
                       [:C 2 0] [:C 2 (* 2 h)] [:C 2.5 h]] [[1 2 2] [1 3] [3 4] [4 5] [4 6] [4 7]])
        cbz (append-fragment ester-methyl 4 up phenyl-group 0)
        fmoc (append-fragment ester-methyl 4 down (fluorenyl phenyl))
        alloc (append-fragment ester-methyl 4 up (fragment [[:C 0 0] [:C 0.5 h]] [[1 2 2]]))
        tms (fragment (assoc-in tert-butyl [0 0] :Si) [[1 2] [1 3] [1 4]])
        tbs (append-fragment (fragment [[:Si 0 0] [:C 0.5 h] [:C 0.5 (- h)]] [[1 2] [1 3]])
                             1 right (fragment tert-butyl [[1 2] [1 3] [1 4]]))
        tips (let [isopropyl (fragment [[:C 0 0] [:C 0.5 h] [:C 0.5 (- h)]] [[1 2] [1 3]])]
               (reduce #(append-fragment %1 1 %2 isopropyl) (fragment [[:Si 0 0]] []) [[0 1] right [0 -1]]))
        sulfonyl-oxygens (fragment [[:S 0 0] [:O 0.5 (- h)] [:O 0.5 h]] [[1 2 2] [1 3 2]])
        tosyl (append-fragment sulfonyl-oxygens 1 right (append-fragment phenyl-group 4 right methyl))
        triflyl (append-fragment sulfonyl-oxygens 1 right (trihalomethyl :F))
        oxygen (fragment [[:O 0 0]] [])
        nitrogen (fragment [[:N 0 0]] [])
        linked (fn [atom group] (append-fragment atom 1 down group))
        o-tbs (linked oxygen tbs)
        positive-n {:elem :N :charge 1}]
    {"Me" methyl
     "Et" (fragment [[:C 0 0] [:C 0.5 h]] [[1 2]])
     "iPr" (fragment (subvec tert-butyl 0 3) [[1 2] [1 3]])
     "tBu" (fragment tert-butyl [[1 2] [1 3] [1 4]])
     "Ph" phenyl-group
     "Bn" benzyl
     "OMe" methoxy
     "OCH3" methoxy
     "OR" (update-in methoxy [:nodes 2] merge r-group)
     "NHMe" methylamine
     "NHCH3" methylamine
     "NHNH2" (fragment [[{:elem :N :hydrogen-count 1} 0 0] [:N 0.5 h]] [[1 2]])
     "OEt" (fragment [[:O 0 0] [:C 0.5 h] [:C 1.5 h]] [[1 2] [2 3]])
     "CN" (fragment [[:C 0 0] [:N 1 0]] [[1 2 3]])
     "NC" (fragment [[positive-n 0 0] [{:elem :C :charge -1 :hydrogen-count 0} 1 0]] [[1 2 3]])
     "NO2" (fragment [[positive-n 0 0] [:O 0.5 (- h)] [{:elem :O :charge -1} 0.5 h]] [[1 2 2] [1 3]])
     ;; Give both strokes room beside the nitrogen charge marks after expansion.
     "N3" (cumulene positive-n {:elem :N :charge -1} 1.25)
     "NCO" (cumulene :C :O 1)
     "NCS" (cumulene :C :S 1)
     "OCN" (linked-cyano :O)
     "SCN" (linked-cyano :S)
     "CF3" (trihalomethyl :F)
     "CCl3" (trihalomethyl :Cl)
     "BF4-" (assoc (fragment [[{:elem :B :charge -1} 0 0] [:F 1 0] [:F 0 1] [:F -1 0] [:F 0 -1]]
                              [[1 2] [1 3] [1 4] [1 5]]) :isolated? true)
     "CHO" (fragment [[:C 0 0] [:O 0.5 (- h)]] [[1 2 2]])
     "COMe" acyl-methyl
     "COCH3" acyl-methyl
     "CONH2" (carbonyl :N)
     "Boc" boc
     "Cbz" cbz
     "Fmoc" fmoc
     "Alloc" alloc
     "NHBoc" (linked nitrogen boc)
     "NHCbz" (linked nitrogen cbz)
     "NHFmoc" (linked nitrogen fmoc)
     "NHAlloc" (linked nitrogen alloc)
     "Bz" benzoyl
     "OAc" (linked oxygen acyl-methyl)
     "OBz" (linked oxygen benzoyl)
     "OBn" (linked oxygen benzyl)
     "OMs" (linked oxygen methylsulfonyl)
     "OTs" (linked oxygen tosyl)
     "OTf" (linked oxygen triflyl)
     "CO2H" (fragment [[:C 0 0] [:O 0.5 (- h)] [:O 0.5 h]] [[1 2 2] [1 3]])
     "CO2Me" (fragment [[:C 0 0] [:O 0.5 (- h)] [:O 0.5 h] [:C 1.5 h]] [[1 2 2] [1 3] [3 4]])
     "CO2Et" (fragment [[:C 0 0] [:O 0.5 (- h)] [:O 0.5 h] [:C 1.5 h] [:C 2 0]] [[1 2 2] [1 3] [3 4] [4 5]])
     "SO2Me" methylsulfonyl
     "SO2CH3" methylsulfonyl
     "SO2NH2" (sulfonyl :N)
     "SO3H" (sulfonyl :O)
     "TMS" tms
     "TBS" tbs
     "TBDMS" tbs
     "TIPS" tips
     "OTMS" (linked oxygen tms)
     "OTBS" o-tbs
     "OTBDMS" o-tbs
     "OTIPS" (linked oxygen tips)
     "Bpin" (pinacolboron)}))

(def ^:private chain-atoms {"CH2" :C "NH" :N "O" :O "S" :S})
(def ^:private reverse-unit {"CH2" "H2C" "NH" "HN"})
(def ^:private chain-ends
  {"CH3" :C "OH" :O "NH2" :N "SH" :S "F" :F "Cl" :Cl "Br" :Br "I" :I})
(def ^:private reverse-end
  {"CH3" "H3C" "OH" "HO" "NH2" "H2N" "SH" "HS"
   "CN" "NC" "NC" "CN" "CHO" "OHC" "CO2H" "HO2C" "CO2Me" "MeO2C" "CO2Et" "EtO2C"})

(defn- mirror-end [text]
  (or (reverse-end text) (reversed-label text)
      (when-let [[_ prefix tail] (re-matches #"(O|NH)(.+)" text)]
        (str (mirror-end tail) (get reverse-unit prefix prefix)))
      text))

(declare branch-formula oxo-formula)

(defn- substituted-formula [text]
  (or (branch-formula text 1) (oxo-formula text)))

(defn- terminal-formula [text]
  (let [known (if-let [element (chain-ends text)]
                (fragment [[element 0 0]] [])
                (standard text))]
    (if (and known (not (:isolated? known)))
      {:fragment known :mirrored (mirror-end text)}
      (substituted-formula text))))

(def ^:private chain-piece
  #"^(CH2|H2C|NH|HN|O|S)|^(?:\(((?:CH2|H2C|NH|HN|O|S)+)\)|\[((?:CH2|H2C|NH|HN|O|S)+)\])([1-9][0-9]?)")

(defn- read-chain [label & [linker?]]
  (when (and (string? label) (<= (count label) 80))
    (let [atoms (if linker? (assoc chain-atoms "H2C" :C "HN" :N) chain-atoms)
          reverse-unit (if linker? (assoc reverse-unit "H2C" "CH2" "HN" "NH") reverse-unit)
          reverse-repeat (if linker? identity #(get reverse-unit % %))]
      (loop [remaining label, elements [], mirrored ()]
        (let [tail (when (and (not linker?) (seq elements)) (terminal-formula remaining))]
          (cond
            tail {:elements elements :tail (:fragment tail) :mirrored (apply str (:mirrored tail) mirrored)}
            (empty? remaining) (when linker? {:elements elements :mirrored (apply str mirrored)})
            :else (when-let [[token unit round square repeat-count] (re-find chain-piece remaining)]
                    (let [parts (if unit [unit] (re-seq #"CH2|H2C|NH|HN|O|S" (or round square)))
                          copies (if unit 1 (js/Number repeat-count))
                          length (+ (count elements) (* copies (count parts)))
                          backwards (if unit (get reverse-unit unit unit)
                                       (str (if round "(" "[")
                                            (apply str (map reverse-repeat (reverse parts)))
                                            (if round ")" "]") repeat-count))]
                      (when (and (<= length 64) (every? atoms parts))
                        (recur (subs remaining (count token))
                               (into elements (comp cat (map atoms)) (repeat copies parts))
                               (conj mirrored backwards)))))))))))

(defn- chain-formula [text]
  (when-let [{:keys [elements tail mirrored]} (read-chain text)]
    (let [length (count elements)
          directions (take length (cycle [[0.5 (/ (js/Math.sqrt 3) 2)] [1 0]]))
          positions (reductions v/translate [0 0] directions)
          atoms (map #(into [%1] %2) elements positions)
          bonds (map vector (range 1 length) (range 2 (inc length)))]
      {:fragment (append-fragment (fragment atoms bonds) length (last directions) tail)
       :mirrored mirrored})))

(def ^:private formula-atom #"^(Si|Cl|Br|C|N|O|S|P|F|I)(H([0-4]?))?")

(defn- saturated-atom [element h digit order]
  (let [node {:elem (keyword element)}
        hydrogens (if h (js/Number (or (not-empty digit) "1")) 0)
        valences (m/allowed-valences node)
        valence (+ order hydrogens)]
    (when (some #{valence} valences)
      (cond-> node
        (not= valence (first (filter #(>= % order) valences))) (assoc :hydrogen-count hydrogens)))))

(defn- formula-ligand [label order]
  (or (if (= 1 order)
        (or (terminal-formula label) (chain-formula label))
        (branch-formula label order))
      (when-let [[token element h digit] (re-find formula-atom label)]
        (when (= token label)
          (when-let [node (saturated-atom element h digit order)]
            {:fragment (fragment [[node 0 0]] []) :mirrored (str h element)})))))

(defn- parenthesis-end [text]
  (loop [index 1 depth 1]
    (when-let [character (get text index)]
      (let [remaining (case character \( (inc depth) \) (dec depth) depth)]
        (if (zero? remaining) index (recur (inc index) remaining))))))

(defn- branch-ligands [text]
  (loop [text text branches []]
    (if (str/starts-with? text "(")
      (when-let [end (parenthesis-end text)]
        (let [body (subs text 1 end)
              suffix (subs text (inc end))
              digit (re-find #"^[1-9][0-9]?" suffix)
              copies (if digit (js/Number digit) 1)
              order (case (first body) \= 2 \# 3 1)
              bond (when (not= 1 order) (first body))
              label (if bond (subs body 1) body)]
          (when (<= copies 4)
            (when-let [ligand (formula-ligand label order)]
              (recur (subs suffix (count digit))
                     (conj branches (assoc ligand :copies copies :order order
                                                 :mirrored-branch (str "(" (:mirrored ligand) bond ")" digit))))))))
      (if (empty? text)
        {:branches branches}
        (when-let [tail (formula-ligand text 1)]
          {:branches branches :tail (assoc tail :copies 1 :order 1)})))))

(defn- append-ligand [parent [angle {:keys [fragment order]}]]
  (let [outward (if (neg? angle)
                  (update fragment :nodes update-vals #(m/transform-node % (fn [[x y]] [x (- y)])))
                  fragment)]
    (append-fragment parent 1 (v/rotate-degrees [1 0] angle) outward angle order)))

(defn- branch-formula [label incoming]
  (when (and (string? label) (<= (count label) 80))
    (when-let [[token element h digit] (re-find formula-atom label)]
      (let [suffix (subs label (count token))]
        (when (str/starts-with? suffix "(")
          (when-let [{:keys [branches tail]} (branch-ligands suffix)]
            (let [ligands (cond-> branches tail (conj tail))
                  children (into [] (mapcat #(repeat (:copies %) %)) ligands)
                  total-atoms (reduce + 1 (map #(count (get-in % [:fragment :nodes])) children))
                  order (reduce + incoming (map :order children))
                  angles (case (count children) 1 [-60] 2 [-60 60] 3 [-60 0 60] 4 [-72 -24 24 72] nil)]
              (when (and angles (<= total-atoms 64))
                (when-let [node (saturated-atom element h digit order)]
                  {:mirrored (str (:mirrored tail) (apply str (map :mirrored-branch (reverse branches))) h element)
                   :fragment (reduce append-ligand (fragment [[node 0 0]] [])
                                     (map vector angles children))})))))))))

(defn- oxo-formula [text]
  ;; Conventional condensed prefixes leave a single bond to a written ligand.
  (when (and (string? text) (<= (count text) 80))
    (when-let [[_ prefix tail] (re-matches #"(CO2|SO2|CO)(.+)" text)]
      (when-let [{ligand :fragment mirrored :mirrored} (formula-ligand tail 1)]
        (let [h (/ (js/Math.sqrt 3) 2)
              up [:O 0.5 (- h)]
              down [:O 0.5 h]
              [atoms bonds site direction suffix]
              (case prefix
                "CO"  [[[:C 0 0] up] [[1 2 2]] 1 [0.5 h] "OC"]
                "CO2" [[[:C 0 0] up down] [[1 2 2] [1 3]] 3 [1 0] "O2C"]
                "SO2" [[[:S 0 0] up down] [[1 2 2] [1 3 2]] 1 [1 0] "O2S"])]
          (when (<= (+ (count atoms) (count (:nodes ligand))) 64)
            {:mirrored (str mirrored suffix)
             :fragment (append-fragment (fragment atoms bonds) site direction ligand)}))))))

(def ^:private oxo-linkers
  (into {}
        (mapcat (fn [[label mirror elements oxos]]
                  [[label {:elements elements :oxos oxos :mirrored mirror}]
                   [mirror {:elements (vec (reverse elements)) :oxos (vec (reverse oxos)) :mirrored label}]]))
        [["CONH" "HNOC" [:C :N] [1 0]]
         ["CO2" "O2C" [:C :O] [1 0]]
         ["COO" "OOC" [:C :O] [1 0]]
         ["OCONH" "HNOCO" [:O :C :N] [0 1 0]]
         ["NHCONH" "HNOCNH" [:N :C :N] [0 1 0]]
         ["SO2NH" "HNO2S" [:S :N] [2 0]]]))

(defn linker-formula [label]
  (or (oxo-linkers label)
      (when (and (string? label) (re-find #"[\])][1-9]" label))
        (let [{:keys [elements] :as chain} (read-chain label true)]
          (when (<= 2 (count elements)) chain)))))

(defn- linker-element [{:keys [elem charge isotope radical hydrogen-count] :or {elem :C} :as node} oxos]
  (let [expected (case oxos
                   0 ({:C 2 :N 1 :O 0 :S 0} elem)
                   1 (when (= :C elem) 0)
                   2 (when (= :S elem) 0)
                   nil)]
    (when (and (some? expected) (or (nil? hydrogen-count) (= expected hydrogen-count))
               (zero? (or charge 0)) (zero? (or radical 0)) (nil? isotope)
               (not-any? node [:label :abbreviation :generic-nickname :mol-alias :valence :mass-difference
                               :element-list :chemical-symbols :mol-parity :tetrahedral-order :stereo-group
                               :atom-map :attachment-point]))
      elem)))

(defn- linker-path [{:keys [nodes bonds] :as graph} a b]
  (when (= (dec (count nodes)) (count bonds))
    (loop [current a previous nil elements [] oxos [] visited 0]
      (let [{:keys [backbone branches]} (group-by #(if (m/plain-single-bond? %) :backbone :branches)
                                                  (m/incident-bonds graph current))
            others (disj (into #{} (mapcat m/ends) backbone) current previous)
            oxo-count (count branches)
            consumed (+ visited 1 oxo-count)
            element (when-let [node (nodes current)] (linker-element node oxo-count))]
        (when (and element (<= consumed (count nodes))
                   (every? (fn [bond]
                             (let [oxygen (first (disj (:nodes bond) current))]
                               (and (m/positionable-double? bond) (nil? (:query-order bond))
                                    (= :O (linker-element (nodes oxygen) 0))
                                    (= #{current} (m/neighbours graph oxygen)))))
                           branches))
          (let [formula {:elements (conj elements element) :oxos (conj oxos oxo-count)}]
            (if (= current b)
              (when (and (= (count nodes) consumed) (empty? others)) formula)
              (when (= 1 (count others))
                (recur (first others) current (:elements formula) (:oxos formula) consumed)))))))))

(defn linker-signature [{:keys [elements oxos]}]
  [elements (or oxos (vec (repeat (count elements) 0)))])

(defn- matching-linker [{:keys [label abbreviation]} [a b]]
  (when-let [{:keys [mirrored] :as formula} (linker-formula label)]
    (when-let [path (linker-path abbreviation (:atom a) (:atom b))]
      (let [signature (linker-signature formula)
            observed (linker-signature path)]
        (cond
          (= signature observed) (assoc path :label label)
          (= (map reverse signature) observed) (assoc path :label mirrored))))))

(defn known-label? [label]
  (or (contains? standard label) (some? (substituted-formula label)) (some? (read-chain label))))

(defn group [label]
  (or (standard label)
      (:fragment (substituted-formula label))
      (:fragment (chain-formula label))))

(defn outward-label [label abbreviation]
  (when abbreviation
    (if (standard label)
      (let [attachment-element (get-in abbreviation [:nodes (:attachment abbreviation) :elem])]
        (cond
          (and (= :Si attachment-element) (#{"TMS" "TBS" "TBDMS" "TIPS"} label)) label
          (and attachment-element (= (first (name attachment-element)) (first label))) (reversed-label label)))
      (or (:mirrored (substituted-formula label)) (:mirrored (read-chain label))))))

(defn condense-label [label]
  (let [label (some-> label str/trim)]
    (when-not (and (seq label) (<= (count label) 40) (not (re-find #"[\r\n\t]" label)))
      (throw (ex-info "Enter a single-line abbreviation of up to 40 characters" {})))
    label))

(defn linked-hidden-atoms [document hidden]
  (some hidden (for [[_ steps] (:schemes document)
                    step steps role m/reaction-map-roles pair (get step role) id pair] id)))

(defn center [points]
  (v/scale (reduce v/translate [0 0] points) (/ 1 (count points))))

(defn fragment-selection [document selection requested-root]
  (let [ids (m/selection-nodes document selection)
        parts (group-by (fn [[_ bond]] (count (filter ids (m/ends bond)))) (:bonds document))
        internal (into {} (get parts 2))
        cuts (for [[id bond] (sort-by key (get parts 1))
                   :let [ends (m/ends bond)
                         attached (first (filter ids ends))
                         outer (first (remove ids ends))]]
               {:bond id :atom attached :outer outer :outside (get-in document [:nodes outer :pos])})
        anchors (set (map :atom cuts))
        nodes (select-keys (:nodes document) ids)
        position #(:pos (get nodes %))
        root (or requested-root (:atom (first cuts)) (first (sort-by (fn [id] [(position id) id]) ids)))
        hidden (disj ids root)
        affected (into (m/molecular-items document ids) (map #(vector :bonds (:bond %))) cuts)]
    (when-not (and root (ids root) (or (empty? anchors) (anchors root)))
      (throw (ex-info "Select a connected fragment and choose one of its attachment atoms as the anchor" {})))
    (when-not (every? (fn [{:keys [bond]}] (m/plain-single-bond? (get-in document [:bonds bond]))) cuts)
      (throw (ex-info "Condensation needs plain single attachment bonds" {})))
    (when-not (= (count cuts) (count (distinct (map :outer cuts))))
      (throw (ex-info "Leave more of the ring visible so each attachment has its own bond" {})))
    (when-not (= ids (m/component {:bonds internal} root))
      (throw (ex-info "Select a connected fragment to condense" {})))
    (when (some :abbreviation (vals nodes))
      (throw (ex-info "Expand selected abbreviations before condensing them together" {})))
    (when (or (some #(some % [:mass-difference :valence :mol-parity :tetrahedral-order :atom-map]) (vals nodes))
              (some #(and (or (:chemical? %) (#{:unsupported-chemistry :unsupported-mol} (:kind %)))
                          (or (nil? (:items %)) (some affected (:items %)))) (:warnings document)))
      (throw (ex-info "The selection contains chemical annotations that cannot be condensed safely" {})))
    (when (linked-hidden-atoms document hidden)
      (throw (ex-info "Keep mapped reaction atoms visible when condensing a fragment" {})))
    {:root root :nodes nodes :bonds internal :hidden hidden
     :cuts (vec (sort-by (fn [{:keys [atom bond]}] [(if (= atom root) 0 1) bond]) cuts))}))

(defn fragment-frame [nodes root cuts]
  (let [positions #(get-in nodes [% :pos])
        multi? (> (count cuts) 1)
        origin (if multi? (center (mapv (comp positions :atom) cuts)) (positions root))
        direction (case (count cuts)
                    0 (v/displacement origin (center (mapv :pos (vals nodes))))
                    1 (v/displacement (:outside (first cuts)) origin)
                    (v/displacement (:outside (first cuts)) (:outside (peek cuts))))]
    [origin (if (< (v/len direction) 1e-8) [1 0] direction)]))

(defn rename-fragment [node label]
  (if (= label (:label node)) node
    (let [{:keys [font size color face]} (first (:label-runs node))
          style (cond-> {} font (assoc :font font) size (assoc :font-size size) color (assoc :color color))]
      (cond-> (-> node (assoc :label label) (dissoc :label-runs :label-pos :label-box :label-anchor :label-reverse?))
        (seq style) (update :style merge style)
        (some? face) (assoc :label-face (bit-and face 31))))))

(defn- redirect-anchors [document redirect]
  (if (some :anchors (vals (:objects document)))
    (update document :objects update-vals #(m/map-arrow-anchors % redirect))
    document))

(defn condense
  "Store a selected connected fragment behind its label, preserving its attachment bonds."
  [document selection label requested-root]
  (let [label (condense-label label)
        ids (m/selection-nodes document selection)
        selected (when (= 1 (count ids)) (first ids))]
    (if (and (get-in document [:nodes selected :abbreviation])
             (or (nil? requested-root) (= requested-root selected)))
      [(update-in document [:nodes selected] rename-fragment label) selected]
      (let [{:keys [root nodes bonds hidden cuts]} (fragment-selection document selection requested-root)
            node (get nodes root)
            [origin direction] (fragment-frame nodes root cuts)
            multi? (> (count cuts) 1)
            length (get-in document [:style :bond-length])
            local #(v/scale (v/rotate-degrees (v/displacement origin %) (- (v/angle direction))) (/ 1 length))
            fills (ring-fills/remap (:ring-fills document) ids)
            aromatic (m/aromatic-entries {:nodes nodes :bonds bonds :aromatic (:aromatic document)})
            graph (cond-> {:attachment root :direction [1 0]
                           :nodes (update-vals nodes #(-> % (dissoc :cdx-path :replace-source-atom?) (m/transform-node local)))
                           :bonds (update-vals bonds #(dissoc % :cdx-path))}
                    (seq fills) (assoc :ring-fills fills)
                    (seq aromatic) (assoc :aromatic aromatic)
                    multi? (assoc :ports (mapv (fn [{:keys [atom outside]}] {:atom atom :pos (local outside)}) cuts)))
            removed (into (set (map #(vector :nodes %) hidden)) (map #(vector :bonds %) (keys bonds)))
            ;; Rewire first, so removing hidden atoms never drops a crossing bond.
            wired (reduce (fn [doc [index {:keys [bond atom]}]]
                            (update-in doc [:bonds bond]
                                       (fn [entity]
                                         (let [ends (mapv #(if (= atom %) root %) (m/ends entity))]
                                           (m/set-bond-port (assoc entity :ends ends :nodes (set ends)) root index)))))
                          document (if multi? (map-indexed vector cuts) []))
            shell (assoc (select-keys node [:elem :style :cdx-path]) :pos origin :label label :abbreviation graph
                         :abbreviation-axis (v/translate origin (v/normalize direction length)) :replace-source-atom? true)
            redirected (redirect-anchors wired
                         (fn [{:keys [item] :as anchor}]
                           (if (and (get-in graph item) (m/arrow-anchor? document anchor))
                             {:item [:nodes root] :fragment-site anchor}
                             anchor)))]
        [(cond-> (-> redirected (assoc-in [:nodes root] shell) (m/delete-selection removed) m/retain-aromatic)
           (m/drawing-records document)
           (assoc :records (mapv (fn [record]
                                   (if (some (:nodes record) hidden)
                                     (update record :nodes #(conj (set/difference % hidden) root)) record))
                                 (m/drawing-records document))))
         root]))))

(defn external-bonds [document id]
  (sort-by key (filter (fn [[_ bond]] (contains? (:nodes bond) id)) (:bonds document))))

(defn remove-shell
  "Keep the external bonds when replacing a condensed label with a single atom."
  [document id]
  (if-not (get-in document [:nodes id :abbreviation]) document
    (let [detached (reduce (fn [doc [bond-id bond]]
                             (if (some? (m/bond-port bond id))
                               (update-in doc [:bonds bond-id] m/set-bond-port id nil)
                               doc))
                           document (external-bonds document id))]
      (-> detached
          (update-in [:nodes id] dissoc :abbreviation :abbreviation-axis)
          (redirect-anchors #(if (= [:nodes id] (:item %)) (dissoc % :fragment-site) %))))))

(defn linker-attachments [document id]
  (let [external (external-bonds document id)]
    (when (and (= 2 (count external)) (every? (comp m/plain-single-bond? val) external))
      (->> external
           (map (fn [[bond-id bond]]
                  {:id bond-id :peer (first (remove #{id} (m/ends bond))) :port (m/bond-port bond id)}))
           (sort-by #(get-in document [:nodes (:peer %) :pos]))))))

(defn formula-linker [document id]
  (let [{:keys [abbreviation abbreviation-axis] :as node} (get-in document [:nodes id])
        ports (:ports abbreviation)]
    (when (and abbreviation-axis (= 2 (count ports)))
      (let [order (mapv :port (linker-attachments document id))]
        (when (= #{0 1} (set order))
          (matching-linker node (mapv ports order)))))))

(defn oriented-linker-label [document id]
  (let [{:keys [label abbreviation abbreviation-axis] :as node} (get-in document [:nodes id])
        ports (:ports abbreviation)]
    (when (and abbreviation-axis (= 2 (count ports)))
      (let [facing (or (:label (formula-linker document id))
                       (:label (matching-linker node (sort-by #(m/abbreviation-port-point node (:pos %)) ports))))]
        (when (not= label facing) facing)))))

(defn- fit-linker-ports [document id label]
  (let [{:keys [pos abbreviation-axis abbreviation] :as node} (get-in document [:nodes id])
        [a b] (mapv #(m/abbreviation-port-point node (:pos %)) (:ports abbreviation))
        [from to] (mapv #(get-in document [:nodes (:peer %) :pos])
                        (sort-by :port (linker-attachments document id)))
        source (v/displacement a b)
        target (v/displacement from to)
        length (v/len source)
        span (v/len target)]
    (if (and (> length 1e-8) (> span 1e-8)
             (not (and (< (v/distance a from) 1e-4) (< (v/distance b to) 1e-4))))
      (let [angle (- (v/angle target) (v/angle source))
            rotate #(v/rotate-degrees (v/scale % (/ span length)) angle)
            axis (rotate (v/displacement pos abbreviation-axis))
            origin (v/translate from (rotate (v/displacement a pos)))
            ;; Move the hidden graph inside its frame while keeping the visible label's anchor fixed.
            shift (v/scale (v/rotate-degrees (v/displacement pos origin) (- (v/angle axis))) (/ 1 (v/len axis)))
            shift-point #(v/translate % shift)]
        (-> (rename-fragment node label)
            (assoc :abbreviation-axis (v/translate pos axis) :replace-source-atom? true)
            (update-in [:abbreviation :nodes] update-vals #(m/transform-node % shift-point))
            (update-in [:abbreviation :ports] #(mapv (fn [port] (update port :pos shift-point)) %))))
      node)))

(defn follow-linker-attachments [before document atoms]
  (let [moved? (fn [id] (not= (get-in before [:nodes id :pos]) (get-in document [:nodes id :pos])))
        neighbours (into #{} (comp (filter moved?) (mapcat #(m/neighbours document %))) atoms)]
    (reduce (fn [doc id]
              (if-let [{:keys [label]} (formula-linker doc id)]
                (assoc-in doc [:nodes id] (fit-linker-ports doc id label))
                doc))
            document neighbours)))

(defn replaceable? [document id]
  (let [abbreviation (get-in document [:nodes id :abbreviation])
        bonds (m/incident-bonds document id)]
    (and abbreviation (nil? (:ports abbreviation)) (<= (count bonds) 1)
         (every? #(and (= 1 (:order % 1)) (not (m/dative-bond? %))) bonds))))

(defn bound-ports [external id ports]
  (let [indices (mapv (fn [[_ bond]] (m/bond-port bond id)) external)]
    (when-not (and (every? #(and (integer? %) (<= 0 %) (< % (count ports))) indices)
                   (= (count indices) (count (distinct indices))))
      (throw (ex-info "Expand the abbreviation before changing ambiguous attachments" {:atom id})))
    (into {} (map (fn [[[bond _] index]] [bond (assoc (ports index) :index index)])) (map vector external indices))))

(defn placement [document id]
  (let [{:keys [pos label abbreviation abbreviation-axis charge isotope radical hydrogen-count] :as node}
        (get-in document [:nodes id])
        ports (:ports abbreviation)
        external (external-bonds document id)
        neighbour (first (m/neighbours document id))
        axis (when abbreviation-axis (v/displacement pos abbreviation-axis))
        direction (if neighbour (v/displacement (get-in document [:nodes neighbour :pos]) pos) (or axis [1 0]))
        direction (if (< (v/len direction) 1e-9) [1 0] direction)
        angle (- (v/angle direction) (v/angle (:direction abbreviation)))
        length (if (and axis (> (v/len axis) 1e-9)) (v/len axis) (get-in document [:style :bond-length]))]
    (when (and (:isolated? abbreviation) (seq external))
      (throw (ex-info (str "Expand " label " before bonding to the ion") {:atom id})))
    (when (or (> (count external) (if ports (count ports) 1)) (some #(not= 1 (:order (val %) 1)) external))
      (throw (ex-info (str label " supports " (if ports (str (count ports) " single attachment bonds") "a single attachment bond")) {:atom id})))
    (when (and ports (some #(not (m/plain-single-bond? (val %))) external))
      (throw (ex-info "Expand the abbreviation before changing the stereo or line type of its attachment bonds" {:atom id})))
    (when (or (not (zero? (or charge 0))) isotope (pos? (or radical 0)) (some? hydrogen-count))
      (throw (ex-info (str "Expand " label " before editing its charge, isotope, radical or hydrogen count") {:atom id})))
    (if ports
      (let [point #(m/abbreviation-port-point node %)
            connections (bound-ports external id ports)]
        {:point point :connections connections
         :port (point (:pos (first ports)))})
      {:point #(v/translate pos (v/rotate-degrees (v/scale % length) angle))
       :port (v/translate pos (v/normalize direction (- length)))})))

(defn expand-with-members
  "Expand the hidden graph, reconnect external bonds and return the expanded atom IDs."
  [document id]
  (let [{:keys [abbreviation style cdx-path]} (get-in document [:nodes id])
        {:keys [nodes bonds attachment]} abbreviation
        {:keys [point connections]} (placement document id)
        start (m/next-id document)
        ids (assoc (zipmap (sort (remove #{attachment} (keys nodes))) (range start (+ start (dec (count nodes))))) attachment id)
        nodes (into {} (map (fn [[key node]]
                              [(ids key) (cond-> (m/transform-node node point)
                                           style (update :style #(merge style %))
                                           (= key attachment) (assoc :replace-source-atom? true)
                                           (and (= key attachment) cdx-path) (assoc :cdx-path cdx-path))]) nodes))
        bond-start (+ start (dec (count nodes)))
        bond-ids (zipmap (sort (keys bonds)) (iterate inc bond-start))
        bonds (into {} (map (fn [[key bond]]
                              (let [ends (mapv ids (m/ends bond))]
                                [(bond-ids key) (assoc bond :nodes (set ends) :ends ends)]))) bonds)
        document (reduce-kv (fn [doc bond {:keys [atom]}]
                              (update-in doc [:bonds bond]
                                         (fn [entity]
                                           (let [entity (m/set-bond-port entity id nil)
                                                 ends (mapv #(if (= id %) (ids atom) %) (m/ends entity))]
                                             (assoc entity :ends ends :nodes (set ends))))))
                            document connections)]
    [(cond-> (-> document (update :nodes merge nodes) (update :bonds merge bonds)
                 (redirect-anchors (fn [{:keys [item fragment-site] :as anchor}]
                                     (if (and (= item [:nodes id]) fragment-site)
                                       (update fragment-site :item (fn [[kind key]]
                                                                    [kind ((if (= kind :nodes) ids bond-ids) key)]))
                                       anchor))))
       (seq (:ring-fills abbreviation))
       (update :ring-fills merge (ring-fills/remap (:ring-fills abbreviation) ids))
       (seq (:aromatic abbreviation))
       (update :aromatic (fnil into []) (m/remap-aromatic (:aromatic abbreviation) ids bond-ids))
       (m/drawing-records document)
       (assoc :records (mapv #(if (contains? (:nodes %) id) (update % :nodes into (keys nodes)) %)
                             (m/drawing-records document))))
     (set (keys nodes))]))

(defn expand [document id]
  (first (expand-with-members document id)))

(defn reflect-hidden [node]
  (if-let [group (:abbreviation node)]
    (let [angle (v/angle (:direction group))
          reflect (fn [point]
                    (let [[x y] (v/rotate-degrees point (- angle))]
                      (v/rotate-degrees [x (- y)] angle)))]
      (-> node (assoc :replace-source-atom? true)
          (update-in [:abbreviation :nodes] #(update-vals % (fn [atom] (m/transform-node atom reflect))))
          (update-in [:abbreviation :bonds] #(update-vals % m/reflect-bond))
          (cond-> (:ports group) (update-in [:abbreviation :ports] #(mapv (fn [port] (update port :pos reflect)) %))
                  (:mol-display-vectors group)
                  (update-in [:abbreviation :mol-display-vectors] update-vals
                             (fn [[x y z]] (conj (reflect [x y]) z))))))
    node))

(defn expandable-ids [document items]
  (sort (filter #(get-in document [:nodes % :abbreviation]) (m/selection-nodes document items))))

(defn expand-all [document]
  (reduce expand document (expandable-ids document (m/all-items document))))

(defn chemical-nodes [document]
  (mapcat #(if-let [group (:abbreviation %)] (vals (:nodes group)) [%]) (vals (:nodes document))))

(defn chemical-bonds [document]
  (concat (vals (:bonds document))
          (mapcat #(vals (get-in % [:abbreviation :bonds])) (vals (:nodes document)))))
