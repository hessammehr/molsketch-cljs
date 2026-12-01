(ns molsketch-cljs.formats.chemdraw
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.analysis :as analysis]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.atom-query :as atom-query]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.cip :as cip]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-alternatives :as alternatives]
            [molsketch-cljs.formats.cdx-anchors :as anchors]
            [molsketch-cljs.formats.cdx-arc :as arc]
            [molsketch-cljs.formats.cdx-arrow-curves :as arrow-curves]
            [molsketch-cljs.formats.cdx-artwork-layers :as artwork-layers]
            [molsketch-cljs.formats.cdx-aromatic :as circular]
            [molsketch-cljs.formats.cdx-aromatic-artwork :as circular-artwork]
            [molsketch-cljs.formats.cdx-bold-stroke :as bold-stroke]
            [molsketch-cljs.formats.cdx-bond-display :as bond-display]
            [molsketch-cljs.formats.cdx-brackets :as bracket-format]
            [molsketch-cljs.formats.cdx-coordinate-width :as coordinate-width]
            [molsketch-cljs.formats.cdx-double-position :as double-position]
            [molsketch-cljs.formats.cdx-groups :as layout]
            [molsketch-cljs.formats.cdx-label-alignment :as labels]
            [molsketch-cljs.formats.cdx-label-margins :as label-margins]
            [molsketch-cljs.formats.cdx-literal-labels :as literal-labels]
            [molsketch-cljs.formats.cdx-mol-data :as mol-data]
            [molsketch-cljs.formats.cdx-reaction-chords :as chords]
            [molsketch-cljs.formats.cdx-reaction-routes :as routes]
            [molsketch-cljs.formats.cdx-reactions :as reactions]
            [molsketch-cljs.formats.cdx-ring-fills :as fills]
            [molsketch-cljs.formats.cdx-shapes :as shapes]
            [molsketch-cljs.formats.cdx-spacing :as spacing]
            [molsketch-cljs.formats.cdx-text :as text]
            [molsketch-cljs.formats.cdx-source :as source]
            [molsketch-cljs.formats.cdx-stereo :as stereo]
            [molsketch-cljs.formats.cdx-symbols :as decorations]
            [molsketch-cljs.formats.cdxml-schema :as xml-schema]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.mechanism-arrows :as mechanism-arrows]
            [molsketch-cljs.reactions :as reaction]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.sdf-data :as sdf-data]
            [molsketch-cljs.util :as v]))

(def elements atoms/elements)

(def displays {0 :solid 1 :dash 2 :hash 3 :hash 4 :hash-end 5 :bold
               6 :wedge 7 :wedge-end 8 :wavy 9 :hollow 10 :hollow-end})
(def display-codes {:solid 0 :dash 1 :hash 3 :hash-end 4 :bold 5 :wedge 6 :wedge-end 7
                    :wavy 8 :hollow 9 :hollow-end 10})

(def coordinate-styles {:bond-length 0x805 :line-width 0x807 :bold-width 0x806
                        :margin 0x808 :hash-spacing 0x809 :bond-spacing-abs 0x822})
(def geometry-styles (assoc coordinate-styles :bond-spacing 0x804))

(defn geometry-style-properties [style]
  (into {} (for [[key tag] geometry-styles :let [value (get style key)] :when (some? value)]
             [tag (if (= key :bond-spacing) (cdx/bytes (* 1000 value) 2) (cdx/coordinate value))])))

(defn patch-geometry-style [object before after]
  (let [old-spacing (get-in object [:properties 0x804])
        ;; ChemDraw can save a negative relative field alongside an absolute gap.
        clear-marker? (and (:bond-spacing-abs before) (nil? (:bond-spacing-abs after))
                           old-spacing (neg? (cdx/integer old-spacing true)))
        after (if (and clear-marker? (not (m/relative-spacing? (:bond-spacing after))))
                (if (= 0x8000 (:tag object)) (assoc after :bond-spacing (:bond-spacing m/reference-style))
                  (dissoc after :bond-spacing))
                after)
        properties (geometry-style-properties after)]
    (reduce (fn [object [key tag]]
              (if (and (= (get before key) (get after key)) (not (and clear-marker? (= key :bond-spacing)))) object
                (update object :properties #(if-let [value (get properties tag)] (assoc % tag value) (dissoc % tag)))))
            object geometry-styles)))

(defn prop [object tag] (get-in object [:properties tag]))
(defn number-prop [object tag default]
  (if-let [data (prop object tag)] (cdx/integer data false) default))
(defn coord-prop [object tag default]
  (if-let [data (prop object tag)] (cdx/read-coordinate data) default))
(defn signed-prop [object tag default]
  (if-let [data (prop object tag)] (cdx/integer data true) default))

(defn- caption-line-spacing [object]
  (let [value (or (signed-prop object 0x707 nil) (number-prop object 0x702 nil))]
    (case value
      0 :variable
      1 :auto
      (when (and value (> value 1)) (/ value 20)))))

(defn- caption-wrap [object runs]
  (let [width (signed-prop object 0x703 nil)
        value (captions/text runs)
        list-data (prop object 0x704)
        [length & offsets] (map #(cdx/integer % false) (partition 2 list-data))
        ;; ChemDraw 18 records cumulative line ends, with an implicit initial zero.
        breaks (when (and (even? (count list-data)) (= length (count offsets)) (apply <= 0 offsets)
                          (every? #(<= % (count value)) offsets))
                 (into [] (comp (filter #(< 0 % (count value)))
                                (remove #(or (#{"\r" "\n"} (subs value (dec %) %))
                                             (#{"\r" "\n"} (subs value % (inc %)))
                                             (and (<= 0xd800 (.charCodeAt value (dec %)) 0xdbff)
                                                  (<= 0xdc00 (.charCodeAt value %) 0xdfff))))
                                (map #(count (str/replace (subs value 0 %) #"\r\n?" "\n"))) (distinct))
                       offsets))]
    (cond-> {}
      (captions/wrap-width? width) (assoc :wrap-width width)
      (and (captions/wrap-width? width) (text/automatic-wrap? object width value)) (assoc :auto-wrap? true)
      (seq breaks) (assoc :wrap-breaks breaks))))

(defn- write-caption-line-spacing [style caption runs]
  (case (:line-spacing style)
    :variable [0 0]
    :auto [1 0]
    (when (or (:line-spacing style) (:wrap-width caption) (re-find #"[\r\n]" (captions/text runs)))
      (let [ticks (js/Math.round (* 20 (typography/line-spacing style)))]
        (when (<= 2 ticks 32767) (cdx/bytes ticks 2))))))
(defn relative-bond-spacing [object]
  (when-let [raw (signed-prop object 0x804 nil)]
    (when-not (neg? raw) {:bond-spacing (/ raw 1000)})))
(defn point3-prop [object tag]
  (when-let [data (prop object tag)]
    [(cdx/read-coordinate (subvec data 0 4)) (cdx/read-coordinate (subvec data 4 8))]))

(def head-shapes {0 :none 1 :none 2 :full 3 :half-left 4 :half-right})
(def head-codes {:none 1 :full 2 :half-left 3 :half-right 4})
(def head-types {1 :solid 2 :hollow 3 :open})

(def line-types {0 :solid 1 :dash 2 :bold 4 :wavy})

(defn- native-dash-starts [{:keys [arc arrow-type control beziers] :as arrow}]
  ;; Modern ChemDraw shafts follow the native path order independently of
  ;; their heads. The return shaft of a circular pair follows the other sweep.
  (let [positive? (some-> arc :angle pos?)]
    (case arrow-type
      :retrosynthetic (arrows/dash-starts (dissoc arrow :dash-starts))
      :equilibrium (cond (nil? arc) [:end :end] positive? [:start :end] :else [:end :start])
      [(if (or positive? control (seq beziers)) :start :end)])))

(defn- with-native-dash-starts [source arrow]
  (if (and (= :dash (:line-type arrow))
           ;; Earlier Molsketch exports used the authored phase on unheaded
           ;; free arrows. The coordinate witness identifies those arrows.
           (not (and (= :none (:arrow-type arrow)) (reactions/free-arrow-tag? source arrow))))
    (let [starts (native-dash-starts arrow)]
      (cond-> arrow
        (not= starts (arrows/dash-starts arrow)) (assoc :dash-starts starts)))
    arrow))
(def line-codes (set/map-invert line-types))
(def no-go-marks {2 :cross 3 :hash})
(def no-go-codes (set/map-invert no-go-marks))

(defn read-arrow [object document-style]
  (let [width (coord-prop object 0x807 (:line-width document-style))
        curve-type (number-prop object 0xa08 0)
        shape (fn [tag full half]
                (get head-shapes (number-prop object tag
                                  (cond (pos? (bit-and curve-type half)) 3
                                        (pos? (bit-and curve-type full)) 2 :else 0)) :none))
        head (shape 0xa35 8 32) tail (shape 0xa36 16 64)
        head-type (get head-types (number-prop object 0xa2f 1) :solid)
        spacing (* width (/ (number-prop object 0xa33 0) 100))
        line-type (get line-types (number-prop object 0xa01 0) :solid)
        no-go (no-go-marks (number-prop object 0xa3b 0))
        retro? (and (pos? spacing) (= head-type :open) (= head :full) (= tail :none))]
    (cond-> {:kind :arrow :from (point3-prop object 0x208) :to (point3-prop object 0x207)
             :head head :tail tail :head-type head-type
             :line-type line-type
             :arrow-type (cond retro? :retrosynthetic
                               (pos? spacing) :equilibrium
                               (not= tail :none) :both
                               (or no-go (not= head :none)) :normal
                               (= line-type :wavy) :wavy
                               :else :none)
             :style {:line-width width
                     :head-length (* width (/ (abs (signed-prop object 0xa20 563)) 100))
                     :head-center (* width (/ (number-prop object 0xa30 493) 100))
                     :head-width (* width (/ (number-prop object 0xa31 284) 100))}}
      (prop object 0xa21) (assoc :arc {:center (point3-prop object 0x20d)
                                      :major (point3-prop object 0x20e) :minor (point3-prop object 0x20f)
                                      :angle (/ (signed-prop object 0xa21 0) 10)})
      (pos? spacing) (assoc :shaft-spacing spacing)
      (and (pos? spacing) (not retro?)) (assoc :equilibrium-ratio (/ (number-prop object 0xa34 100) 100))
      no-go (assoc :no-go no-go))))

(defn- graphic-endpoints [object]
  (let [box (prop object 0x204)]
    (when (= 16 (count box))
      ;; For an old line graphic the box stores the head and tail in that order.
      (let [[to from] (mapv #(cdx/read-point (vec %)) (partition 8 box))]
        {:from from :to to}))))

(defn- legacy-retrosynthetic-arrow [object document-style]
  (when-let [ends (graphic-endpoints object)]
    (let [width (coord-prop object 0x807 (:line-width document-style))
          size (abs (signed-prop object 0xa20 800))
          length (* width (/ (if (pos? size) size 800) 100))]
      (merge ends {:kind :arrow :arrow-type :retrosynthetic :head :full :tail :none :head-type :open
                   :line-type (get line-types (number-prop object 0xa01 0) :solid)
                   :shaft-spacing length :style {:line-width width :head-length length}}))))

(defn- legacy-line [object]
  (let [{:keys [from to] :as ends} (graphic-endpoints object)
        line-type (get line-types (number-prop object 0xa01 0))]
    (when (and line-type from to (not= from to))
      (merge ends {:kind :arrow :arrow-type (if (= line-type :wavy) :wavy :none)
                   :head :none :tail :none :line-type line-type}))))

(defn curve-points [object]
  (when-let [data (prop object 0xa23)]
    (let [n (cdx/integer (subvec data 0 2) false)]
      (mapv #(cdx/read-point (subvec data (+ 2 (* % 8)) (+ 10 (* % 8)))) (range n)))))

(defn- curve-geometry [object]
  (let [points (curve-points object)
        n (count points)
        padded? (and (>= n 6) (zero? (mod n 3)))
        segments (mapv vec (partition 4 3 (if padded? (subvec points 1 (dec n)) points)))]
    (when (seq segments)
      (let [from (ffirst segments)
            to (peek (peek segments))]
        {:from from :to to :beziers segments
         :outer-controls (if padded? {:from (first points) :to (peek points)} {:from from :to to})}))))

(defn read-curve [object document-style]
  (when-let [geometry (curve-geometry object)]
    (let [flags (number-prop object 0xa08 0)]
      (cond-> (merge (read-arrow object document-style) geometry)
        (nil? (prop object 0xa01))
        (assoc :line-type (cond (pos? (bit-and flags 2)) :dash
                                (pos? (bit-and flags 4)) :bold :else :solid))))))

(defn font-table [tree]
  (text/read-fonts (prop tree 0x100)))

(defn color-table [tree]
  (source/palette tree))

(defn text-runs [text fonts colors & [charge]]
  (when-let [runs (text/object-runs text fonts colors)]
    (vec (mapcat
                (fn [run]
                  (let [text (:text run)
                        run (dissoc run :color-id)]
                    (if (= 96 (bit-and (:face run) 96))
                      (let [charge-text (when (and charge (not (zero? charge)) (re-find #"[+−-]$" text))
                                          (let [full (str (when (> (abs charge) 1) (abs charge)) (last text))]
                                            (if (str/ends-with? text full) full (str (last text)))))
                            formula (if charge-text (subs text 0 (- (count text) (count charge-text))) text)
                            face (bit-and (:face run) 31)]
                        (concat
                         (map (fn [part] (assoc run :text part :formula? true
                                                    :face (bit-or face (cond (re-matches #"[0-9]+" part) 32
                                                                             (= part "•") 64 :else 0))))
                              (re-seq #"[0-9]+|[•:]|[^0-9•:]+" formula))
                         (when charge-text [(assoc run :text charge-text :formula? true :face (bit-or face 64))])))
                      [(assoc run :text text)])))
                runs))))

(defn document-style [tree fonts colors]
  (let [label (prop tree 0x80a)]
    (merge m/reference-style
           (into {} (for [[k tag] coordinate-styles
                          :when (prop tree tag)] [k (coord-prop tree tag 0)]))
           (relative-bond-spacing tree)
           (when label {:font (get-in fonts [(cdx/integer (subvec label 0 2) false) :name] "Helvetica")
                        :font-size (/ (cdx/integer (subvec label 4 6) false) 20)
                        :color (get colors (cdx/integer (subvec label 6 8) false) "#000000")}))))

(def r-nickname-bytes (into [0 0] (text/utf8 "R")))

(defn native-r-group? [object]
  (and (= 7 (number-prop object 0x400 0))
       (= r-nickname-bytes (prop object 0x433))
       (not-any? #(prop object %) [0x403 0x404 0x432 0x434 0x435 0x436 0x438 0x43d 0x43e 0x441])))

(def ^:private generic-atom-labels
  (into {} (map (fn [label] [(into [0 0] (text/utf8 label)) label])) atoms/native-generic-names))

(defn- native-generic-atom [object]
  (when (and (= 7 (number-prop object 0x400 0))
             (not-any? #(prop object %) [0x403 0x404 0x432 0x434 0x441]))
    (generic-atom-labels (prop object 0x433))))

(defn- native-element-list [object]
  (let [type (number-prop object 0x400 0)]
    (when (#{2 3} type)
      (let [numeric-bytes (prop object 0x403)
            generic-bytes (prop object 0x441)
            numeric (cdx/read-element-list numeric-bytes)
            generic (text/read-generic-list generic-bytes)
            attrs (get-in object [:xml :attrs])]
        (when (and (or numeric (not (or numeric-bytes (get attrs "ElementList"))))
                   (or generic (not (or generic-bytes (get attrs "GenericList"))))
                   (or (not (and numeric generic)) (= (:exclude? numeric) (:exclude? generic))))
          (when-let [query (atoms/element-list (map #(get elements %) (:numbers numeric))
                                              (:names generic) (:exclude? (or numeric generic)))]
            (cond-> query (= type 3) (assoc :nickname? true))))))))

(defn atom-chemistry [object]
  (let [generic (native-generic-atom object)
        query (or (native-element-list object)
                  (when generic (assoc (atoms/element-list [] [generic] false) :nickname? true)))
        hydrogens (when (prop object 0x42b) (number-prop object 0x42b 0))
        ring-bond-count (atom-query/cdx-count (signed-prop object 0x425 -1))
        unsaturation (atom-query/cdx-unsaturation (signed-prop object 0x426 0))
        substitution (cond-> {} (= 1 (count (prop object 0x435))) (assoc :maximum (number-prop object 0x435 0))
                               (= 1 (count (prop object 0x436))) (assoc :exact (number-prop object 0x436 0)))]
    (cond-> {:elem (get elements (number-prop object 0x402 6) :C)}
      query (assoc :elem :* :element-list query)
      generic (assoc :label generic)
      ring-bond-count (assoc :ring-bond-count ring-bond-count)
      unsaturation (assoc :unsaturation unsaturation)
      (seq substitution) (assoc :substitution-count substitution)
      (prop object 0x424) (assoc :hydrogen-query 0)
      (native-r-group? object) (merge abbreviations/r-group)
      (prop object 0x421) (assoc :charge (signed-prop object 0x421 0))
      (prop object 0x420) (assoc :isotope (number-prop object 0x420 0))
      (prop object 0x422) (assoc :radical (number-prop object 0x422 0))
      ;; ChemDraw saves zero hydrogens on a generic nickname's placeholder.
      (and (some? hydrogens) (not (and (zero? hydrogens) (atoms/substituent-name query))))
      (assoc :hydrogen-count hydrogens))))

(defn- atom-number-data [object tree fonts colors]
  (when-let [data (prop object 0x439)]
    (when (<= 2 (count data))
      (let [font-id (first (sort (keys fonts)))
            number (if (= [0 0] (subvec data 0 2))
                     (try (text/decode (subvec data 2) 65001)
                          (catch :default _ (text/decode (subvec data 2) (get-in fonts [font-id :charset] 10000))))
                     (apply str (map :text (text/read-runs data fonts colors font-id))))]
        (when (seq number)
          (cond-> {:atom-number number}
            (zero? (number-prop object 0x43c (number-prop tree 0x43c 0))) (assoc :atom-number-hidden? true)))))))

(def bond-orders {1 1 2 2 4 3 128 1.5 4096 1})
(def ^:private query-orders {0x0003 :single-or-double 0x0081 :single-or-aromatic 0x0082 :double-or-aromatic 0xffff :any})
(def ^:private query-order-codes (set/map-invert query-orders))
(def ^:private topology-by-code {1 :ring 2 :chain 3 :ring-or-chain})
(def ^:private topology-codes (set/map-invert topology-by-code))
(def ^:private reacting-centres {1 :centre 2 :made-or-broken 3 :order-changed 4 :made-or-changed
                                5 :not-centre 6 :unchanged 7 :unmapped})
(def ^:private reacting-centre-codes (set/map-invert reacting-centres))

(defn object-style [object colors]
  (let [object (bold-stroke/restore object)]
    (not-empty
     (let [style (merge (into {} (for [[key tag] coordinate-styles :when (prop object tag)] [key (coord-prop object tag 0)]))
                        (relative-bond-spacing object)
                        (when (prop object 0x301) {:color (get colors (number-prop object 0x301 0) "#000000")}))]
       (coordinate-width/restore object (spacing/restore object style))))))

(defn bond-end-ids [object]
  [(number-prop object 0x604 0) (number-prop object 0x605 0)])

(defn- show-reaction-centre? [object default]
  (if-let [data (prop object 0x60f)] (or (empty? data) (pos? (cdx/integer data false))) default))

(defn read-bond-data [object & [document-show-centre?]]
  (let [object (-> object bold-stroke/restore bond-display/restore)
        [a b :as ends] (bond-end-ids object)
        order (number-prop object 0x600 1)
        query-order (query-orders order)
        display (if (= order 4096) :dative (get displays (number-prop object 0x601 0) :solid))
        topology (topology-by-code (number-prop object 0x606 0))
        centre (reacting-centres (number-prop object 0x607 0))
        side (double-position/read-side object)]
    (cond-> {:nodes #{a b} :ends ends :order (get bond-orders order 1)
             :display (if (and query-order (not (m/query-bond-displays display))) :solid display)}
      query-order (assoc :query-order query-order)
      (zero? (number-prop object 0x11 1)) (assoc :hidden? true)
      (prop object 0xa) (assoc :z-order (signed-prop object 0xa 0))
      topology (assoc :topology topology)
      centre (assoc :reaction-center centre)
      (and centre (not (show-reaction-centre? object (not= false document-show-centre?))))
      (assoc :reaction-center-hidden? true)
      (and (not query-order) (prop object 0x602)) (assoc :display2 (if (= 1 (number-prop object 0x602 0)) :dash :solid))
      (and (not query-order) (some? side)) (assoc :double-side side))))

(defn read-stereo [tree incident orders]
  (stereo/read-memberships
   tree (fn [atom]
          (let [id (:id atom)]
            (and (#{0 1} (number-prop atom 0x400 0))
                 (#{0 7} (number-prop atom 0x430 0))
                 (not-any? #(prop atom %) [0x403 0x404 0x42e 0x42f 0x432])
                 (or (orders id) (some #(= id (m/wedged-atom (read-bond-data %))) (incident id))))))))

(defn stereo-label-data [object tree position fonts colors]
  (let [tag (first (filter stereo/marker? (:children object)))
        text (first (filter #(= 0x8006 (:tag %)) (:children tag)))
        baseline (some-> (prop text 0x200) cdx/read-point)
        run (first (text-runs text fonts colors))
        hidden? (or (= 0 (number-prop object 0x445 (number-prop tree 0x445 1)))
                    (= 0 (number-prop tag 0x11 1)) (= 0 (number-prop text 0x11 1)))]
    (cond-> {}
      (and position baseline) (assoc :stereo-label {:offset (v/displacement position baseline)
                                                    :run (cond-> (select-keys run [:font :size :face :color])
                                                           (not (pos? (:size run 0))) (dissoc :size))})
      hidden? (assoc :stereo-label-hidden? true))))

(def ^:private descriptor-properties
  {:nodes [0x43b 0x437 stereo/atom-descriptors cip/atom-values]
   :bonds [0x60d 0x60a stereo/bond-descriptors cip/bond-values]})

(defn- read-cip-label [object tree kind position fonts colors]
  (let [[show code names values] (descriptor-properties kind)
        tag (first (filter stereo/descriptor? (:children object)))
        value (names (number-prop object code 0))
        show? (pos? (number-prop object show (number-prop tree show (if tag 1 0))))]
    (when (and show? (or (values value) (prop object show)))
      (let [text (first (filter #(= 0x8006 (:tag %)) (:children tag)))
            baseline (some-> (prop text 0x200) cdx/read-point)
            run (select-keys (first (text-runs text fonts colors)) [:font :size :face :color])]
        {:cip-label (cond-> {}
                      (values value) (assoc :value value)
                      (and position baseline) (assoc :offset (v/displacement position baseline))
                      (seq run) (assoc :run (cond-> run (not (pos? (:size run 0))) (dissoc :size))))}))))

(defn id-list [object property]
  (mapv #(cdx/integer (vec %) false) (partition 4 (prop object property))))

(defn- active-analysis? [object]
  (and (source/chemical-property? object) (prop object 0xbb1)
       (when-let [active (prop object 0xbb2)]
         (or (empty? active) (pos? (cdx/integer active false))))))

(defn- attach-analysis-captions [document tree]
  (let [objects (source/objects tree)
        prefixes (analysis/native-prefixes tree)
        analyses (filter active-analysis? objects)]
    (if-not (seq analyses) document
      (let [by-id (into {} (comp (filter #(and (pos? (:id %)) (#{0x8002 0x8003 0x8004 0x8005} (:tag %))))
                                 (map (juxt :id identity))) objects)]
        (letfn [(members [{:keys [tag id children]}]
                  (case tag
                    (0x8002 0x8003) (into #{} (mapcat members) children)
                    0x8004 (when (get-in document [:nodes id]) #{[:nodes id]})
                    0x8005 (when (get-in document [:bonds id]) #{[:bonds id]})
                    nil))]
          (reduce-kv (fn [doc id records]
                       (let [caption (get-in doc [:objects id])
                             saved (:analysis-basis caption)
                             references (map by-id (mapcat #(id-list % 0xb82) records))
                             basis (map members references)]
                         (if (and (= :text (:kind caption)) (seq basis) (every? seq basis))
                           (let [items (into #{} cat basis)
                                 scope (or saved {:atoms (m/selection-nodes doc items)
                                                  :bonds (into #{} (keep (fn [[kind id]] (when (= :bonds kind) id))) items)})
                                 rows (when (and (not (:manual? saved)) (= 1 (count records)))
                                        (analysis/caption-rows caption (id-list (first records) 0xbb0) prefixes))
                                 whole? (and rows (some #(#{0x8002 0x8003} (:tag %)) references)
                                             (analysis/complete-selection doc scope))]
                             (assoc-in doc [:objects id :analysis-basis]
                                       (cond-> scope
                                         rows (assoc :rows rows)
                                         whole? (assoc :whole? true)
                                         (some #(= 3 (number-prop % 0xd06 0)) records) (assoc :page-fixed? true))))
                           doc))) document (group-by #(number-prop % 0xbb1 0) analyses)))))))

(defn read-ordered-stereo [objects bonds]
  (let [bonds (into {} (map (fn [object] [(:id object) (read-bond-data object)])) bonds)
        marked (into #{} (keep m/wedged-atom) (vals bonds))
        declared (into {}
                       (for [{:keys [tag id] :as object} objects
                             :when (and (= 0x8004 tag) (= 7 (number-prop object 0x430 0))
                                        (#{0 1} (number-prop object 0x400 0))
                                        (#{2 3 4 5} (number-prop object 0x437 2))
                                        (pos? id) (prop object 0x431) (not (marked id))
                                        (not-any? #(prop object %) [0x403 0x404 0x42e 0x42f 0x432]))
                             :let [order (id-list object 0x431)]]
                         [id (assoc (atom-chemistry object) :tetrahedral-order order)]))
        graph {:nodes declared :bonds bonds}
        orders (into {} (keep (fn [id] (when-let [order (m/tetrahedral-order graph id)] [id order]))) (keys declared))]
    {:orders orders :unsupported (into #{} (remove orders) (keys declared))}))

(defn attachment-display [display reversed?]
  (if-let [reversed ({:wedge :wedge-end :wedge-end :wedge :hash :hash-end :hash-end :hash
                      :hollow :hollow-end :hollow-end :hollow} display)]
    (if reversed? reversed display)
    (if (= :wavy display) :wavy :solid)))

(defn port-display [bond inside]
  ;; Express the outer bond's stereo direction with the port as its first end.
  (attachment-display (:display bond) (= inside (first (m/ends bond)))))

(defn native-port [port bonds]
  (let [id (:id port)
        [connector & others] (filter #(some #{id} (bond-end-ids %)) bonds)
        [attached] (remove #{id} (bond-end-ids connector))
        display (number-prop connector 0x601 0)]
    (when (and connector (not (seq others)) (= 1 (number-prop connector 0x600 1))
               (#{0 3 4 6 7 8 9 10} display) attached)
      {:atom attached :pos (some-> (prop port 0x200) cdx/read-point) :connector (:id connector)
       :display (port-display (read-bond-data connector) attached)})))

(defn- read-abbreviation-fills [children nodes bonds colors]
  (when-let [paint (seq (keep (fn [child]
                              (when-let [colour (fills/fill-colour child colors)]
                                [child colour]))
                            children))]
    (let [faces (set (ring-fills/faces {:nodes nodes :bonds bonds}))]
      (into {} (keep (fn [[curve colour]]
                         (when-let [vertices (fills/curve-polygon (:beziers (curve-geometry curve)))]
                         (when-let [face (fills/matching-face vertices nodes faces)]
                           [face colour]))))
            paint))))

(defn read-abbreviation [object length colors external stereo-groups symbol-attachments]
  (when (#{4 5} (number-prop object 0x400 0))
    (let [[fragment & extra] (filter #(= 0x8003 (:tag %)) (:children object))
          children (:children fragment)
          atoms (filter #(= 0x8004 (:tag %)) children)
          bonds (filter #(= 0x8005 (:tag %)) children)
          atom-ids (set (map :id atoms))
          marks (into {} (keep (fn [child]
                                 (let [{:keys [atom] :as attachment} (symbol-attachments (:id child))]
                                   (when (and (= 0x8007 (:tag child)) (atom-ids atom)) [(:id child) attachment]))))
                      children)
          atom-marks (decorations/groups marks #(object-style % colors))
          ports (into {} (keep #(when (= 12 (number-prop % 0x400 0)) [(:id %) %])) atoms)
          port-ids (if (= 1 (count ports)) (vec (keys ports)) (id-list fragment 0x505))
          order (id-list object 0x431)
          multi? (> (count ports) 1)
          ordered (mapv #(native-port (ports %) bonds) port-ids)
          connectors (set (map :connector ordered))
          nodes (into {} (for [atom atoms :when (not (ports (:id atom)))
                               :let [style (object-style atom colors) group (stereo-groups (:id atom))
                                     marks (atom-marks (:id atom))]]
                           [(:id atom) (cond-> (assoc (atom-chemistry atom) :pos (some-> (prop atom 0x200) cdx/read-point))
                                         group (assoc :stereo-group group)
                                         (seq marks) (assoc :chemical-symbols marks)
                                         style (assoc :style style))]))
          attachment (:atom (first ordered))
          root (get-in nodes [attachment :pos])
          origin (if multi? (some-> (prop object 0x200) cdx/read-point) root)
          internal (into {} (for [bond bonds :when (not (connectors (:id bond)))
                                  :let [data (read-bond-data bond) style (object-style bond colors)]]
                              [(:id bond) (cond-> data style (assoc :style style))]))
          valid-graph? (and (every? :pos (vals nodes))
                            (every? #(and (= 2 (count (:nodes %))) (every? nodes (:ends %))) (vals internal)))
          ring-fills (when valid-graph? (read-abbreviation-fills children nodes internal colors))
          explicit-centers (into #{} (keep m/wedged-atom) (vals internal))]
      (when (and fragment (not (seq extra)) (seq port-ids) origin root (pos? length)
                 (= (count ports) (count port-ids) (count connectors) (count (distinct port-ids)))
                 (= (set (keys ports)) (set port-ids))
                 (if multi?
                   (and (= (count ports) (count order) (count external) (count (distinct order)))
                        (= (set order) (set (map :id external)))
                        (every? #(= :solid (:display %)) ordered)
                        (every? #(m/plain-single-bond? (read-bond-data %)) external))
                   (and (<= (count external) 1)
                        (or (= :solid (:display (first ordered)))
                            (and (= 1 (count external))
                                 (= (:display (first ordered)) (port-display (read-bond-data (first external)) (:id object)))))))
                 valid-graph?
                 (every? (fn [{:keys [pos atom]}]
                           (and pos (nodes atom) (> (v/distance pos (get-in nodes [atom :pos])) 1e-8))) ordered)
                 (not-any? #(pos? (number-prop fragment % 0)) [0x500 0x502])
                 (or (zero? (number-prop fragment 0x501 0)) (seq explicit-centers))
                 (= (count children) (+ (count atoms) (count bonds) (count marks) (count ring-fills)))
                 (not-any? #(ports (:atom %)) (vals marks))
                 (every? (fn [atom]
                           (and (or (#{0 1 12} (number-prop atom 0x400 0)) (native-r-group? atom))
                                (get elements (number-prop atom 0x402 6))
                                (not-any? #(prop atom %) [0x403 0x404 0x42e 0x42f 0x432])
                                (or (< (number-prop atom 0x437 0) 2) (explicit-centers (:id atom)))
                                (or (<= (number-prop atom 0x446 0) 1)
                                    (stereo-groups (:id atom)))
                                ;; Without the written label ChemDraw can count the
                                ;; flag and the explicit electron independently.
                                (or (not-any? #(= :electron (:symbol %)) (atom-marks (:id atom)))
                                    (seq (:children atom)))
                                (every? #(= 0x8006 (:tag %)) (:children atom)))) atoms)
                 (every? #(and (bond-orders (number-prop % 0x600 1)) (displays (number-prop % 0x601 0))
                               (< (number-prop % 0x60a 0) 2) (not-any? (fn [tag] (prop % tag)) [0x606 0x607])) bonds)
                 (= (set (keys nodes)) (m/component {:bonds internal} attachment)))
        (let [local #(v/scale (v/displacement origin %) (/ 1 length))
              direction (if multi? [1 0] (v/displacement (:pos (first ordered)) root))]
          {:port-ids port-ids :bond-order (when multi? order)
           :fragment (cond-> {:attachment attachment :direction direction :bonds internal
                             :nodes (update-vals nodes #(m/transform-node % local))}
                       (seq ring-fills) (assoc :ring-fills ring-fills)
                       multi? (assoc :ports (mapv #(-> % (select-keys [:atom :pos]) (update :pos local)) ordered)))})))))

(defn bracketed-items [tree]
  (let [objects (source/objects tree)
        groups (seq (filter #(= 0x8017 (:tag %)) objects))]
    (when groups
      (let [by-id (into {} (comp (remove #(= 0x8011 (:tag %))) (map (juxt :id identity))) objects)]
        (for [group groups
              :let [items (into #{} (keep (fn [object]
                                            (let [kind (source/visible-kind object)]
                                              (when (#{:nodes :bonds} kind) [kind (:id object)]))))
                                (mapcat #(source/objects (by-id %)) (source/bracket-members group)))]
              :when (seq items)]
          [group items])))))

(def bracket-types {3 :square 4 :curly 5 :round})
(def bracket-codes (into {} (map (fn [[code shape]] [shape code])) bracket-types))

(defn read-bracket [object lip-offsets]
  (let [box (prop object 0x204)
        kind (bracket-types (number-prop object 0xa06 0))]
    (when (and kind (= 16 (count box)) (pos? (number-prop object 0x11 1)))
      (let [[from to] (mapv #(cdx/read-point (vec %)) (partition 8 box))
            axis (v/displacement from to)]
        (when (> (v/len axis) 1e-8)
          {:kind :bracket :bracket-type kind :from from :to to
           :lip (bracket-format/read-lip lip-offsets kind axis)})))))

(defn repeat-label [group fonts]
  (or (when (= (prop group 0xa2a) (get-in group [:xml :properties 0xa2a]))
        (not-empty (get-in group [:xml :attrs "SRULabel"])))
      (when-let [data (prop group 0xa2a)]
        (not-empty (apply str (map :text (text/read-runs data fonts [] (first (sort (keys fonts))))))))
      (when-let [data (prop group 0xa28)]
        (when (= 8 (count data))
          (let [n (cdx/read-double data)] (when (js/Number.isFinite n) (str n)))))
      (when (= 3 (number-prop group 0xa24 0)) "n")))

(def repeat-patterns {0 :head-to-tail 1 :head-to-head 2 :either})
(def repeat-pattern-codes {:head-to-tail 0 :head-to-head 1 :either 2})

(defn repeat-attachments [group document members marks]
  (when (and (= 3 (number-prop group 0xa24 0))
             (not-any? #(prop group %) [0xa28 0xa29]))
    (let [attachments (filter #(= 0x8018 (:tag %)) (:children group))
          links (into {} (map (fn [attachment]
                                [(number-prop attachment 0xa2b 0)
                                 (mapv (fn [crossing]
                                         [[:bonds (number-prop crossing 0xa2c 0)] [:nodes (number-prop crossing 0xa2d 0)]])
                                       (filter #(= 0x8019 (:tag %)) (:children attachment)))])) attachments)]
      ;; Treat incomplete or ambiguous native records as opaque source artwork.
      (when (and (= (count attachments) (count links)) (= (set marks) (set (keys links)))
                 (seq links) (every? seq (vals links))
                 (m/repeat-links-current? document members (mapcat val links)))
        links))))

(defn repeat-connectivity [group graphics]
  (let [patterns (set (keep #(when (prop % 0xa25) (number-prop % 0xa25 0)) graphics))]
    (when (and (<= (count patterns) 1) (every? #(zero? (number-prop % 0xa26 0)) (cons group graphics)))
      (repeat-patterns (or (first patterns) (number-prop group 0xa25 0))))))

(defn- face-bracket-toward [{:keys [from to lip] :as mark} center]
  (cond-> mark
    (and center (neg? (v/inner-product (v/displacement (v/scale (v/translate from to) 0.5) center) lip)))
    (update :lip v/invert)))

(defn- group-plain-brackets [document marks center]
  (let [items (set (map #(vector :objects %) marks))
        placed (reduce #(update-in %1 [:objects %2] face-bracket-toward center) document marks)]
    (if (every? (m/expand-selection placed #{(first items)}) items)
      placed
      (first (m/group-items placed items)))))

(defn attach-brackets [document tree fonts]
  (reduce
   (fn [document [group items]]
     (let [graphics (source/bracket-graphics group)
           marks (filter #(= :bracket (get-in document [:objects % :kind])) (sort graphics))
           label (repeat-label group fonts)
           crossings (for [object (source/objects group) :when (= 0x8019 (:tag object))
                           [tag kind] [[0xa2c :bonds] [0xa2d :nodes]]
                           :let [id (number-prop object tag 0)] :when (pos? id)] [kind id])
           members (into items crossings)
           ;; Native saves can list only the inner atoms in BracketedObjectIDs.
           complete (into members (m/molecular-items document (m/selection-nodes document items)))
           source-marks (map #(get-in tree (get-in document [:objects % :cdx-path])) marks)
           connectivity (repeat-connectivity group source-marks)
           attachments (when connectivity (repeat-attachments group document complete marks))
           members (if attachments complete members)
           points (keep #(get-in document [:nodes % :pos]) (m/selection-nodes document items))
           center (when (seq points) (v/scale (reduce v/translate points) (/ 1 (count points))))
           plain-pair? (and (= 2 (count marks) (count graphics)) (nil? label)
                            (not-any? #(= 0x8019 (:tag %)) (source/objects group))
                            (every? #(and (zero? (number-prop % 0xa24 0))
                                          (not-any? (partial prop %) [0xa25 0xa26 0xa28 0xa29 0xa2a]))
                                    (cons group source-marks)))
           warning {:kind :unsupported-chemistry :feature :bracketed-group :object (:id group) :items items
                    :unrendered-brackets? (or (empty? marks) (not= (count graphics) (count marks)))
                    :message (if attachments
                               "The source includes bracketed chemistry. Keep the repeat in a drawing or connection-table file."
                               "The source includes bracketed chemistry with unsupported annotations. Use CDX or CDXML to retain the original group.")}]
       (if plain-pair?
         (group-plain-brackets document marks center)
         (reduce (fn [document id]
                   (update-in document [:objects id]
                              (fn [mark]
                                (cond-> (-> mark (face-bracket-toward center)
                                                 (update :bracket-members (fnil into #{}) members)
                                                 (update :bracket-peers (fnil into #{}) marks))
                                  label (assoc :repeat-label label)
                                  (get attachments id) (assoc :bracket-crossings (attachments id)
                                                              :repeat-connectivity connectivity)))))
                 (update document :warnings (fnil conj []) warning) marks))))
   document (bracketed-items tree)))

(defn move-bracket-graphics [tree baseline document]
  (let [moves (reduce (fn [moves [group items]]
                        (let [offsets (for [id (sort (m/selection-nodes baseline items))
                                            :let [before (get-in baseline [:nodes id :pos])
                                                  after (get-in document [:nodes id :pos])]]
                                        (when (and before after) (v/displacement before after)))
                              offset (first offsets)
                              translation (when (and offset (every? #(and % (< (v/distance offset %) 1e-8)) offsets))
                                            offset)]
                          (reduce (fn [moves id] (update moves id (fnil conj #{}) translation))
                                  moves (remove #(= :bracket (get-in document [:objects % :kind]))
                                                (source/bracket-graphics group)))))
                      {} (bracketed-items tree))
        translations (into {} (keep (fn [[id offsets]]
                                     (let [offset (first offsets)]
                                       (when (and (= 1 (count offsets)) offset (not= [0 0] offset))
                                         [id offset])))) moves)]
    (if (empty? translations) tree
      (letfn [(move [object]
                (let [offset (translations (:id object))]
                  (cond-> (update object :children #(mapv move %))
                    offset (update :properties #(into {} (map (fn [[tag data]] [tag (source/translate tag data offset)])) %)))))]
        (move tree)))))

(defn chemical-warnings [tree supported-atom-types stereo-groups unsupported-orders]
  (vec
   (for [object (tree-seq #(seq (:children %)) :children tree)
         :let [unsupported
               (case (:tag object)
                 0x8004 (cond-> []
                          (and (not (#{0 1} (number-prop object 0x400 0))) (not (native-r-group? object))
                               (not (or (native-element-list object) (native-generic-atom object)))
                               (not (supported-atom-types (:id object))))
                          (conj [:atom-type "a query or unexpanded fragment node"])
                          (or (and (some #(prop object %) [0x403 0x441]) (not (native-element-list object)))
                              (some #(prop object %) [0x404 0x432]))
                          (conj [:atom-query "an unsupported atom/query annotation"])
                          (not (#{-1 0 1 2 3 4} (signed-prop object 0x425 -1)))
                          (conj [:ring-bond-count "an unsupported ring-bond count"])
                          (not (#{0 1 2} (signed-prop object 0x426 0)))
                          (conj [:unsaturation "an unsupported unsaturation query"])
                          (some #(when-let [bytes (prop object %)] (not= 1 (count bytes))) [0x435 0x436])
                          (conj [:substitution-count "an unsupported substitution count query"])
                          (some #(prop object %) [0x42e 0x42f]) (conj [:implicit-stereo "implicit hydrogen stereochemistry"])
                          (unsupported-orders (:id object)) (conj [:ordered-stereo "an incomplete tetrahedral bond ordering"])
                          (and (< 1 (number-prop object 0x446 0)) (not (stereo-groups (:id object))))
                          (conj [:enhanced-stereo "enhanced stereochemistry without a supported tetrahedral bond configuration"]))
                 0x8005 (cond-> []
                          (not ((some-fn bond-orders query-orders) (number-prop object 0x600 1)))
                          (conj [:bond-order "an unsupported bond order"])
                          (not (#{0 1 2 3} (number-prop object 0x606 0)))
                          (conj [:bond-topology "an unsupported bond topology"])
                          (not (#{0 1 2 3 4 5 6 7} (number-prop object 0x607 0)))
                          (conj [:reaction-center "an unsupported reacting-centre value"]))
                 0x8003 (when (or (pos? (number-prop object 0x500 0)) (pos? (number-prop object 0x502 0)))
                          [[:relative-stereo "relative or racemic stereochemistry"]])
                 nil)]
         [feature description] unsupported]
     {:kind :unsupported-chemistry :feature feature :object (:id object)
      :items (case (:tag object)
               0x8004 #{[:nodes (:id object)]} 0x8005 #{[:bonds (:id object)]}
               (set (for [node (tree-seq #(seq (:children %)) :children object) :when (= 0x8004 (:tag node))]
                      [:nodes (:id node)])))
      :message (str "The source contains " description ". CDX/CDXML retain it; MOL/SMILES conversion is not yet supported.")})))

(defn read [tree]
  (let [native-id (source/maximum-id tree)
        tree (literal-labels/restore tree)
        tree (circular-artwork/restore tree (color-table tree)
                                      (coord-prop tree 0x807 (:line-width m/reference-style)))
        {:keys [tree aliases]} (chords/restore tree)
        tree (bold-stroke/recognize (stereo/normalize-tree (reactions/redirect-arrows tree aliases)))
        fonts (font-table tree) colors (color-table tree)
        source-id (atom (max native-id (source/maximum-id tree)))
        fresh-id #(swap! source-id inc)
        style (document-style tree fonts colors)
        bracket-lips (bracket-format/read-lips tree)
        bracket-annotations (bracket-format/read-annotations tree #(apply str (map :text (text-runs % fonts colors))))
        bracket-captions (into #{} (map :caption) (vals bracket-annotations))
        symbol-attachments (decorations/attachments tree)
        atom-marks (decorations/groups symbol-attachments #(object-style % colors))
        objects (source/objects tree)
        positions (into {} (keep (fn [object]
                                  (when (and (= 0x8004 (:tag object)) (prop object 0x200))
                                    [(:id object) (cdx/read-point (prop object 0x200))]))) objects)
        bonds (filter #(= 0x8005 (:tag %)) objects)
        incident (reduce (fn [index bond]
                           (reduce #(update %1 %2 (fnil conj []) bond) index (bond-end-ids bond)))
                         {} bonds)
        {:keys [orders unsupported]} (read-ordered-stereo objects bonds)
        stereo-groups (read-stereo tree incident orders)
        groups (into {} (keep (fn [node]
                                (when (= 0x8004 (:tag node))
                                  (when-let [group (read-abbreviation node (:bond-length style) colors
                                                                     (get incident (:id node)) stereo-groups symbol-attachments)]
                                    [(:id node) group])))) objects)
        attached (reduce-kv (fn [index node {:keys [bond-order]}]
                              (reduce (fn [index [port bond]] (assoc-in index [bond node] port))
                                      index (map-indexed vector bond-order))) {} groups)
        warnings (chemical-warnings tree (into (set (keys groups)) (mapcat :port-ids (vals groups))) stereo-groups unsupported)
        absolute? (some #(pos? (number-prop % 0x501 0)) (stereo/fragments tree))
        result (atom (cond-> (assoc m/blank :style style)
                       (seq warnings) (assoc :warnings warnings)
                       (:edited-aromatic-artwork? tree)
                       (update :warnings (fnil conj [])
                               {:kind :edited-aromatic-artwork
                                :message "A modified aromatic circle group is retained as individual curves and bonds."})
                       absolute? (assoc :mol-chiral 1)))]
    (letfn [(visit [object path inherited-caption-spacing]
              (let [caption-spacing (or (caption-line-spacing object) inherited-caption-spacing)
                    id (if (pos? (:id object)) (:id object) (fresh-id))
                    p (some-> (prop object 0x200) cdx/read-point)
                    restored-curve (arrow-curves/restore object colors (:line-width style))
                    layer (when (#{0x8006 0x8007 0x8008} (:tag object)) (artwork-layers/read-layer object))
                    common (cond-> {:cdx-path path :style (object-style object colors)}
                             (prop object 0xa) (assoc :z-order (signed-prop object 0xa 0))
                             (some? layer) (assoc :layer layer))]
                (case (:tag object)
                  0x8004
                  (let [text (first (filter #(= 0x8006 (:tag %)) (:children object)))
                        runs (text-runs text fonts colors (signed-prop object 0x421 0))
                        box (prop text 0x204)
                        alignment (number-prop text 0x705 1)
                        justification (if-let [data (prop text 0x823)] (cdx/integer data true) 0)
                        label-pos (some-> (prop text 0x200) cdx/read-point)
                        label-box (when box [(cdx/read-point (subvec box 0 8)) (cdx/read-point (subvec box 8 16))])
                        vertical? (#{5 4} alignment)
                        line-height (when (and vertical? label-pos label-box)
                                      (/ (- (get-in label-box [1 1]) (second label-pos))
                                         (get-in @result [:style :font-size])))]
                    (swap! result assoc-in [:nodes id]
                           (merge common {:pos p} (atom-chemistry object)
                                  (atom-number-data object tree fonts colors)
                                  (read-cip-label object tree :nodes p fonts colors)
                                  (when-let [order (orders id)] {:tetrahedral-order order})
                                  (when-let [group (stereo-groups (:id object))]
                                    (assoc (stereo-label-data object tree p fonts colors) :stereo-group group))
                                  (when-let [group (get-in groups [id :fragment])]
                                    {:abbreviation group
                                     :abbreviation-axis (v/translate p (v/normalize (:direction group) (:bond-length style)))})
                                  (when (or (prop object 0x442) (prop object 0x443)) {:label-visibility :show})
                                  (when (prop object 0x444) {:hide-hydrogens? true})
                                  (when-let [marks (atom-marks id)] {:chemical-symbols marks})
                                  (when (seq runs) {:label-runs runs :label (apply str (map :text runs))
                                                   :label-anchor (get {-1 :end 1 :middle} justification :start)
                                                   :label-reverse? (= 3 alignment)
                                                   :label-alignment (cond
                                                                      ;; ChemDraw can save a centred glyph with a
                                                                      ;; left-justified origin at its leading edge.
                                                                      (and (= alignment 2)
                                                                           (or (= justification 1)
                                                                               (= 1 (count runs) (count (:text (first runs)))))) :center
                                                                      :else (get {5 :below 4 :above} alignment))
                                                   :label-pos label-pos})
                                  (when line-height {:style (assoc (:style common) :line-height line-height)})
                                  (when label-box {:label-box label-box}))))
                  0x8005
                  (let [[a b] (map positions (bond-end-ids object))
                        middle (when (and a b) (v/scale (v/translate a b) 0.5))]
                    (swap! result assoc-in [:bonds id]
                           (reduce-kv m/set-bond-port
                                      (merge common (read-bond-data object (show-reaction-centre? tree true))
                                             (read-cip-label object tree :bonds middle fonts colors))
                                      (get attached id {}))))
                  0x8006
                  (when-not (bracket-captions id)
                    (let [runs (text-runs object fonts colors)
                          rotation (coord-prop object 0x205 0)]
                      (swap! result assoc-in [:objects id]
                             (cond-> (merge common {:kind :text :pos p :runs runs :text (captions/text runs)}
                                            (caption-wrap object runs)
                                            (case (signed-prop object 0x701 0) -1 {:text-anchor "end"} 1 {:text-anchor "middle"} {}))
                               caption-spacing (assoc-in [:style :line-spacing] caption-spacing)
                               (not (zero? rotation)) (assoc :rotation rotation)
                               (decorations/overall-charge? object) (assoc :overall-charge? true)))))
                  0x8007
                  (cond
                    (and (= 1 (number-prop object 0xa00 0)) (= 32 (number-prop object 0xa02 0))
                         (pos? (number-prop object 0x11 1)))
                    (when-let [arrow (legacy-retrosynthetic-arrow object (:style @result))]
                      (swap! result assoc-in [:objects id]
                             (merge common arrow {:style (merge (:style common) (:style arrow))})))
                    (source/line-graphic? object)
                    (when (pos? (number-prop object 0x11 1))
                      (if-let [line (legacy-line object)]
                        (swap! result assoc-in [:objects id] (merge common line))
                        (swap! result update :warnings (fnil conj [])
                               {:kind :unsupported-graphic
                                :message "An unsupported line graphic is retained in the ChemDraw source."})))
                    (source/shape-type object)
                    (when (pos? (number-prop object 0x11 1))
                      (if-let [shape (shapes/read-shape (source/shape-type object) (:properties object))]
                        (swap! result assoc-in [:objects id] (merge common shape))
                        (swap! result update :warnings (fnil conj [])
                               {:kind :unsupported-graphic
                                :message "An unsupported rectangle or oval is retained in the ChemDraw source."})))
                    (source/bracket-graphic? object)
                    (when-let [mark (read-bracket object (bracket-lips id))]
                      (let [{:keys [properties position]} (bracket-annotations id)
                            bracket (merge common mark properties)
                            automatic (when position (:pos (drawing/bracket-annotation @result bracket)))]
                        (swap! result assoc-in [:objects id]
                               (cond-> bracket
                                 (and automatic (> (v/distance automatic position) 0.01))
                                 (assoc :annotation-pos position)))))
                    (source/plus-symbol? object)
                    (let [box (prop object 0x204)
                          [a b] (when (= 16 (count box))
                                  (mapv #(cdx/read-point (vec %)) (partition 8 box)))
                          center (if a (v/scale (v/translate a b) 0.5) p)
                          span (when a (mapv abs (v/displacement a b)))]
                      (when center
                        (swap! result assoc-in [:objects id]
                               (cond-> (merge common (m/plus-mark @result center))
                                 (and span (every? pos? span)) (assoc :span span))))))
                  (0x8021 0x8027)
                  (when-not (or (arrow-curves/carrier? object) (chords/hidden? object))
                    (let [arrow (->> (read-arrow object (:style @result))
                                     (arc/restore object)
                                     (with-native-dash-starts object))
                          arrow (cond-> arrow (arrows/mixed-equilibrium-barbs? arrow)
                                  (assoc :equilibrium-head-profile :native))]
                      (when (and (:from arrow) (:to arrow))
                        (swap! result assoc-in [:objects id]
                               (merge common arrow {:style (merge (:style common) (:style arrow))})))))
                  0x8008
                  (when-let [arrow (read-curve object (:style @result))]
                    (when (pos? (number-prop object 0x11 1))
                      (let [properties (:properties object)
                            closed? (shapes/closed-outline? properties arrow)
                            shape (when closed? (shapes/read-closed-curve properties arrow))]
                        (when (and closed? (nil? shape))
                          (swap! result update :warnings (fnil conj [])
                                 {:kind :unsupported-curve-style
                                  :items #{[:objects id]}
                                  :message "A closed curve's native styling is approximated. CDX and CDXML retain the original style."}))
                        (swap! result assoc-in [:objects id]
                               (if shape (merge common shape)
                                 (merge common arrow {:style (merge (:style common) (:style arrow))}))))))
                  (if restored-curve
                    (swap! result assoc-in [:objects id] (merge common restored-curve))
                    (do
                      (when (arrow-curves/group? object)
                        (swap! result update :warnings (fnil conj [])
                               {:kind :edited-arrow-curves
                                :message "A modified arrow is retained as individual curves."}))
                      ;; Old graphics shadowed by a modern arrow are deliberately not drawn twice.
                      (doseq [[i child] (map-indexed vector (:children object))
                              :when (not (source/superseded-graphic? child))]
                        (visit child (conj path :children i) caption-spacing)))))))]
      (visit tree [] nil)
      (let [{document :document fill-graphics :graphics} (fills/read-fills tree @result colors)
            document (assoc document :last-id @source-id)
            {:keys [document graphics]} (circular/read-circles tree document colors)
            order-warning (circular/ring-order-warning tree @result)
            document (cond-> document
                       (seq graphics) (update :objects #(apply dissoc % (vals graphics)))
                       order-warning (update :warnings (fnil conj []) order-warning))
            groups (layout/read-groups tree document)
            document (cond-> document (seq groups) (assoc :groups groups))
            document (layout/restore tree document)
            document (attach-brackets document tree fonts)
            document (labels/restore tree document)
            document (decorations/restore-radicals tree document symbol-attachments)
            {:keys [document expanded-ends]} (anchors/restore tree document symbol-attachments)
            document (label-margins/restore tree document)
            document (alternatives/read-definitions tree document)
            document (double-position/restore tree document)
            document (attach-analysis-captions document tree)
            document (mol-data/restore tree document)
            free-arrows (reactions/read-free-arrows tree document)
            {:keys [schemes corrected-arrows restored-captions free-captions reoriented-maps? merged-routes?
                    legacy-retro-roles? ignored-reaction-steps kept-free-arrows restored-route-arrows
                    restored-reagent-atoms restored-condition-sides?]}
            (reactions/read-schemes tree document free-arrows)
            unlinked (remove (into #{} (mapcat :arrows) (mapcat val schemes)) free-arrows)
            document (cond-> (reduce #(assoc-in %1 [:objects %2 :free-reaction-arrow?] true) document unlinked)
                       (seq schemes) (assoc :schemes schemes)
                       (seq kept-free-arrows)
                       (update :warnings (fnil conj [])
                               {:kind :restored-free-reaction-arrows
                                :items (into #{} (map #(vector :objects %)) kept-free-arrows)
                                :message "Kept unlinked arrows separate after ChemDraw assigned them to reactions."})
                       (seq restored-route-arrows)
                       (update :warnings (fnil conj [])
                               {:kind :restored-reaction-routes
                                :items (into #{} (map #(vector :objects %)) restored-route-arrows)
                                :message "Recovered saved reaction steps after ChemDraw regrouped the drawing."})
                       (seq corrected-arrows)
                       (update :warnings (fnil conj [])
                               {:kind :restored-reaction-roles
                                :items (into #{} (map #(vector :objects %)) corrected-arrows)
                                :message "Restored saved reaction roles after ChemDraw assigned separate molecules to a step."})
                       (seq restored-captions)
                       (update :warnings (fnil conj [])
                               {:kind :restored-reaction-conditions
                                :items (into #{} (map #(vector :objects %)) restored-captions)
                                :message "Restored saved links between reaction captions and their arrows."})
                       (seq restored-reagent-atoms)
                       (update :warnings (fnil conj [])
                               {:kind :restored-reaction-reagents
                                :items (into #{} (map #(vector :nodes %)) restored-reagent-atoms)
                                :message "Restored saved links between molecular reagents and their reaction steps."})
                       (seq free-captions)
                       (update :warnings (fnil conj [])
                               {:kind :restored-free-captions
                                :items (into #{} (map #(vector :objects %)) free-captions)
                                :message "Kept saved captions separate after ChemDraw added them to a reaction step."}))
            native-source (cond-> {:tree tree :baseline document}
                            (or merged-routes? legacy-retro-roles? (seq corrected-arrows) (seq restored-captions)
                                restored-condition-sides? (seq restored-reagent-atoms) (seq free-captions))
                            (assoc :restored-reaction-roles? true)
                            reoriented-maps? (assoc :reoriented-reaction-maps? true)
                            (seq ignored-reaction-steps) (assoc :ignored-reaction-steps ignored-reaction-steps)
                            (seq graphics) (assoc :aromatic-graphics graphics)
                            (seq fill-graphics) (assoc :ring-fill-graphics fill-graphics))]
        ;; Compare the repaired pose with the native pose when writing the file back.
        (reduce-kv mechanism-arrows/refit-recovered-ends
                   (assoc document :cdx-source native-source)
                   expanded-ends)))))

(def label-keys [:elem :element-list :label :mol-alias :generic-nickname :label-runs :label-face :label-visibility :label-alignment :hide-hydrogens?
                 :style :charge :isotope :radical :hydrogen-count :attachment-point])

(defn- drawn-charge? [node]
  (some (comp symbols/charge-signs :symbol) (symbols/marks node)))
(def caption-keys [:text :runs :style :text-anchor :rotation :wrap-width :wrap-breaks])

(defn regenerate-label? [before after]
  (or (not= (select-keys before label-keys) (select-keys after label-keys))
      (not= (boolean (drawn-charge? before)) (boolean (drawn-charge? after)))
      (not= (boolean (symbols/electron? before)) (boolean (symbols/electron? after)))
      (some #(and (contains? before %) (not (contains? after %))) [:label-pos :label-box])))

(defn export-resources [document tree annotations]
  (let [baseline (get-in document [:cdx-source :baseline])
        hidden (keep :abbreviation (vals (:nodes document)))
        marked (filter #(seq (symbols/marks %)) (mapcat #(vals (:nodes %)) hidden))
        all-entities (concat (vals annotations) (vals (:nodes document)) (vals (:bonds document)) (vals (:objects document))
                             (mapcat :chemical-symbols (concat (vals (:nodes document)) marked))
                             (mapcat #(concat (vals (:nodes %)) (vals (:bonds %))) hidden))
        entities (concat (vals annotations) marked
                         (for [[id node] (:nodes document)
                               :let [before (get-in baseline [:nodes id])]
                               :when (or (nil? before) (regenerate-label? before node))] node)
                         (for [[id object] (:objects document)
                               :when (or (seq (m/bracket-crossings object))
                                         (and (= :text (:kind object))
                                              (not= (select-keys object caption-keys)
                                                    (select-keys (get-in baseline [:objects id]) caption-keys))))] object)
                         (keep #(when (= :bracket (:kind %)) (drawing/bracket-annotation document %))
                               (vals (:objects document))))
        runs (mapcat #(concat (:label-runs %) (:runs %)) entities)
        names (remove nil? (concat (when (seq entities) [(get-in document [:style :font] "Helvetica")])
                                  (map #(get-in % [:style :font]) entities) (map :font runs)))
        fonts (text/unicode-fonts (font-table tree) names)
        original-colors (color-table tree)
        colors (reduce (fn [colors color]
                         (if (or (nil? color) (some #{color} colors)) colors
                             (if (re-matches #"#[0-9a-fA-F]{6}" color) (conj colors color)
                                 (throw (ex-info "CDX colors must use six-digit hexadecimal values" {:color color})))))
                       original-colors (concat [(get-in document [:style :color])]
                                                  (map #(get-in % [:style :color]) all-entities) (map :color runs)
                                                  (for [{:keys [circle-style face-styles]} (mapcat :systems (m/current-aromatic document))
                                                        ink (cons circle-style (vals face-styles))]
                                                    (:color ink))
                                                  (map (comp str/lower-case val)
                                                       (mapcat :ring-fills (cons document hidden)))))]
    {:fonts fonts :colors colors :tree (cond-> tree
                                        (not= fonts (font-table tree)) (assoc-in [:properties 0x100] (text/write-fonts fonts))
                                        (not= colors original-colors) (source/append-colors (drop (count original-colors) colors)))}))

(defn color-id [resources color]
  (first (keep-indexed #(when (= color %2) %1) (:colors resources))))

(defn styled-string [document resources entity runs]
  (let [style (drawing/style document entity)]
    (text/write-runs
     (mapv (fn [run]
             (assoc run :font-id (text/font-id (:fonts resources) (or (:font run) (:font style)))
                        :size (or (:size run) (:font-size style))
                        :color-id (color-id resources (or (:color run) (:color style))))) runs))))

(defn patch-child [object matches? patch]
  (update object :children
          (fn [children]
            (if-let [index (first (keep-indexed #(when (matches? %2) %1) children))]
              (update children index patch)
              (conj (vec children) (patch nil))))))

(defn patch-tag-text [tag name properties]
  (patch-child (assoc-in (or tag {:tag 0x8011 :id 0 :properties {0xd00 [0 0]}}) [:properties 0x8] name)
               #(= 0x8006 (:tag %))
               #(update (or % {:tag 0x8006 :id 0 :children []}) :properties merge properties)))

(defn write-stereo-labels [tree document annotations resources]
  (if-not (seq (m/stereo-groups document)) tree
    (letfn [(visit [object]
              (if (and (= 0x8004 (:tag object)) (get-in document [:nodes (:id object) :stereo-group]))
                (let [{:keys [runs style pos]} (get annotations (:id object))
                      label (m/stereo-group-label (stereo/native-group object))
                      shown? (boolean (and label pos))
                      object (assoc-in object [:properties 0x445] [(if shown? 1 0)])]
                  (if-not shown? object
                    (let [runs (assoc-in runs [0 :text] label)
                          box (typography/bounds style {} runs pos)
                          properties {0x200 (cdx/point pos)
                                      0x204 (vec (mapcat cdx/point box))
                                      0x700 (styled-string document resources {:style style} runs)
                                      0x707 [0 0]}]
                      (patch-child object stereo/marker? #(patch-tag-text % stereo/marker-name properties)))))
                (update object :children #(mapv visit %))))]
      (visit tree))))

(defn- write-cip-labels [tree document baseline layouts resources]
  (if (or (seq (cip/marked-items document)) (seq (cip/marked-items baseline)))
    (letfn [(visit [object]
              (let [kind (case (:tag object) 0x8004 :nodes 0x8005 :bonds nil)
                    item [kind (:id object)]
                    show? (some? (get-in document (conj item :cip-label)))]
                (if (and kind (or show? (get-in baseline (conj item :cip-label))))
                  (let [[show code names] (descriptor-properties kind)
                        {:keys [pos box runs style value]} (get layouts item)
                        descriptor (first (keep (fn [[code label]] (when (= label value) code)) names))
                        object (cond-> (assoc-in object [:properties show] [(if show? 1 0)])
                                 descriptor (assoc-in [:properties code] [descriptor])
                                 (nil? descriptor) (update :properties dissoc code))]
                    (if-not descriptor
                      (update object :children #(filterv (complement stereo/descriptor?) %))
                      (patch-child object stereo/descriptor?
                        #(patch-tag-text % stereo/descriptor-name
                           {0x200 (cdx/point pos) 0x204 (vec (mapcat cdx/point box))
                            0x707 [0 0] 0x700 (styled-string document resources {:style style} runs)}))))
                  (update object :children #(mapv visit %)))))]
      (visit tree))
    tree))

(defn node-properties [document resources id node]
  (let [{:keys [elements generic-names exclude? nickname?] :as query} (:element-list node)
        generic (when nickname? (atoms/native-generic-atom query))
        bare-generic? (and generic (= generic (:label node)))
        {:keys [exact maximum as-drawn]} (:substitution-count node)
        exact (if as-drawn (atom-query/heavy-degree document id) exact)
        ring-code (get-in atom-query/ring-bond-counts [(:ring-bond-count node) :cdx])
        unsaturation-code (get-in atom-query/unsaturation-modes [(:unsaturation node) :cdx])]
    (when (> (or exact 0) 255)
      (throw (ex-info "CDX and CDXML allow at most 255 substituents in an exact count. Use MOL, SDF or editable SVG for this as-drawn query."
                      {:kind :substitution-count :atom id})))
    (cond-> {0x200 (cdx/point (:pos node))
             0x402 (cdx/bytes (atoms/atomic-numbers (:elem node :C) 6) 2)}
                 query (-> (dissoc 0x402) (assoc 0x400 (cdx/bytes (cond bare-generic? 7 nickname? 3 :else 2) 2)))
                 (seq elements) (assoc 0x403 (cdx/element-list {:numbers (mapv atoms/atomic-numbers elements)
                                                               :exclude? exclude?}))
                 (and (seq generic-names) (not bare-generic?))
                 (assoc 0x441 (text/generic-list {:names generic-names :exclude? exclude?}))
                 bare-generic? (assoc 0x433 (into [0 0] (text/utf8 generic)))
                 (abbreviations/r-group? node) (-> (dissoc 0x402) (assoc 0x400 (cdx/bytes 7 2) 0x433 r-nickname-bytes))
                 (m/attachment-point? node) (-> (dissoc 0x402) (assoc 0x400 (cdx/bytes 12 2)))
                 (and (m/attachment-point? node) (pos? (:attachment-point node)))
                 (assoc 0x44b (cdx/bytes (:attachment-point node) 1))
                 (:charge node) (assoc 0x421 (cdx/bytes (:charge node) 1))
                 (:isotope node) (assoc 0x420 (cdx/bytes (:isotope node) 2))
                 (:radical node) (assoc 0x422 (cdx/bytes (:radical node) 1))
                 (= 0 (:hydrogen-query node)) (assoc 0x424 [])
                 (some? ring-code) (assoc 0x425 (cdx/bytes ring-code 1))
                 unsaturation-code (assoc 0x426 (cdx/bytes unsaturation-code 1))
                 (some? maximum) (assoc 0x435 (cdx/bytes maximum 1))
                 (some? exact) (assoc 0x436 (cdx/bytes exact 1))
                 (or (some? ring-code) unsaturation-code (:substitution-count node) (= 0 (:hydrogen-query node)))
                 (assoc 0x43a [1])
                 (seq (:atom-number node)) (assoc 0x439 (into [0 0] (text/utf8 (:atom-number node)))
                                                  0x43c [(if (:atom-number-hidden? node) 0 1)])
                 (contains? node :hydrogen-count) (assoc 0x42b (cdx/bytes (:hydrogen-count node) 2))
                 (= :show (:label-visibility node)) (assoc 0x442 [] 0x443 [])
                 (:hide-hydrogens? node) (assoc 0x444 [])
                 (get-in node [:style :color]) (assoc 0x301 (cdx/bytes (color-id resources (get-in node [:style :color])) 2)))))

(defn native-label-runs [document id]
  (let [node (get-in document [:nodes id])]
    (cond
      (:mol-alias node) (drawing/atom-runs document id)
      (seq (:label-runs node))
      (->> (drawing/atom-runs document id)
           (map #(if (:formula? %) (update % :face (fn [face] (bit-or (bit-and face 31) 96))) %))
           (partition-by #(dissoc % :text :start))
           (mapv #(assoc (first %) :text (apply str (map :text %)))))
      :else (let [runs (drawing/atom-runs document id)
            isotope (when (and (:isotope node) (not (and (= :H (:elem node)) (#{2 3} (:isotope node))))) (first runs))
            runs (vec (if isotope (rest runs) runs))
            radical (when (and (pos? (:radical node 0))
                               (not-any? #(= :electron (:symbol %)) (symbols/marks node))) (peek runs))
            runs (if radical (pop runs) runs)
            charge (if (drawn-charge? node) 0 (:charge node 0))
            charge-run (when-not (zero? charge) (peek runs))
            formula (if charge-run (pop runs) runs)
            sign (when charge-run (if (pos? charge) "+" "-"))
            face (:label-face node 0)]
        (vec (concat (when isotope [isotope])
                     (when (seq formula)
                       [{:text (str (apply str (map :text formula)) (when (= 1 (abs charge)) sign))
                         :face (if (:element-list node) face (bit-or 96 face))}])
                     (when (> (abs charge) 1)
                       [{:text (str (abs charge)) :face (bit-or 64 face)} {:text sign :face (bit-or 96 face)}])
                     (when radical [(assoc radical :face (bit-or 97 face))])))))))

(defn- ordered-stereo-properties [document id]
  (when-let [order (m/tetrahedral-order document id)]
    {0x430 [7] 0x431 (vec (mapcat #(cdx/bytes % 4) order))}))

(defn node-tree [document resources id node]
  {:tag 0x8004 :id id :properties (if (:mol-alias node)
                                    (assoc (select-keys (node-properties document resources id node) [0x200 0x301 0x424 0x425 0x426 0x435 0x436 0x439 0x43a 0x43c])
                                           0x400 [0 0])
                                    (merge (node-properties document resources id node) (ordered-stereo-properties document id)))
   :children (let [runs (native-label-runs document id)
                   {:keys [native-pos native-box anchor alignment]} (drawing/label-layout document id)]
               (if (seq runs)
                 [{:tag 0x8006 :id 0
                   :properties {0x700 (styled-string document resources node runs) 0x200 (cdx/point native-pos)
                                0x204 (vec (mapcat cdx/point native-box))
                                0x701 (cdx/bytes (get {"end" -1 "middle" 1} anchor 0) 1)
                                0x823 (cdx/bytes (get {"end" -1 "middle" 1} anchor 0) 1)
                                0x705 (cdx/bytes (get {:center 2 :right 3 :above 4 :below 5} alignment 1) 1)} :children []}] []))})

(defn- decorative-bold? [bond]
  (and (= :bold (:display bond)) (m/plain-single-bond? bond)))

(defn bond-tree [resources id bond]
  (let [dative? (m/dative-bond? bond)
        [a b] (if dative? (m/dative-ends bond) (m/ends bond))
        order (or (query-order-codes (:query-order bond))
                  (if dative? 4096 (get {1 1 2 2 3 4 1.5 128} (:order bond 1) 1)))
        topology (topology-codes (:topology bond))
        centre (reacting-centre-codes (:reaction-center bond))]
    (cond-> {:tag 0x8005 :id id :children []
             :properties (cond-> (merge (geometry-style-properties (:style bond))
                                {0x604 (cdx/bytes a 4) 0x605 (cdx/bytes b 4)
                                 0x600 (cdx/bytes order 2)
                                 0x601 (cdx/bytes (get display-codes (:display bond :solid) 0) 2)})
                   (:hidden? bond) (assoc 0x11 [0])
                   (some? (:z-order bond)) (assoc 0xa (cdx/bytes (:z-order bond) 2))
                   topology (assoc 0x606 (cdx/bytes topology 1))
                   centre (assoc 0x607 [centre] 0x60f [(if (:reaction-center-hidden? bond) 0 1)])
                   (some? (:display2 bond)) (assoc 0x602 (cdx/bytes (get {:solid 0 :dash 1} (:display2 bond)) 2))
                   (some? (:double-side bond)) (assoc 0x603 (double-position/explicit-position (:double-side bond)))
                   (get-in bond [:style :color]) (assoc 0x301 (cdx/bytes (color-id resources (get-in bond [:style :color])) 2)))}
      true (spacing/preserve-relative (:style bond))
      (decorative-bold? bond) bold-stroke/authored)))

(defn ordered-native-ports [document id {:keys [point port connections]} abbreviation]
  (let [linked (sort-by (comp :index val) connections)]
    (if (seq linked)
      (mapv (fn [[bond {:keys [atom pos]}]] {:bond bond :atom atom :pos (point pos)}) linked)
      (let [[_ bond] (first (abbreviations/external-bonds document id))]
        [{:atom (or (get-in abbreviation [:ports 0 :atom]) (:attachment abbreviation))
          :pos port :display (port-display bond id)}]))))

(defn write-abbreviation [document resources fresh-id object]
  (let [id (:id object)
        {:keys [nodes bonds] :as abbreviation} (get-in document [:nodes id :abbreviation])
        _ (when-not (every? #(or (atoms/simple-label? %) (abbreviations/r-group? %)) (vals nodes))
            (throw (ex-info "An abbreviation contains a display-only label without a chemical identity" {:atom id})))
        {:keys [point] :as placement} (abbreviations/placement document id)
        fragment-id (fresh-id)
        ports (mapv #(assoc % :id (fresh-id)) (ordered-native-ports document id placement abbreviation))
        ids (into {} (map (fn [inner-id] [inner-id (fresh-id)]) (sort (keys nodes))))
        placed-atoms (update-vals nodes #(m/transform-node % point))
        ;; Port bonds count towards implicit hydrogens on the hidden atom.
        placed (reduce (fn [doc {:keys [id atom pos]}]
                         (-> doc (assoc-in [:nodes id] {:pos pos})
                             (assoc-in [:bonds id] {:nodes #{id atom} :order 1})))
                       (assoc document :nodes placed-atoms :bonds bonds) ports)
        atoms (for [[key node] (sort-by key placed-atoms)]
                (assoc (if (or (abbreviations/r-group? node) (seq (symbols/marks node)))
                         (assoc (node-tree placed resources key node) :id (ids key))
                         {:tag 0x8004 :id (ids key) :children [] :properties (node-properties placed resources key node)})
                       :anchor-site [:fragment id [:nodes key]]))
        marks (for [key (sort (keys placed-atoms))
                    mark (drawing/atom-symbols placed key)
                    :let [graphic (decorations/graphic placed #(color-id resources %) (fresh-id) (ids key) mark)]]
                (if-let [[kind _ mark-id] (:anchor-site graphic)]
                  (assoc graphic :anchor-site [:fragment id [kind key mark-id]])
                  graphic))
        stubs (for [{:keys [id pos]} ports]
                {:tag 0x8004 :id id :properties {0x200 (cdx/point pos) 0x400 (cdx/bytes 12 2)} :children []})
        aromatic (circular/abbreviation-markers abbreviation)
        bonds (for [[key bond] (sort-by key bonds)]
                (cond-> (assoc (bond-tree resources (fresh-id) (assoc bond :ends (mapv ids (m/ends bond))))
                               :anchor-site [:fragment id [:bonds key]])
                  (aromatic key) (update :children into (aromatic key))))
        connectors (for [{:keys [id atom display]} ports]
                     (bond-tree resources (fresh-id) {:ends [id (ids atom)] :display display}))
        paint (mapv (fn [{:keys [points colour]}]
                      (fills/fill-curve (fresh-id) points (color-id resources (str/lower-case colour)) nil))
                    (ring-fills/layers (assoc abbreviation :nodes placed-atoms)))
        child {:tag 0x8003 :id fragment-id :properties (when (> (count ports) 1) {0x505 (vec (mapcat #(cdx/bytes (:id %) 4) ports))})
               :children (vec (concat atoms stubs bonds connectors marks paint))}
        child (if (seq paint) (fills/layer-page child (set (map :id paint)) nil) child)
        child (stereo/write-fragment child (into {} (map (fn [[key group]] [(ids key) group]))
                                                (for [[key node] nodes :when (:stereo-group node)] [key (:stereo-group node)])))]
    (-> object
        (update :properties #(cond-> (assoc (dissoc % 0x402 0x431) 0x400 (cdx/bytes 5 2))
                               (> (count ports) 1) (assoc 0x431 (vec (mapcat (fn [port] (cdx/bytes (:bond port) 4)) ports)))))
        (update :children (fn [children] (conj (filterv #(not= 0x8003 (:tag %)) children) child))))))

(defn refresh-abbreviation? [document object abbreviation]
  (or (not-any? #(= 0x8003 (:tag %)) (:children object))
      (when-let [ports (seq (:ports abbreviation))]
        (let [{:keys [connections]} (abbreviations/placement document (:id object))
              order (mapv key (sort-by (comp :index val) connections))]
          (or (not= (count ports) (count order)) (not= order (id-list object 0x431)))))))

(defn sync-attachment-display [document object]
  (let [id (:id object)
        [_ outer] (first (abbreviations/external-bonds document id))
        display (port-display outer id)]
    (update object :children
            (fn [children]
              (mapv (fn [fragment]
                      (if (= 0x8003 (:tag fragment))
                        (let [atoms (:children fragment)
                              stub (some #(when (= 12 (number-prop % 0x400 0)) %) atoms)
                              port (native-port stub (filter #(= 0x8005 (:tag %)) atoms))]
                          (if (and port (not= :solid (:display port)) (not= display (:display port)))
                            (update fragment :children
                                    (fn [nodes]
                                      (mapv (fn [node]
                                              (if (= (:id node) (:connector port))
                                                (let [reversed? (not= (:id stub) (first (bond-end-ids node)))
                                                      presented (attachment-display display reversed?)]
                                                  (assoc-in node [:properties 0x601] (cdx/bytes (display-codes presented) 2)))
                                                node)) nodes)))
                            fragment))
                        fragment)) children)))))

(defn write-abbreviations [document resources tree]
  (if (some :abbreviation (vals (:nodes document)))
    (let [last-id (atom (max (source/maximum-id tree) (m/next-id document)))
          fresh-id #(swap! last-id inc)
          attached (into #{} (comp (mapcat (comp vals :anchors)) (filter :fragment-site) (map (comp second :item)))
                         (vals (:objects document)))]
      (letfn [(visit [object]
                (cond
                  (nil? object) nil
                  (= 0x8004 (:tag object))
                  (let [abbreviation (get-in document [:nodes (:id object) :abbreviation])]
                    (cond
                      (nil? abbreviation) object
                      (or (attached (:id object)) (refresh-abbreviation? document object abbreviation))
                      (write-abbreviation document resources fresh-id object)
                      (nil? (:ports abbreviation)) (sync-attachment-display document object)
                      :else object))
                  :else (update object :children #(mapv visit %))))]
        (visit tree))) tree))

(defn patch-bond [resources id original before after]
  (let [properties (:properties (bond-tree resources id after))
        managed {:ends [0x604 0x605] :nodes [0x604 0x605] :order [0x600] :query-order [0x600] :display [0x601]
                 :display2 [0x602] :double-side [0x603] :topology [0x606]
                 :hidden? [0x11]
                 :reaction-center [0x607 0x60f] :reaction-center-hidden? [0x60f] :z-order [0xa]}
        changed (mapcat (fn [[key tags]] (when (not= (get before key) (get after key)) tags)) managed)
        changed (cond-> (set changed)
                  (:clear-source-stereo? after) (conj 0x60a)
                  (not= (m/dative-bond? before) (m/dative-bond? after)) (conj 0x600)
                  (not= (= :dative-end (:display before)) (= :dative-end (:display after))) (conj 0x604 0x605)
                  (not= (get-in before [:style :color]) (get-in after [:style :color])) (conj 0x301))
        authored? (or (bold-stroke/authored? original) (not (decorative-bold? before)))
        original (-> original bold-stroke/detach coordinate-width/detach)
        original (if (some changed [0x600 0x601 0x602]) (bond-display/detach original) original)]
    (cond-> (-> (reduce (fn [object tag]
                  (update object :properties #(if-let [value (get properties tag)] (assoc % tag value) (dissoc % tag)))) original changed)
                (patch-geometry-style (:style before) (:style after)))
      (and authored? (decorative-bold? after)) bold-stroke/authored)))

(defn point3 [[x y]] (vec (concat (cdx/coordinate x) (cdx/coordinate y) [0 0 0 0])))

(defn arrow-properties [document resources object arc]
  (let [style (arrows/head-style (drawing/style document object)) width (:line-width style)
        no-go (no-go-codes (:no-go object))
        retro? (= :retrosynthetic (:arrow-type object))
        style (cond-> style retro? (assoc :head-center (:head-length style) :head-width (/ (:head-length style) 4)))
        head-type (if retro? :open (:head-type object :solid))
        size (fn [key] (cdx/bytes (js/Math.round (* 100 (/ (get style key) width))) 2))]
    (cond-> {0x208 (point3 (:from object)) 0x207 (point3 (:to object))
             0xa2f (cdx/bytes (get {:solid 1 :hollow 2 :open 3} head-type) 2)
             0xa35 (cdx/bytes (get head-codes (if retro? :full (arrows/head-shape object))) 2)
             0xa36 (cdx/bytes (get head-codes (if retro? :none (arrows/tail-shape object))) 2)
             0xa20 (size :head-length) 0xa30 (size :head-center) 0xa31 (size :head-width)
             0xa01 (cdx/bytes (get line-codes (:line-type object :solid)) 2)
             0x807 (cdx/coordinate width)}
      (get-in object [:style :bold-width]) (assoc 0x806 (cdx/coordinate (:bold-width style)))
      (get-in object [:style :hash-spacing]) (assoc 0x809 (cdx/coordinate (:hash-spacing style)))
      (get-in object [:style :color]) (assoc 0x301 (cdx/bytes (color-id resources (get-in object [:style :color])) 2))
      arc (assoc 0xa21 (cdx/bytes (* 10 (:angle arc)) 2)
                 0x20d (point3 (:center arc))
                 0x20e (point3 (:major arc))
                 0x20f (point3 (:minor arc)))
      (or retro? (= :equilibrium (:arrow-type object)))
      (assoc 0xa33 (cdx/bytes (js/Math.round (* 100 (/ (arrows/shaft-spacing object style) width))) 2))
      (= :equilibrium (:arrow-type object))
      (assoc 0xa34 (cdx/bytes (js/Math.round (* 100 (:equilibrium-ratio object 1))) 2))
      no-go (assoc 0xa3b [no-go]))))

(defn curve-flags [object]
  (bit-or (get {:dash 2 :bold 4} (:line-type object) 0)
          (case (arrows/head-shape object) :full 8 (:half-left :half-right) 32 0)
          (case (arrows/tail-shape object) :full 16 (:half-left :half-right) 64 0)))

(defn bracket-box [{:keys [from to lip bracket-members]}]
  (let [normal (arrows/normal (v/displacement from to))
        reversed? (and (empty? bracket-members) (neg? (v/inner-product lip normal)))]
    (into [] (mapcat cdx/point) (if reversed? [to from] [from to]))))

(defn plus-symbol-properties [document resources object]
  (let [{:keys [line-width color]} (drawing/style document object)]
    {0xa00 [7 0] 0xa07 [8 0]
     0x204 (vec (mapcat cdx/point (drawing/plus-corners object)))
     0x807 (cdx/coordinate line-width)
     0x301 (cdx/bytes (color-id resources color) 2)}))

(defn plus-caption [document {:keys [pos span] :as object}]
  ;; ChemDraw interprets its graphic Plus as a charge marker. A caption
  ;; with chemical interpretation disabled remains a reaction separator.
  (let [style (drawing/style document object)
        caption (assoc object :kind :text :text "+" :text-anchor "middle")
        [[left top] [right bottom]] (typography/bounds style caption [{:text "+"}] [0 0])
        ratio (/ (first span) (- right left))
        ink-centre (v/scale (v/translate [left top] [right bottom]) (/ ratio 2))]
    (-> caption (assoc :pos (v/displacement ink-centre pos))
        (assoc-in [:style :font-size] (* ratio (:font-size style))))))

(def native-repeat-tag-names #{"bracketusage" "polymerrepeat"})
(def bracket-tag-name (text/utf8 "bracketusage"))
(def repeat-pattern-tag-name (text/utf8 "polymerrepeat"))

(defn named-tag? [name object]
  (let [stored (prop object 0x8)]
    (and (= 0x8011 (:tag object)) (or (= name stored) (= (into [0 0] name) stored)))))

(defn write-bracket-label [document resources graphic mark]
  (let [bracket-tag? (partial named-tag? bracket-tag-name)
        ;; ChemDraw can regenerate its connectivity annotation from the pattern.
        graphic (update graphic :children #(filterv (complement (partial named-tag? repeat-pattern-tag-name)) %))]
    (if-let [{:keys [pos box runs]} (drawing/bracket-label document (:id graphic) mark (drawing/style document mark))]
      (let [properties {0x200 (cdx/point pos) 0x204 (vec (mapcat cdx/point box))
                        0x700 (styled-string document resources mark runs) 0x707 [0 0]}]
        (-> graphic (update :properties assoc 0xa24 [3] 0xa25 [(get repeat-pattern-codes (:repeat-connectivity mark) 0)])
            (patch-child bracket-tag? #(patch-tag-text % bracket-tag-name properties))))
      ;; ChemDraw reconstructs the unit from the graphics. Unlabelled marks
      ;; still participate, and omitting their usage avoids a default "n".
      (-> graphic (update :properties dissoc 0xa24 0xa25)
          (update :children #(filterv (complement bracket-tag?) %))))))

(defn- shape-tree [document resources id object]
  (let [style (drawing/style document object)
        color (color-id resources (:color style))
        curve? (seq (:beziers object))
        geometry (if curve? (shapes/curve-properties object style color) (shapes/properties object color))]
    {:tag (if curve? 0x8008 0x8007) :id id :children []
     :properties (cond-> (merge (geometry-style-properties (:style object)) geometry)
                   (some? (:z-order object)) (assoc 0xa (cdx/bytes (:z-order object) 2)))}))

(defn object-tree [document resources id object]
  (case (:kind object)
    :text (let [runs (captions/runs object)
                style (drawing/style document object)
                spacing (write-caption-line-spacing style object runs)
                corners (typography/caption-corners style object runs (:pos object))]
            (text/write-wrap-tag
             {:tag 0x8006 :id id :children (if (:overall-charge? object) [decorations/overall-charge-tag] [])
              :properties (cond-> {0x200 (cdx/point (:pos object))
                                   0x701 (cdx/bytes (get {"end" -1 "middle" 1} (:text-anchor object) 0) 1)
                                   0x700 (styled-string document resources object runs)
                                   0x708 [0]}
                            spacing (assoc 0x707 spacing)
                            (captions/wrap-width? (:wrap-width object)) (assoc 0x703 (cdx/bytes (:wrap-width object) 2))
                            (seq corners) (assoc 0x204 (vec (mapcat cdx/point (partition 2 (v/points-box corners)))))
                            (not (zero? (:rotation object 0))) (assoc 0x205 (cdx/coordinate (:rotation object))))}
             object))
    :plus (object-tree document resources id (plus-caption document object))
    :shape (shape-tree document resources id object)
    :bracket (let [{:keys [line-width color]} (drawing/style document object)
                   graphic {:tag 0x8007 :id id :children []
                            :properties {0xa00 [6 0] 0xa06 [(bracket-codes (:bracket-type object)) 0]
                                         0x204 (bracket-box object) 0x807 (cdx/coordinate line-width)
                                         0x301 (cdx/bytes (color-id resources color) 2)}}]
               (if (seq (m/bracket-crossings object)) (write-bracket-label document resources graphic object) graphic))
    :arrow (let [curved? (or (:control object) (:beziers object))
                 {:keys [arc tag]} (when-not ((:projected-arrows resources #{}) id) (arc/export-arc object))
                 controls (:outer-controls object)
                 points (when curved? (vec (concat [(:from controls (:from object))]
                                                   (mapcat #(take 3 %) (arrows/path object))
                                                   [(:to object) (:to controls (:to object))])))]
             {:tag (if curved? 0x8008 0x8021) :id id :children (cond-> [] tag (conj tag))
              :properties (cond-> (arrow-properties document resources object arc)
                            curved? (assoc 0xa08 (cdx/bytes (curve-flags object) 2)
                                           0xa23 (vec (concat (cdx/bytes (count points) 2) (mapcat cdx/point points)))))})))

(defn patch-bracket [document resources object before after]
  (let [geometry [:from :to :lip]
        color (get-in after [:style :color])]
    (cond-> (patch-geometry-style object (:style before) (:style after))
      (not= (select-keys before geometry) (select-keys after geometry))
      (assoc-in [:properties 0x204] (bracket-box after))
      (not= (:bracket-type before) (:bracket-type after))
      (assoc-in [:properties 0xa06] [(bracket-codes (:bracket-type after)) 0])
      (not= (get-in before [:style :color]) color)
      (update :properties #(if color (assoc % 0x301 (cdx/bytes (color-id resources color) 2)) (dissoc % 0x301)))
      (seq (m/bracket-crossings after)) (#(write-bracket-label document resources % after)))))

(defn patch-shape [document resources object before after]
  (let [{:keys [tag properties]} (shape-tree document resources (:id object) after)
        properties (if (and (= tag 0x8008) (:fill-effect before) (:filled? after)
                            (= (:fill-effect before) (:fill-effect after)))
                     (shapes/preserve-curve-fill properties (:properties object))
                     properties)
        managed (cond-> [0xa3c 0xa37]
                  (= tag 0x8008) (conj 0xa01)
                  (and (:doubled? before) (not (:doubled? after))) (conj 0xa38))]
    (-> (patch-geometry-style object (:style before) (:style after))
        (assoc :tag tag)
        (update :properties #(merge (apply dissoc % managed) properties)))))

(defn patch-arrow [document resources id original object]
  (let [generated (object-tree document resources id object)
        managed (cond-> [0x806 0x809 0xa08 0xa21 0x20d 0x20e 0x20f 0xa23 0xa33 0xa34 0xa3b]
                  (= 0x8007 (:tag original)) (into [0xa00 0xa02 0x204]))
        properties (:properties generated)
        ;; Keep source flags for closure, fill, shading and double curves.
        other-flags (bit-and (number-prop original 0xa08 0) (bit-not 126))
        properties (cond-> properties
                     (and (= (:tag generated) 0x8008) (pos? other-flags))
                     (assoc 0xa08 (cdx/bytes (bit-or other-flags (curve-flags object)) 2)))]
    (if (arrow-curves/group? original)
      (cond-> generated
        (some? (:xml-index original)) (assoc :xml-index (:xml-index original))
        (prop original 0xa) (assoc-in [:properties 0xa] (prop original 0xa)))
      (-> original (assoc :tag (:tag generated))
          (update :children #(into (filterv (complement arc/tagged?) %) (:children generated)))
          (update :properties #(merge (apply dissoc % managed) properties))))))

(defn- arc-needs-curve? [arrow]
  (and (some-> arrow :arc :angle abs pos?) (nil? (arc/native-arc arrow))))

(defn- dash-phase-needs-curves? [{:keys [line-type] :as arrow}]
  (and (= :dash line-type)
       (or (not= (native-dash-starts arrow) (arrows/dash-starts arrow))
           ;; Keep an explicitly imported phase when a free-arrow witness is
           ;; added. Otherwise it reads as a legacy Molsketch dashed line.
           (and (= :none (:arrow-type arrow)) (:dash-starts arrow) (:free-reaction-arrow? arrow)))))

(defn- fitted-arc-head? [document arrow]
  (and (:arc arrow) (:fitted-full-head? (arrows/layout arrow (drawing/style document arrow)))))

(defn- transferable-arrow-curves [document]
  (let [{:keys [baseline tree]} (:cdx-source document)]
    (into {} (filter (fn [[id arrow]]
                      (let [pair? (arrow-curves/curve-pair? arrow)
                            before (get-in baseline [:objects id])
                            edited? #(or (arrow-curves/group? (get-in tree (:cdx-path arrow)))
                                         (not= before arrow)
                                         (not= (drawing/style baseline before) (drawing/style document arrow)))]
                        (or (arc-needs-curve? arrow)
                            (and pair? (:reflected-shafts? arrow))
                            (and (or (arrow-curves/custom-bezier? arrow) (arrow-curves/curved-retrosynthetic? arrow)
                                     (dash-phase-needs-curves? arrow)
                                     (fitted-arc-head? document arrow)
                                     (and pair? (or (nil? (:arc arrow))
                                                    (arrows/custom-equilibrium-heads? arrow)
                                                    (not= 1 (:equilibrium-ratio arrow 1))
                                                    (arrow-curves/elliptical-pair? arrow))))
                                 (edited?))))))
          (:objects document))))

(defn- linked-arrows [document]
  (into #{} (mapcat :arrows) (mapcat val (:schemes (m/retain-schemes document)))))

(defn arrow-warnings [document]
  (let [objects (vals (:objects document))
        transfers (transferable-arrow-curves document)
        curved (set (vals transfers))
        pairs (into #{} (keep (fn [[id arrow]] (when (arrow-curves/curve-pair? arrow) id))) transfers)]
    (cond-> []
      (some #(and (arrow-curves/custom-bezier? %) (not (curved %))) objects)
      (conj "ChemDraw uses a different endpoint or head profile for some Bézier arrows. Use SVG for exact artwork.")
      (some arrow-curves/custom-bezier? curved)
      (conj "Bézier arrows with custom artwork open in ChemDraw as editable curve groups. Molsketch restores their arrow controls.")
      (some arrow-curves/curved-retrosynthetic? curved)
      (conj "Curved retrosynthesis arrows open in ChemDraw as editable curve groups. Molsketch restores their arrow controls.")
      (some #(fitted-arc-head? document %) curved)
      (conj "Curved arrows with fitted shaft joins open in ChemDraw as editable curve groups. Molsketch restores their arrow controls.")
      (some dash-phase-needs-curves? curved)
      (conj "Some dashed arrows open in ChemDraw as editable curve groups to keep the original dash positions.")
      (seq pairs)
      (conj (if (some (linked-arrows document) pairs)
              "Some equilibrium arrows open in ChemDraw as editable curve groups. Linked groups retain a native reaction arrow."
              "Some equilibrium arrows open in ChemDraw as editable curve groups."))
      (some #(and (= :equilibrium (:arrow-type %)) (:arc %) (not (curved %))
                  (or (not= 1 (:equilibrium-ratio % 1)) (arrow-curves/elliptical-pair? %))) objects)
      (conj "ChemDraw may redraw the shafts of unchanged native equilibrium curves. Use SVG for the alignment shown in Molsketch.")
      (some #(and (not (arrow-curves/curve-pair? %)) (arc-needs-curve? %)) curved)
      (conj "Arrows outside ChemDraw’s arc range open as editable curve groups. Molsketch restores the original bend."))))

(defn radical-warnings [document]
  (let [nodes (abbreviations/chemical-nodes document)]
    (cond-> []
      (some #(= 3 (:radical %)) nodes)
      (conj "ChemDraw 18 can reinterpret triplets as singlets or doublets. Molsketch restores supported triplets on reopen when both saved dots and the atom chemistry still match.")
      (some decorations/custom-doublet? nodes)
      (conj "ChemDraw may save an atom with a custom label as unspecified and drop properties such as the hydrogen count. Editable SVG retains the original atom properties."))))

(defn reaction-warnings [document & [tree]]
  (let [steps (mapcat val (:schemes document))
        grouped (layout/reaction-group-ids document)
        projected (if tree (layout/projected-group-ids tree) #{})]
    (cond-> []
      (some (comp seq :pluses) steps)
      (conj "ChemDraw displays plus signs as captions. New and edited native exports retain their reaction-step links for reopening in Molsketch.")
      (seq (set/difference grouped projected))
      (conj "ChemDraw can reassign reaction roles when the arrow and both sides share a group. Check the roles before using the reaction in ChemDraw.")
      (seq (set/intersection grouped projected))
      (conj "ChemDraw opens grouped routes as separate artwork to retain the reaction roles. Molsketch restores the groups on reopen.")
      (routes/parallel-step-arrows? document)
      (conj "ChemDraw 18 can reassign or merge steps with close parallel arrows when it re-saves this drawing.")
      (some (comp next :arrows) steps)
      (conj "ChemDraw 18 can drop shafts and shared conditions from a reaction step on re-save. Molsketch can restore the links when the artwork and participants still match."))))

(declare write write-for-transfer)

(defn- near-chemistry-ovals [document]
  (let [molecules (delay (for [ids (m/components document) :when (> (count ids) 1)
                               :let [positions (map #(get-in document [:nodes % :pos]) ids)
                                     xs (map first positions) ys (map second positions)]]
                           [(apply min xs) (apply min ys) (apply max xs) (apply max ys)]))]
    (into #{} (keep (fn [[id object]]
                      (when (and (= :oval (:shape object)) (empty? (:beziers object)))
                        (let [box (drawing/bounds document [] [id])]
                          (when (some #(v/boxes-intersect? box %) @molecules) id))))) (:objects document))))

(defn bond-warnings
  ([document] (bond-warnings document (when (or (:cdx-source document) (seq (:cdx-imports document))
                                               (seq (m/current-aromatic document)) (seq (spacing/point-bonds document))
                                               (seq (near-chemistry-ovals document))
                                               (label-margins/custom? document)
                                               (some m/dative-bond? (vals (:bonds document)))
                                               (some #(and (= 2 (:order %)) (some #{:dash} [(:display %) (:display2 %)]))
                                                     (abbreviations/chemical-bonds document)))
                                       (write-for-transfer document))))
  ([document tree]
   (let [centre-warning (labels/centre-warning document)]
     (cond-> (into (spacing/warnings document tree) (m/native-aromatic-warnings document))
       (and (label-margins/custom? document) (not (:projected-label-margin? tree)))
       (conj "ChemDraw 18 uses the drawing's label margin. Molsketch retains the individual margins on reopen. Use SVG for the exact artwork.")
       (:aromatic-omissions tree)
       (conj "Some rings use bond lines in ChemDraw. Molsketch restores their circles on reopen. Use SVG or EMF to retain the circular artwork.")
       (some #(seq (m/current-aromatic (:abbreviation %))) (vals (:nodes document)))
       (conj "ChemDraw expands condensed rings as bond lines. Molsketch restores their circle styles when expanding the label.")
       (:aromatic-curve-groups? tree)
       (conj "Circular artwork uses grouped curves over hidden double bonds. For individual bond editing in ChemDraw, use the ordinary bond-line export.")
       (:cross-fragment-edits tree)
       (conj "A joined structure spans native fragments with independent metadata. Verify editing after reopening in ChemDraw.")
       (:unsplit-fragments tree)
       (conj "A split structure still shares a native connection table because it has independent ChemDraw metadata.")
       (some (fn [[id node]]
               (> (count (get-in node [:abbreviation :ports]))
                  (count (abbreviations/external-bonds document id)))) (:nodes document))
       (conj "CDX/CDXML omit unused attachment positions on a partially connected abbreviation. Molsketch and editable SVG retain them.")
       centre-warning (conj centre-warning)
       (bond-display/projected? tree)
       (conj "Dashed double bonds use solid strokes in ChemDraw to preserve their bond orders. Molsketch restores the dashes on reopen. SVG retains the exact artwork.")
       (coordinate-width/projected? tree)
       (conj "Compact coordinate bonds use thinner shafts in ChemDraw, which may also change their length. Molsketch restores the authored width on reopen. Use SVG for exact artwork.")
       (:nonchemical-ovals? tree)
       (conj "Nearby circles and ovals use editable ChemDraw curves to preserve bond orders.")))))

(defn cdx-radical-warnings [document]
  (cond-> (vec (radical-warnings document))
    (some #(and (= 2 (:radical %)) (not (symbols/electron? %)) (not (atoms/simple-label? %)))
          (abbreviations/chemical-nodes (decorations/project-electrons document)))
    (conj "ChemDraw may reinterpret a doublet without an attached electron in binary CDX. Editable SVG retains the original atom properties.")))

(defn binary-caption [object]
  (if (= :text (:kind object))
    (let [runs (or (:runs object) [{:text (:text object)}])
          formatted (captions/expand-script-characters runs)]
      (if (= runs formatted) object
        (captions/with-runs object formatted)))
    object))

(defn- project-binary-captions [document]
  (let [{:keys [tree baseline]} (:cdx-source document)]
    (update document :objects
            (fn [objects]
              (reduce-kv
               (fn [objects id caption]
                 (let [before (get-in baseline [:objects id])
                       path (:cdx-path before)]
                   (if (and path (prop (get-in tree path) 0x709)
                            (= (select-keys before caption-keys) (select-keys caption caption-keys)))
                     objects
                     (assoc objects id (binary-caption caption)))))
               objects objects)))))

(defn stereo-warnings [document tree]
  (cond-> []
    (:split-stereo-groups tree)
    (conj "An enhanced stereo group spans separate ChemDraw fragments or abbreviations. Use V3000 MOL/SDF or CXSMILES to retain the relationship.")
    (some :tetrahedral-order (vals (:nodes document)))
    (conj "ChemDraw 18 can clear stereochemistry stored without drawn wedges after editing and saving. Enable Add stereobonds for ChemDraw when exporting a copy for editing.")))

(defn bracket-warnings [document tree]
  (let [expected (frequencies (map :items (filter #(= :bracketed-group (:feature %)) (:warnings document))))
        retained (frequencies (map second (bracketed-items tree)))]
    (cond-> []
      (some (fn [[items n]] (> n (get retained items 0))) expected)
      (conj "This export omits a bracketed group whose members or crossing bonds are missing.")
      (some bracket-format/custom-lip? (vals (:objects document)))
      (conj "ChemDraw draws its own bracket tips. Molsketch restores the saved tip lengths. Use SVG for the exact artwork.")
      (some #(or (seq (:repeat-head-bonds %)) (seq (:repeat-bond-pairs %))) (vals (:objects document)))
      (conj "CDX/CDXML retain the repeat and its crossing bonds. Explicit head bonds and bond correspondence require V3000 or editable SVG."))))

(defn ring-fill-warnings [document]
  (when (seq (:ring-fills document))
    (let [shapes (count (ring-fills/layers document))]
      (cond-> []
        (pos? shapes) (conj "Ring fills are separate filled curves in ChemDraw. Verify their placement after opening.")
        (< shapes (count (:ring-fills document))) (conj "Ring fills with invalid geometry were omitted.")))))

(defn mol-annotation-warnings [document]
  (cond-> []
    (sdf-data/data-present? document)
    (conj "ChemDraw export omits SDF record titles and fields. Save SDF or editable SVG to retain them.")
    (some :mol-data (vals (:objects document)))
    (conj "ChemDraw receives MOL data labels as captions. Molsketch restores their tagged atom and bond assignments from CDX or CDXML.")
    (some #(= :unsupported-mol (:kind %)) (:warnings document))
    (conj "Some MOL annotations cannot be transferred into ChemDraw. The original file or editable drawing retains them.")
    (some #(seq (get-in % [:abbreviation :mol-display-vectors])) (vals (:nodes document)))
    (conj "CDX/CDXML use the drawing's abbreviation positions. Save MOL, SDF or editable SVG to retain the imported attachment vectors.")
    (some :mol-alias (abbreviations/chemical-nodes document))
    (conj "ChemDraw receives atom aliases as labels and may interpret them as chemistry. Keep MOL, SDF or editable SVG to retain their source atom data.")
    (some #(get-in % [:substitution-count :as-drawn]) (abbreviations/chemical-nodes document))
    (conj "ChemDraw receives each as-drawn substitution query as the current exact count. MOL, SDF and editable SVG retain the as-drawn setting.")
    (some :reaction-center-explicit? (abbreviations/chemical-bonds document))
    (conj "ChemDraw retains the reacting-centre type without the separate MDL centre bit.")))

(defn curve-warnings [document]
  (when (some #(= :hatched (:fill-effect %)) (vals (:objects document)))
    ["ChemDraw 18 can save hatched curves as outlines. Use SVG to retain the hatch appearance."]))

(def page-origin-notice
  "Shifted this export onto the ChemDraw page at its original scale. Editable SVG retains the canvas coordinates.")

(defn- named-entries [names]
  (str/join ", " (for [[name n] (sort-by key (frequencies names))]
                    (str name (when (> n 1) (str " ×" n))))))

(defn- xml-conversion-warnings [tree]
  (let [{objects true fields false} (group-by (comp boolean :object?) (xml-schema/xml-losses tree))]
    (when (or (seq fields) (seq objects))
      (concat
       (for [[element entries] (sort-by key (group-by :element fields))
             :let [names (mapcat :fields entries)
                   scope (case element
                           "CDXML" "document settings"
                           "page" "page fields"
                           "n" "atom fields"
                           "b" "bond fields"
                           "t" "text fields"
                           "s" "text style fields"
                           (str "fields on CDXML " element " records"))]]
         (str "CDX omits " scope " (" (named-entries names) ")."))
       (when (seq objects)
         [(str "CDX omits unsupported CDXML elements (" (named-entries (map :element objects)) ").")])
       ["Save CDXML or the editable drawing to retain the listed source entries."]))))

(declare binary-tree)

(defn export-warnings [document & [circles?]]
  (let [tree (when (or (:cdx-source document) (seq (:cdx-imports document))
                      (seq (m/current-aromatic document)) (seq (m/stereo-group-keys document))
                      (seq (spacing/point-bonds document)) (seq (near-chemistry-ovals document))
                      (some m/dative-bond? (vals (:bonds document)))
                      (label-margins/custom? document)
                      (seq (:groups document))
                      (seq (literal-labels/candidates document))
                      (some #(= :bracketed-group (:feature %)) (:warnings document)))
               (binary-tree document circles?))]
    (cond-> (vec (concat (when (some (fn [[_ number]] (and (some? number) (> number 127)))
                                     (m/stereo-group-keys document))
                           ["ChemDraw 18 can drop stereo group numbers above 127 from CDX. Save CDXML to retain them."])
                         (arrow-warnings document) (reaction-warnings document tree) (cdx-radical-warnings document)
                         (bond-warnings document tree)
                         (stereo-warnings document tree) (bracket-warnings document tree) (ring-fill-warnings document)
                         (mol-annotation-warnings document) (labels/warnings document) (literal-labels/warnings document tree)
                         (curve-warnings document)
                         (source/definition-warnings tree) (drawing/artwork-placeholder-notice document)
                         (drawing/chemdraw-opacity-notice document)
                         (xml-conversion-warnings tree)))
      (:rebased-page? tree) (conj page-origin-notice))))

(defn empty-tree [document]
  (let [s (:style document) id (m/next-id document)
        properties (geometry-style-properties s)
        text-style (fn [face] (vec (concat [3 0 face 0] (cdx/bytes (* 20 (:font-size s)) 2) [3 0])))]
    {:tag 0x8000 :id 0
     :properties (assoc properties
                        0x804 (cdx/bytes (* 1000 (:bond-spacing s)) 2)
                        0x80a (text-style 96)
                        0x80b (text-style 0)
                        0x100 (text/write-fonts {3 {:name (:font s) :charset 65001}})
                        0x300 [2 0 255 255 255 255 255 255 0 0 0 0 0 0])
     :children [{:tag 0x8001 :id id :properties {} :children []}]}))

(defn move-text [text delta]
  (cond-> text
    (prop text 0x200) (update-in [:properties 0x200] #(cdx/point (mapv + (cdx/read-point %) delta)))
    (prop text 0x204) (update-in [:properties 0x204]
                               (fn [box] (vec (concat (cdx/point (mapv + (cdx/read-point (subvec box 0 8)) delta))
                                                       (cdx/point (mapv + (cdx/read-point (subvec box 8 16)) delta))))))))

(defn- clear-text-cache [properties]
  ;; Some binary sources carry a second styled string in 0x0709.
  ;; ChemDraw prefers it over 0x0700 when both are present.
  (dissoc properties 0x703 0x704 0x709))

(defn- patch-caption [document resources id original before after]
  (let [tag-keys [:text :wrap-width :auto-wrap?]
        moved (cond-> (move-text original (mapv - (:pos after) (:pos before)))
                (not= (select-keys before tag-keys) (select-keys after tag-keys)) (text/write-wrap-tag after))]
    (if (= (select-keys after caption-keys) (select-keys before caption-keys))
      moved
      (let [revised? (not= (select-keys after [:text :runs]) (select-keys before [:text :runs]))
            properties (:properties (object-tree document resources id after))
            ;; A rewritten caption is literal text, just like a new caption.
            properties (cond-> properties (not revised?) (dissoc 0x708))]
        (update moved :properties
                (fn [old]
                  (merge (cond-> (clear-text-cache old)
                           revised? (dissoc 0x10)
                           (not= (:rotation before) (:rotation after)) (dissoc 0x205))
                         properties)))))))

(defn patch-node [document resources id original before after]
  (let [replace-fragment? (and (:abbreviation after)
                               (or (not= (:abbreviation before) (:abbreviation after))
                                   (and (:abbreviation-axis before) (:abbreviation-axis after)
                                        (not= (v/displacement (:pos before) (:abbreviation-axis before))
                                              (v/displacement (:pos after) (:abbreviation-axis after))))))
        original (if (and (:replace-source-atom? after)
                          (or (and (not (:abbreviation before)) (some #(prop original %) [0x403 0x404 0x432 0x441]))
                              replace-fragment?
                              (and (nil? (:abbreviation after))
                                   (or (> (number-prop original 0x400 0) 1)
                                       (some #(= 0x8003 (:tag %)) (:children original))))))
                   (-> original
                       (update :properties #(apply dissoc % [0x400 0x403 0x404 0x431 0x432 0x433 0x434 0x441 0x44b]))
                       (cond-> (and (get-in original [:xml :attrs "GenericList"]) (not (prop original 0x441)))
                         (update-in [:xml :attrs] dissoc "GenericList")
                         (and (get-in original [:xml :attrs "ElementList"]) (not (prop original 0x403)))
                         (update-in [:xml :attrs] dissoc "ElementList"))
                       (update :children #(filterv (fn [child] (not= 0x8003 (:tag child))) %))) original)
        changed-label? (regenerate-label? before after)
        generated (if changed-label? (node-tree document resources id after) {:properties (node-properties document resources id after)})
        numbering-changed? (not= (select-keys before [:atom-number :atom-number-hidden?])
                                 (select-keys after [:atom-number :atom-number-hidden?]))
        generated (if numbering-changed? generated (update generated :properties dissoc 0x439 0x43c))
        list-unchanged? (and (or (some #(prop original %) [0x403 0x441]) (native-generic-atom original))
                             (= (:element-list before) (:element-list after))
                             (:element-list before))
        ring-unchanged? (and (= (:ring-bond-count before) (:ring-bond-count after)) (prop original 0x425))
        unsaturation-unchanged? (and (= (:unsaturation before) (:unsaturation after)) (prop original 0x426))
        substitution-changed? (not= (:substitution-count before) (:substitution-count after))
        substitution-native? (some #(prop original %) [0x435 0x436])
        hydrogen-changed? (not= (:hydrogen-query before) (:hydrogen-query after))
        hydrogen-native? (some? (prop original 0x424))
        queries-changed? (or substitution-changed?
                             hydrogen-changed?
                             (not= (select-keys before [:ring-bond-count :unsaturation])
                                   (select-keys after [:ring-bond-count :unsaturation])))
        generated (cond-> generated
                    list-unchanged? (update :properties dissoc 0x400 0x403 0x433 0x441)
                    ring-unchanged? (update :properties dissoc 0x425)
                    unsaturation-unchanged? (update :properties dissoc 0x426)
                    (and substitution-native? (not substitution-changed?)) (update :properties dissoc 0x435 0x436)
                    (and hydrogen-native? (not hydrogen-changed?)) (update :properties dissoc 0x424)
                    (and (not queries-changed?) (or ring-unchanged? unsaturation-unchanged? substitution-native? hydrogen-native?))
                    (update :properties dissoc 0x43a))
        delta (mapv - (:pos after) (:pos before))]
    (cond-> (-> original
                (cond-> substitution-changed? (update :properties dissoc 0x435 0x436)
                        hydrogen-changed? (update :properties dissoc 0x424))
                (update :properties merge (:properties generated))
                (update :children #(mapv (fn [child] (source/translate-tree child delta)) %)))
      (:mol-alias after) (update :properties dissoc 0x402 0x403 0x420 0x421 0x422 0x42b 0x430 0x431 0x441)
      (and (:mol-alias before) (not (:mol-alias after))
           (not (or (m/attachment-point? after) (abbreviations/r-group? after) (:element-list after))))
      (update :properties dissoc 0x400)
      (or (abbreviations/r-group? after) (:element-list after)) (update :properties dissoc 0x402)
      (m/attachment-point? after) (update :properties dissoc 0x402 0x433)
      (and (= 9 (number-prop original 0x400 0)) (nil? (prop original 0x402))) (update :properties dissoc 0x402)
      changed-label? (update :children
                             (fn [children]
                               (let [index (first (keep-indexed #(when (= 0x8006 (:tag %2)) %1) children))
                                     label (first (:children generated))]
                                 (cond
                                   (and (some? index) label)
                                   (update children index #(update % :properties
                                                                   (fn [properties]
                                                                     (merge (clear-text-cache (dissoc properties 0x204))
                                                                            (:properties label)))))
                                   (some? index) (into (subvec children 0 index) (subvec children (inc index)))
                                   label (conj children label)
                                   :else children))))
      (and changed-label? (nil? (:charge after))) (update :properties dissoc 0x421)
      (and changed-label? (nil? (:isotope after))) (update :properties dissoc 0x420)
      (and changed-label? (nil? (:radical after))) (update :properties dissoc 0x422)
      (and numbering-changed? (not (seq (:atom-number after)))) (update :properties dissoc 0x439 0x43c)
      (and (:ring-bond-count before) (nil? (:ring-bond-count after))) (update :properties dissoc 0x425)
      (and (:unsaturation before) (nil? (:unsaturation after)))
      (update :properties dissoc 0x426)
      (and changed-label? (not (contains? after :hydrogen-count))) (update :properties dissoc 0x42b)
      (and changed-label? (not= :show (:label-visibility after))) (update :properties dissoc 0x442 0x443)
      (:clear-source-stereo? after) (update :properties dissoc 0x42e 0x42f 0x437 0x43b)
      (not= (:tetrahedral-order before) (:tetrahedral-order after))
      (update :properties #(merge (dissoc % 0x430 0x431 0x437) (ordered-stereo-properties document id)))
      (or (not= (:stereo-group before) (:stereo-group after))
          (and (:clear-source-stereo? after) (nil? (:stereo-group after))))
      (-> (update :properties dissoc 0x445 0x446 0x447)
          (update :children #(filterv (complement stereo/marker?) %)))
      (and changed-label? (not (:hide-hydrogens? after))) (update :properties dissoc 0x444))))

(defn page-path [tree]
  (first (keep-indexed #(when (= 0x8001 (:tag %2)) [:children %1]) (:children tree))))

(declare write-edited)

(defn fragment-containing [tree tag id]
  (letfn [(find-path [object path]
            (if (and (= 0x8003 (:tag object))
                     (some #(and (= tag (:tag %)) (= id (:id %))) (:children object)))
              path
              (some (fn [[i child]] (find-path child (conj path :children i)))
                    (map-indexed vector (:children object)))))]
    (find-path tree [])))

(defn append-connection-children [tree host-path incoming children]
  (let [host (get-in tree host-path)]
    (cond-> (update-in tree (conj host-path :children) into (map #(dissoc % :xml-index) children))
      (> (number-prop incoming 0x501 0) (number-prop host 0x501 0))
      (assoc-in (conj host-path :properties 0x501) (prop incoming 0x501)))))

(def ^:private internal-object-tag-prefixes (mapv text/utf8 ["/CS/CD/" "/molsketch/"]))

(defn- fragment-data-tag? [{:keys [tag properties children xml] :as object}]
  (when (= 0x8011 tag)
    (let [name (text/object-tag-payload (prop object 0x8))
          value (prop object 0xd05)]
      (and (seq name) (empty? children)
           (not-any? #(= % (take (count %) name)) internal-object-tag-prefixes)
           (every? #{0x8 0xd00 0xd03 0xd04 0xd05} (keys properties))
           (every? #{"id" "Name" "TagType" "Tracking" "Persistent" "Value"} (keys (:attrs xml)))
           (not-any? map? (:children xml))
           (case (number-prop object 0xd00 0)
             1 (= 8 (count value))
             2 (= 4 (count value))
             3 (some? value)
             false)))))

(defn- connection-child? [circles allow-data-tags? {:keys [tag id] :as object}]
  (or (contains? #{0x8004 0x8005} tag)
      (and (= 0x8007 tag) (contains? circles id))
      (and allow-data-tags? (fragment-data-tag? object))))

(def ^:private fragment-styles (into #{0x301 0x302} (vals geometry-styles)))

(defn- editable-connection-table? [{:keys [properties children xml]} circles]
  (and (every? (into fragment-styles [0xa 0x204 0x501]) (keys properties))
       (every? (partial connection-child? circles true) children)
       (every? #{"id" "Z" "BoundingBox" "Absolute" "color" "bgcolor" "BondLength" "BondSpacing" "BondSpacingAbs"
                 "LineWidth" "BoldWidth" "MarginWidth" "HashSpacing"} (keys (:attrs xml)))
       (not-any? #(and (map? %) (not (contains? % :object))) (:children xml))))

(defn merge-connection-table [tree imported host-path incoming-path children circles]
  (let [incoming (get-in imported incoming-path)
        host (get-in tree host-path)
        remap #(source/replace-reference % (:id incoming) (:id host))
        allow-data-tags? (editable-connection-table? incoming circles)
        {connected true others false} (group-by #(boolean (connection-child? circles allow-data-tags? %)) (map remap children))
        tree (append-connection-children tree host-path incoming connected)
        imported (cond-> (remap imported)
                   (seq others) (assoc-in (conj incoming-path :children) others)
                   (empty? others) (update-in (pop incoming-path)
                                              #(filterv (fn [object] (not= (:id object) (:id incoming))) %)))]
    [tree imported]))

(defn merge-fused-source [tree imported shared circles]
  (let [bond (some (fn [[[kind _] id]] (when (= kind :bonds) id)) shared)
        atoms (sort (keep (fn [[[kind _] id]] (when (= kind :nodes) id)) shared))
        shared-ids (set (vals shared))
        incoming-path (fragment-containing imported 0x8005 bond)
        incoming (get-in imported incoming-path)
        present (set (map :id (:children incoming)))
        _ (when-not (every? present shared-ids)
            (throw (ex-info "The saved template's native edge spans multiple fragments" {:bond bond})))
        host-path (or (fragment-containing tree 0x8005 bond)
                      (some #(fragment-containing tree 0x8004 %) atoms))
        children (filterv #(not (shared-ids (:id %))) (:children incoming))]
    (if host-path
      (merge-connection-table tree imported host-path incoming-path children circles)
      [tree (assoc-in imported (conj incoming-path :children) children)])))

(defn merge-attached-source [tree imported document [bond target anchor] circles]
  (let [host-path (fragment-containing tree 0x8004 target)
        incoming-path (fragment-containing imported 0x8004 anchor)]
    (if (and host-path incoming-path (= #{target anchor} (get-in document [:bonds bond :nodes])))
      (merge-connection-table tree imported host-path incoming-path (get-in imported (conj incoming-path :children)) circles)
      [tree imported])))

(defn rewired-atom-references [document baseline]
  (into {}
        (for [[id bond] (:bonds document)
              :let [before (get-in baseline [:bonds id])] :when before
              [old current] (map vector (m/ends before) (m/ends bond))
              :when (and (not= old current) (nil? (get-in document [:nodes old])))]
          [old current])))

(defn- cross-fragment-link-targets [document baseline]
  ;; The new path may pass through atoms that have no source fragment.
  ;; Restrict the walk to changed connections so unrelated edits leave old links intact.
  (let [bonds (into {} (remove (fn [[id bond]]
                                 (= (:nodes bond) (get-in baseline [:bonds id :nodes]))))
                    (:bonds document))
        atoms (into #{} (mapcat :nodes) (vals bonds))
        owner (fn [id] (some-> (get-in baseline [:nodes id :cdx-path]) pop pop))]
    (keep (fn [component]
            (let [sources (keep (fn [id] (when-let [path (owner id)] [id path])) component)]
              (when (next (distinct (map second sources)))
                (apply min (map first sources)))))
          (m/components {:nodes (select-keys (:nodes document) atoms) :bonds bonds}))))

(defn- clear-fragment-bounds [fragment]
  (cond-> (update fragment :properties dissoc 0x204)
    (:xml fragment) (update-in [:xml :attrs] dissoc "BoundingBox")))

(defn- native-components [document]
  (let [parents (groups/parent-index (:groups document))
        together? (fn [ids] (apply = (map #(parents [:nodes %]) ids)))
        participants (set (map set (mapcat reaction/step-molecules (mapcat val (:schemes document)))))
        claims (frequencies (mapcat identity participants))
        new-participants (filter (fn [atoms]
                                   ;; Existing connection tables can own source-specific references.
                                   (and (next atoms) (together? atoms) (every? #(= 1 (claims %)) atoms)
                                        (not-any? #(get-in document [:nodes % :cdx-path]) atoms)))
                                 participants)]
    (m/coalesce-components (m/components document)
                           (concat (filter together? (m/correlated-stereo-groups document)) new-participants))))

(defn- cut-fragment-ids [tree document baseline]
  (into #{}
        (keep (fn [[id bond]]
                (when (not= (:nodes bond) (get-in document [:bonds id :nodes]))
                  (when-let [path (:cdx-path bond)]
                    (let [fragment (get-in tree (pop (pop path)))]
                      (when (= 0x8003 (:tag fragment)) (:id fragment)))))))
        (:bonds baseline)))

(defn- split-cut-fragments [tree document baseline cut-ids reaction-steps circles]
  (if (empty? cut-ids) tree
    (let [index (fn [components] (into {} (for [ids components, :let [head (apply min ids)], id ids] [id head])))
          before (index (m/components baseline))
          after (index (native-components document))
          ;; Modelled reaction roles are rewritten against the resulting tables.
          ;; Other native references still address the whole original fragment.
          referenced (into #{} (mapcat (fn [{:keys [tag id] :as object}]
                                        (source/references
                                         (if (and (= 0x800e tag) (reaction-steps id))
                                           (update object :properties #(apply dissoc % (vals reactions/role-tags)))
                                           object))))
                           (source/objects tree))
          last-id (volatile! (max (m/next-id document) (source/maximum-id tree)))
          skipped (volatile! #{})
          bond-part (fn [id] (after (first (m/ends (get-in document [:bonds id])))))
          part (fn [first-part {:keys [tag id]}]
                 (case tag
                   0x8004 (after id)
                   0x8005 (bond-part id)
                   ;; Keep the ring's source artwork available to the circle
                   ;; writer, which removes it if the ring no longer survives.
                   0x8007 (when-let [ring (circles id)]
                            (or (some bond-part (sort ring)) first-part))
                   ;; Scalar user data follows the table that keeps the original ID.
                   0x8011 first-part
                   nil))]
      (letfn [(split [fragment]
                (let [atoms (keep #(when (= 0x8004 (:tag %)) (:id %)) (:children fragment))
                      original (set (keep before atoms))
                      parts (set (keep after atoms))]
                  (if (and (= 1 (count original)) (< 1 (count parts)))
                    (let [tables (group-by (partial part (apply min parts)) (:children fragment))]
                      (if (and (editable-connection-table? fragment circles) (not (referenced (:id fragment)))
                               (= parts (set (keys tables))))
                        (let [fragment (clear-fragment-bounds fragment)]
                          (map-indexed (fn [index [_ children]]
                                         (cond-> (assoc fragment :children children)
                                           (pos? index) (-> (assoc :id (vswap! last-id inc)) (dissoc :xml-index))))
                                       (sort-by key tables)))
                        (do (vswap! skipped conj (:id fragment)) [fragment])))
                    [fragment])))
              (visit [object]
                (if (and (= 0x8003 (:tag object)) (cut-ids (:id object)))
                  (split object)
                  [(cond-> object (seq (:children object)) (update :children #(into [] (mapcat visit) %)))]))]
        (let [result (first (visit tree))]
          (cond-> result (seq @skipped) (assoc :unsplit-fragments @skipped)))))))

(defn- differing-fragment-styles [fragments]
  (into #{} (remove (fn [tag] (apply = (map #(prop % tag) fragments)))) fragment-styles))

(defn- redundant-fragment-styles? [fragment tags baseline]
  (let [source-children (filter (fn [{:keys [tag id]}]
                                  (get-in baseline [(if (= 0x8004 tag) :nodes :bonds) id :cdx-path]))
                                (:children fragment))]
    ;; Old exports duplicated imported drawing defaults onto the fragment.
    ;; Drop a different default only when each original child already has its own.
    (every? (fn [tag]
              (or (nil? (prop fragment tag))
                  (and (not= tag 0x302)
                       (every? #(or (prop % tag)
                                    (and (= tag 0x822) (m/relative-spacing? (:bond-spacing (relative-bond-spacing %)))))
                               source-children))))
            tags)))

(defn coalesce-joined-fragments [tree document baseline targets circles]
  (reduce
   (fn [tree component]
     (if-let [target (first (sort (filter targets component)))]
       (let [host (fragment-containing tree 0x8004 target)
             paths (set (keep #(fragment-containing tree 0x8004 %) component))
             fragments (mapv #(get-in tree %) paths)
             different (differing-fragment-styles fragments)]
         (cond
           (< (count paths) 2) tree
           (and host (every? #(= (pop host) (pop %)) paths)
                (every? #(and (editable-connection-table? % circles)
                              (redundant-fragment-styles? % different baseline)) fragments))
           (let [incoming (mapv #(get-in tree %) (sort (disj paths host)))
                 remove-ids (set (map :id incoming))
                 host-id (get-in tree (conj host :id))
                 combined (reduce #(append-connection-children %1 host %2 (:children %2)) tree incoming)
                 combined (-> combined
                              (update-in host clear-fragment-bounds)
                              (update-in (conj host :properties) #(apply dissoc % different)))]
             (-> (reduce #(source/replace-reference %1 %2 host-id) combined (sort remove-ids))
                 (update-in (pop host) #(filterv (fn [object] (not (remove-ids (:id object)))) %))))
           :else (assoc tree :cross-fragment-edits true)))
       tree))
   tree (m/components document)))

(defn copied-style-baseline [document entity source fields]
  (let [style #(select-keys (drawing/style document %) fields)]
    (if (= (style entity) (style source)) entity
      (update entity :style #(merge (apply dissoc % fields) (select-keys (:style source) fields))))))

(defn uses-document-text-style? [runs]
  (or (empty? runs) (some #(not-every? % [:font :size :color]) runs)))

(defn inherited-copy-properties [document fragment tree]
  (let [style (drawing/style fragment {})
        target (drawing/style document {})
        differences (into {} (remove (fn [[key value]] (= value (get target key)))) style)
        differences (cond-> differences
                      (and (:bond-spacing-abs target) (nil? (:bond-spacing-abs style)))
                      (assoc :bond-spacing (:bond-spacing style)))
        ;; Keep both explicit source fields and the effective defaults that differ from the host.
        properties (merge (geometry-style-properties differences)
                          (select-keys (:properties tree) (vals geometry-styles)))]
    (cond-> properties
      (not= (:color style) (:color target))
      (assoc 0x301 (cdx/bytes (color-id {:colors (color-table tree)} (:color style)) 2)))))

(defn imported-sources
  "Materialize retained fragment sources into one ID/resource namespace. The
  model keeps immutable copy records; the codec owns all format-specific work."
  [document]
  (if-not (seq (:cdx-imports document)) document
    (let [first-source (get-in document [:cdx-imports 0 :document :cdx-source])
          layout (when-not (or (:partial? first-source) (get-in document [:cdx-source :partial?]))
                   (some-> (:tree first-source) (get-in (page-path (:tree first-source))) :properties
                           (select-keys [0x204 0x80f 0x810 0x811 0x812 0x813 0x814 0x816 0x818 0x819])))
          ;; Imported trees still contain objects outside the current selection.
          ;; Reserve their mapped IDs until the completed tree has been scoped.
          reserved-id (reduce max 0 (mapcat (comp vals :ids) (:cdx-imports document)))
          initial (or (get-in document [:cdx-source :tree])
                      (cond-> (empty-tree (update document :last-id (fnil max 0) reserved-id))
                        (seq layout) (-> (assoc-in [:children 0 :properties] layout)
                                         (update :properties merge (select-keys (get-in first-source [:tree :properties])
                                                                               [0x800 0x801 0x802])))))
          start (max (source/maximum-id initial) (m/next-id document) reserved-id)
          [tree additions _ imported-circles]
          (reduce
           (fn [[tree additions last-id circles] {:keys [ids offset shared attachment inherit-drawing-style?] fragment :document}]
             (if-not (some (fn [[[kind _ :as item] new-id]]
                             (and (not (contains? shared item)) (get-in document [kind new-id]))) ids)
               [tree additions last-id circles]
               ;; Rebuild nested copy records with the same placeholders used
               ;; by the outer native export and keep their baseline in sync.
               (let [fragment (cond-> (drawing/with-artwork-placeholders fragment)
                                inherit-drawing-style? (assoc :style (:style document))
                                inherit-drawing-style? (m/with-import-style-mode :combined))
                     original (write-edited fragment)
                     visible-ids (into {} (map (fn [[[kind id] new-id]] [id new-id]) ids))
                     [mapping last-id] (reduce (fn [[mapping last-id] object]
                                                (let [id (:id object)]
                                                  (if (or (zero? id) (contains? mapping id)) [mapping last-id]
                                                      [(assoc mapping id (inc last-id)) (inc last-id)])))
                                              [visible-ids last-id] (source/objects original))
                     resources (source/merge-resources tree original)
                     imported (source/remap-tree original mapping (:fonts resources) (:colors resources) offset
                                                 (source/stereo-group-map tree original)
                                                 (when-not inherit-drawing-style?
                                                   (inherited-copy-properties document fragment original)))
                     ;; A fused seam can temporarily have only the host bond's order.
                     ;; Keep the known ownership until the final ring writer runs.
                     source-circles (into {} (map (fn [[bonds id]] [(into #{} (map mapping) bonds) (mapping id)]))
                                          (:written-aromatic-circles original))
                     circle-ids (set (vals source-circles))
                     [merged imported] (cond
                                         (seq shared) (merge-fused-source (:tree resources) imported shared circle-ids)
                                         attachment (merge-attached-source (:tree resources) imported document attachment circle-ids)
                                         :else [(:tree resources) imported])
                     page (page-path merged)
                     ;; Page wrappers are layout, not chemical groups. ChemDraw
                     ;; treats an artificial group as one reaction participant
                     ;; and discards the schemes inside it on its next save.
                     children (mapv #(dissoc % :xml-index)
                                    (mapcat #(if (= 0x8001 (:tag %)) (:children %) [%]) (:children imported)))
                     tree (cond-> (update-in merged (conj page :children) into children)
                            (:omitted-native-definitions? imported) (assoc :omitted-native-definitions? true))
                     additions (reduce-kv
                                (fn [result [kind id :as item] new-id]
                                  (if (and (#{:nodes :bonds :objects} kind) (not (contains? shared item)))
                                    (assoc-in result [kind new-id] (m/copied-entity fragment kind id ids offset))
                                    result)) additions ids)]
                 [tree additions last-id (merge circles source-circles)])))
           [initial {} start {}] (:cdx-imports document))
          paths (read tree)
          baseline (reduce (fn [baseline kind]
                             (reduce-kv (fn [baseline id entity]
                                          (let [source (get-in paths [kind id])
                                                fields (case kind
                                                         :bonds [:bond-spacing :bond-spacing-abs]
                                                         :nodes (when (and (uses-document-text-style? (:label-runs source))
                                                                           (seq (drawing/atom-runs document id)))
                                                                  [:font :font-size :color])
                                                         :objects (when (and (= :text (:kind source))
                                                                             (uses-document-text-style? (:runs source)))
                                                                    [:font :font-size :color])
                                                         nil)
                                                entity (if fields (copied-style-baseline document entity source fields) entity)]
                                            (assoc-in baseline [kind id] (assoc entity :cdx-path (:cdx-path source)))))
                                        baseline (kind additions)))
                           (or (get-in document [:cdx-source :baseline]) m/blank) [:nodes :bonds :objects])
          baseline (cond-> baseline
                     (seq (:groups paths)) (assoc :groups (:groups paths))
                     (seq (:alternative-definitions paths)) (assoc :alternative-definitions (:alternative-definitions paths))
                     (seq (:schemes paths)) (assoc :schemes (:schemes paths))
                     (seq (:ring-fills paths)) (assoc :ring-fills (:ring-fills paths)))]
      (-> document (dissoc :cdx-imports)
          (assoc :cdx-source {:tree tree :baseline baseline :partial? (get-in document [:cdx-source :partial?])
                              :aromatic-graphics (merge imported-circles (get-in paths [:cdx-source :aromatic-graphics]))
                              :ring-fill-graphics (get-in paths [:cdx-source :ring-fill-graphics])})))))

(defn allocate-fragments [tree page document baseline]
  (let [components (sort-by #(apply min %) (native-components document))
        inherited (fn [ids] (some #(some-> (get-in baseline [:nodes % :cdx-path]) pop pop) (sort ids)))
        last-id (atom (max (source/maximum-id tree) (m/next-id document)))
        add-fragment (fn [tree ids]
                       (let [path (conj page :children (count (:children (get-in tree page))))]
                         [(assoc-in tree path {:tag 0x8003 :id (swap! last-id inc)
                                               :properties (if (= 1 (m/component-chiral-flag document ids)) {0x501 [1]} {})
                                               :children []}) path]))]
    (reduce (fn [[tree parents] ids]
              (if-let [path (inherited ids)]
                [tree (into parents (map #(vector % path)) ids)]
                (let [[tree path] (add-fragment tree ids)]
                  [tree (into parents (map #(vector % path)) ids)])))
            [tree {}] components)))

(defn repeat-label-data [document resources label]
  (let [font (text/font-id (:fonts resources) (:font (drawing/style document {})))]
    (text/write-runs [{:text label :font-id font}])))

(defn patch-repeat-units [tree document baseline resources]
  (let [fields [:repeat-label :repeat-connectivity]
        edited (into {}
                     (keep (fn [[id object]]
                             (let [before (get-in baseline [:objects id])]
                               (when (and (seq (m/bracket-crossings before))
                                          (not= (select-keys before fields) (select-keys object fields))
                                          (= (:bracket-peers before) (:bracket-peers object)))
                                 [id [before object]]))))
                     (:objects document))]
    (if (empty? edited)
      tree
      (letfn [(patch [object]
                (let [group? (and (= 0x8017 (:tag object)) (= 3 (number-prop object 0xa24 0)))
                      peers (when group? (source/bracket-graphics object))
                      [before after] (some edited (sort peers))
                      matching? (and after (= peers (:bracket-peers after)))]
                  (cond-> (update object :children #(mapv patch %))
                    (and matching? (not= (:repeat-label before) (:repeat-label after)))
                    (assoc-in [:properties 0xa2a] (repeat-label-data document resources (:repeat-label after)))
                    (and matching? (not= (:repeat-connectivity before) (:repeat-connectivity after)))
                    (assoc-in [:properties 0xa25] [(repeat-pattern-codes (:repeat-connectivity after))]))))]
        (patch tree)))))

(defn write-repeat-units [tree document resources]
  (let [objects (:objects document)
        linked (source/bracket-graphics tree)
        last-id (volatile! (source/maximum-id tree))
        allocate #(vswap! last-id inc)
        groups (for [[id {:keys [bracket-peers bracket-members repeat-label repeat-connectivity] :as object}] (sort-by key objects)
                     :when (and (seq (m/bracket-crossings object)) (= id (apply min bracket-peers)) (not-any? linked bracket-peers))
                     :let [peers (sort bracket-peers)
                           crossings (map (comp m/bracket-crossings objects) peers)
                           crossing-items (into #{} (map first) (mapcat identity crossings))
                           members (sort (map second (remove crossing-items bracket-members)))]]
                 {:tag 0x8017 :id (allocate)
                  :properties {0xa24 [3] 0xa25 [(get repeat-pattern-codes repeat-connectivity 0)] 0xa27 (into [] (mapcat #(cdx/bytes % 4)) members)
                               0xa2a (repeat-label-data document resources repeat-label)}
                  :children (mapv (fn [graphic links]
                                    {:tag 0x8018 :id (allocate) :properties {0xa2b (cdx/bytes graphic 4)}
                                     :children (mapv (fn [[[_ bond] [_ atom]]]
                                                       {:tag 0x8019 :id (allocate) :children []
                                                        :properties {0xa2c (cdx/bytes bond 4) 0xa2d (cdx/bytes atom 4)}})
                                                     links)})
                                  peers crossings)})]
    (update-in tree (conj (page-path tree) :children) into groups)))

(defn- show-linear-double-centres [document]
  (reduce-kv (fn [result id node]
               (if (and (not= :show (:label-visibility node))
                        (not-any? node [:label :label-runs :mol-alias :element-list])
                        (drawing/linear-double-centre? document id)
                        (= ["C"] (mapv :text (drawing/atom-runs document id))))
                 (assoc-in result [:nodes id :label-visibility] :show)
                 result))
             document (:nodes document)))

(defn- analysis-ids [{:keys [atoms bonds]}]
  (concat (sort atoms) (sort bonds)))

(defn- encode-ids [ids]
  (into [] (mapcat #(cdx/bytes % 4)) ids))

(defn- edited-analysis-bases [document]
  (into {} (keep (fn [[id {:keys [analysis-basis]}]]
                   (when (and (:basis-edited? analysis-basis) (seq (:rows analysis-basis))
                              (analysis/complete-selection document analysis-basis))
                     [id analysis-basis]))) (:objects document)))

(defn- patch-analysis-bases [tree basis-properties]
  (if (empty? basis-properties) tree
    (letfn [(visit [object]
              (let [basis (when (active-analysis? object) (basis-properties (number-prop object 0xbb1 0)))]
                (cond-> object
                  basis (assoc-in [:properties 0xb82] basis)
                  (seq (:children object)) (update :children #(mapv visit %)))))]
      (visit tree))))

(defn write-edited
  "Patch source objects in place; retain unrelated properties and document objects."
  [document & [projected-arrows binary?]]
  ;; ChemDraw can re-interpret the written label on open. Its spelling must
  ;; agree with the element-list property, including the inclusion/exclusion flag.
  (let [document (-> document drawing/with-literal-query-labels m/retain-tetrahedral-orders show-linear-double-centres)
        document (cond-> document
                   (get-in document [:cdx-source :tree]) (update-in [:cdx-source :tree] stereo/normalize-tree))
        document (cond-> (imported-sources document) binary? project-binary-captions)
        {:keys [tree baseline partial? aromatic-graphics ring-fill-graphics]} (:cdx-source document)
        previous-symbols (into #{} (keep (fn [[id {:keys [atom]}]]
                                           (when (get-in baseline [:nodes atom]) id)))
                               (decorations/attachments tree))
        annotations (drawing/stereo-label-layouts document)
        descriptors (drawing/cip-label-layouts document)
        resources (assoc (export-resources document (or tree (empty-tree document)) (merge annotations descriptors))
                         :projected-arrows (or projected-arrows #{}))
        tree (:tree resources)
        baseline (or baseline m/blank)
        circles (set/map-invert aromatic-graphics)
        cut-ids (cut-fragment-ids tree document baseline)
        tree (cond-> (patch-geometry-style tree (:style baseline) (:style document))
               (not= (get-in baseline [:style :color]) (get-in document [:style :color]))
               (update :properties
                       (fn [properties]
                         (let [colour (get-in document [:style :color] (:color m/reference-style))
                               index (cdx/bytes (color-id resources colour) 2)]
                           (cond-> (assoc properties 0x301 index)
                             (= 8 (count (get properties 0x80a)))
                             (update 0x80a #(into (subvec % 0 6) index)))))))
        page (or (page-path tree) [:children 0])
        [tree fragment-path] (allocate-fragments tree page document baseline)
        tree (reduce
              (fn [tree kind]
                (reduce (fn [tree [id before]]
                          (if-let [path (:cdx-path before)]
                            (if-let [after (get-in document [kind id])]
                              (if (= (dissoc before :cdx-path) (dissoc after :cdx-path)) (assoc-in tree (conj path :id) id)
                                  (update-in tree path
                                             (fn [original]
                                               (assoc (case kind
                                                 :nodes (patch-node document resources id original before after)
                                                 :bonds (patch-bond resources id original before after)
                                                 :objects (case (:kind after)
                                                            :text (patch-caption document resources id original before after)
                                                            :plus (update original :properties merge (plus-symbol-properties document resources after))
                                                            :bracket (patch-bracket document resources original before after)
                                                            :shape (patch-shape document resources original before after)
                                                            :arrow (patch-arrow document resources id original after))) :id id))))
                              (assoc-in tree path nil)) tree)) tree (kind baseline)))
              tree [:nodes :bonds :objects])
        tree (reduce (fn [tree kind]
                       (reduce (fn [tree [id entity]]
                                 (if (get-in baseline [kind id :cdx-path]) tree
                                     (let [parent (case kind :nodes (fragment-path id)
                                                        :bonds (fragment-path (first (m/ends entity))) page)
                                           object (case kind :nodes (node-tree document resources id entity)
                                                        :bonds (bond-tree resources id entity) (object-tree document resources id entity))]
                                       (update-in tree (conj parent :children) conj object))))
                               ;; Without Z, ChemDraw draws newly written bonds in connection-table order.
                               ;; Use the same ID order as the canvas rather than the map's iteration order.
                               tree (cond->> (kind document) (= :bonds kind) (sort-by key))))
                     tree [:nodes :bonds :objects])
        present (m/all-items document)
        rewired (rewired-atom-references document baseline)
        joined (into (set (vals rewired)) (cross-fragment-link-targets document baseline))
        tree (reduce-kv source/replace-reference (write-abbreviations document resources tree) rewired)
        retained-steps (into #{} (map :id) (mapcat val (:schemes (m/retain-schemes document))))
        modelled-steps (into retained-steps (map :id) (mapcat val (:schemes baseline)))
        ;; Atom and bond dependencies keep a revised record alive while old
        ;; fragments are removed or split. The final writer adds the new containers.
        tree (patch-analysis-bases tree (update-vals (edited-analysis-bases document) #(encode-ids (analysis-ids %))))
        tree (source/restrict-tree tree baseline present partial? retained-steps)
        tree (alternatives/write-frames tree baseline document)
        tree (move-bracket-graphics tree baseline document)
        tree (split-cut-fragments tree document baseline cut-ids modelled-steps circles)
        tree (if (seq joined) (coalesce-joined-fragments tree document baseline joined circles) tree)]
    (-> (reactions/write-schemes (alternatives/write-definitions tree document) document (:schemes baseline)
                                 #(layout/write-groups % (:groups baseline) (:groups document) present))
        (circular/write-circles document #(color-id resources %) aromatic-graphics baseline)
        (stereo/write-memberships document)
        (write-stereo-labels document annotations resources)
        (write-cip-labels document baseline descriptors resources)
        (patch-repeat-units document baseline resources)
        (write-repeat-units document resources)
        (bracket-format/write-lips document)
        (bracket-format/write-annotations document
          (fn [id bracket-id mark]
            (-> (object-tree document resources id (drawing/bracket-annotation document mark))
                (update :children conj (bracket-format/annotation-tag bracket-id mark)))))
        (double-position/project document)
        (spacing/write-bonds document)
        (labels/write document)
        (decorations/write-marks document previous-symbols #(color-id resources %))
        (anchors/write-tags document baseline)
        (mol-data/write-tags document)
        (fills/write-fills document baseline #(color-id resources (str/lower-case %)) ring-fill-graphics))))

(defn- write-analysis-captions [tree document]
  (let [edited (edited-analysis-bases document)
        authored (into {} (keep (fn [[display {:keys [analysis-basis]}]]
                                  (when (and (:authored? analysis-basis) (seq (:rows analysis-basis))
                                             (analysis/complete-selection document analysis-basis))
                                    [display analysis-basis]))) (:objects document))
        captions (merge authored edited)]
    (if (empty? captions) tree
      (let [objects (source/objects tree)
            existing (into #{} (comp (filter active-analysis?) (map #(number-prop % 0xbb1 0))) objects)
            fragments (into {}
                            (mapcat (fn [{:keys [id children]}]
                                      (for [node children :when (= 0x8004 (:tag node))] [(:id node) id])))
                            (filter #(= 0x8003 (:tag %)) objects))
            last-id (volatile! (source/maximum-id tree))
            ready (filter (fn [[_ {:keys [atoms]}]] (every? fragments atoms)) (sort-by key captions))
            basis-refs (fn [{:keys [atoms] :as basis}]
                         (encode-ids (concat (sort (set (map fragments atoms))) (analysis-ids basis))))
            patched (into {} (keep (fn [[display basis]]
                                     (when (and (edited display) (existing display)) [display (basis-refs basis)]))) ready)
            tree (patch-analysis-bases tree patched)
            created (for [[display {:keys [rows] :as basis}] ready
                          :when (not (existing display))
                          :let [placement (when (:page-fixed? basis)
                                            (get-in document [:objects display :pos]))]]
                      {:tag source/chemical-property-tag :id (vswap! last-id inc) :children []
                       :properties (cond-> {0xbb0 (encode-ids (map (comp analysis/field-codes first) rows))
                                            0xbb1 (cdx/bytes display 4) 0xbb2 [] 0xb82 (basis-refs basis)}
                                      placement (assoc 0xd06 [3] 0xd08 (cdx/point placement)))})]
        (if (empty? created) tree
          (-> tree
              (update :properties #(merge (into {} (map (fn [[code prefix]]
                                                          [(+ 0xbb3 code) (into [0 0] (text/utf8 prefix))]))
                                                analysis/default-prefixes) %))
              (update-in (conj (page-path tree) :children) into created)))))))

(defn- extend-content-bounds [tree baseline document]
  (let [saved (prop tree 0x204)]
    (if (and baseline (= 16 (count saved)))
      (let [declared (into [] cat (map (comp cdx/read-point vec) (partition 8 saved)))
            ;; Keep sides occupied by retained source content. Ignore pre-existing
            ;; differences between the native cache and Molsketch's measured ink.
            extend (fn [outside? round cached previous current]
                     (if (and (outside? current cached) (outside? current previous))
                       (/ (round (* current 65536)) 65536) cached))
            [left top right bottom :as bounds]
            (mapv extend [< < > >] [js/Math.floor js/Math.floor js/Math.ceil js/Math.ceil]
                  declared (drawing/bounds baseline) (drawing/bounds document))]
        (cond
          (= declared bounds) tree
          (every? cdx/point-in-range? [[left top] [right bottom]])
          (assoc-in tree [:properties 0x204] (into (cdx/point [left top]) (cdx/point [right bottom])))
          :else (update tree :properties dissoc 0x204)))
      tree)))

(defn write [document & [projected-arrows binary?]]
  (when (some #(pos? (:hydrogen-query % 0))
              (concat (vals (:nodes document)) (abbreviations/chemical-nodes document)))
    (throw (ex-info "CDX and CDXML only support H0. Use MOL, SDF or editable SVG to retain minimum hydrogen counts."
                    {:kind :hydrogen-query})))
  (when (some #(get-in % [:substitution-count :minimum])
              (concat (vals (:nodes document)) (abbreviations/chemical-nodes document)))
    (throw (ex-info "CDX and CDXML cannot require six or more substituents. Use MOL, SDF or editable SVG to retain this query."
                    {:kind :substitution-count})))
  (let [document (drawing/with-artwork-placeholders document)
        {:keys [tree baseline ring-fill-graphics reoriented-reaction-maps? ignored-reaction-steps ignored-mechanism-steps]} (:cdx-source document)
        output (if (and tree (not-any? (:cdx-source document) [:partial? :restored-reaction-roles?])
                        (not (fills/legacy-depth? tree ring-fill-graphics))
                        (= baseline (dissoc document :cdx-source)))
                 (cond-> (stereo/normalize-tree tree)
                   reoriented-reaction-maps? (reactions/write-map-order document))
                 (extend-content-bounds (write-edited document projected-arrows binary?) baseline document))]
    (-> output
        (write-analysis-captions document)
        (reactions/without-inferred-steps (into (or ignored-reaction-steps #{}) ignored-mechanism-steps))
        (layout/project document))))

(defn- project-arrow-curves [tree document curves]
  (let [objects (:objects document)]
    (if (and (empty? curves) (not-any? arrow-curves/group? (source/objects tree))) tree
      (let [last-id (volatile! (source/maximum-id tree))
            fresh-id #(vswap! last-id inc)
            resources {:colors (color-table tree)}
            linked (linked-arrows document)
            superseded (into {} (keep (fn [{:keys [id tag] :as object}]
                                        (when (and (= tag 0x8007) (curves (number-prop object 0x13 0)))
                                          [id (number-prop object 0x13 0)]))) (source/objects tree))]
        (letfn [(curve-group [group]
                  (let [owner (arrow-curves/reaction-owner group objects)]
                    (cond
                      (not (linked owner)) (update group :children #(filterv (complement arrow-curves/carrier?) %))
                      (seq (arrow-curves/carrier-ids group)) group
                      :else (let [arrow (objects owner)
                                  carrier (select-keys arrow (if (reaction/retrosynthetic? arrow)
                                                               [:kind :from :to :arrow-type :shaft-spacing :style]
                                                               [:kind :from :to]))]
                              (arrow-curves/attach-carrier group (object-tree document resources (fresh-id) carrier))))))
                (visit [object]
                  (when-not (superseded (:id object))
                    (let [arrow (curves (:id object))]
                      (cond
                        (arrow-curves/group? object) (curve-group object)
                        (and arrow (#{0x8008 0x8021 0x8027} (:tag object)))
                        (curve-group (arrow-curves/project object arrow (drawing/style document arrow)
                                                         #(color-id resources (str/lower-case %)) fresh-id))
                        :else (cond-> object (seq (:children object)) (update :children #(into [] (keep visit) %)))))))]
          (let [projected (visit tree)
                aliases (into {} (keep (fn [group]
                                         (when-let [owner (arrow-curves/reaction-owner group objects)]
                                           (when-let [id (first (arrow-curves/carrier-ids group))]
                                             [owner id]))))
                              (source/objects projected))
                aliases (reduce-kv (fn [redirect legacy modern] (assoc redirect legacy (get aliases modern modern)))
                                   aliases superseded)]
            (reactions/redirect-arrows projected aliases)))))))

(defn- native-arc-links [objects]
  (let [step-arrows (into #{} (mapcat #(when (= 0x800e (:tag %)) (reactions/native-ids % :arrows))) objects)
        parents (into {} (mapcat (fn [{:keys [id children]}] (map #(vector (:id %) id) children))) objects)]
    (into #{} (keep (fn [{:keys [id] :as graphic}]
                      (when-let [owner (chords/compatibility-target graphic)]
                        (when (and (step-arrows id) (not (step-arrows owner)) (= (parents id) (parents owner)))
                          owner)))) objects)))

(defn- wrap-reaction-chords [tree document objects owners]
  (if (empty? owners) tree
    (let [last-id (volatile! (source/maximum-id tree))
          fresh-id #(vswap! last-id inc)
          resources {:colors (color-table tree)}
            graphics (group-by chords/compatibility-target (filter #(owners (chords/compatibility-target %)) objects))
            moved (into {} (map (juxt :id chords/compatibility-target)) (mapcat val graphics))]
      (letfn [(visit [{:keys [id children] :as object}]
                (cond
                  (moved id) nil
                  (owners id)
                  (chords/wrap object (fresh-id)
                               (object-tree document resources (fresh-id)
                                            (select-keys (get-in document [:objects id]) [:kind :from :to]))
                               (graphics id))
                  (seq children) (update object :children #(into [] (keep visit) %))
                  :else object))]
        (reactions/redirect-arrows (visit tree) moved)))))

(defn- project-reaction-chords [tree document]
  (let [linked (reactions/linked-circular-arrows document)]
    (if (empty? linked) tree
      (let [objects (source/objects tree)
            native-linked (native-arc-links objects)
            original (get-in document [:cdx-source :baseline :objects])
            geometry #(select-keys % [:from :to :arc])
            ;; Keep ChemDraw's existing connection from a step to its arc graphic.
            ;; Wrapping these arrows can change which participants ChemDraw assigns on save.
            stable? #(and (native-linked %)
                          (= (geometry (get original %)) (geometry (get-in document [:objects %]))))
            owners (into #{} (keep (fn [{:keys [tag id] :as object}]
                                     (when (and (linked id) (#{0x8021 0x8027} tag)
                                                (pos? (number-prop object 0x11 1)) (not (stable? id))) id)))
                         objects)]
        (wrap-reaction-chords tree document objects owners)))))

(def ^:private page-margin 36)

(def ^:private standard-page-size
  ;; The smaller printable width and height of A4 and Letter at half-inch margins.
  [523 720])

(defn- retain-page-layout? [document]
  (let [{:keys [tree partial?]} (:cdx-source document)]
    (and tree (not partial?))))

(defn- page-counts [page]
  (mapv #(max 1 (number-prop page % 1)) [0x80f 0x810]))

(defn- page-dimensions [page]
  (let [box (prop page 0x204)
        [origin extent] (when (= 16 (count box)) (map (comp cdx/read-point vec) (partition 8 box)))]
    (when (or (nil? origin) (= [0 0] origin))
      (or (when (and extent (every? pos? extent)) extent)
          (if (= 1 (number-prop page 0x811 0))
            [(coord-prop page 0x812 (first standard-page-size))
             (coord-prop page 0x813 (second standard-page-size))]
            (mapv * standard-page-size (page-counts page)))))))

(defn- set-page-bounds [properties extent]
  (if (cdx/point-in-range? extent)
    (assoc properties 0x204 (into (cdx/point [0 0]) (cdx/point extent)))
    (dissoc properties 0x204)))

(defn- extend-page-grid [page available overflow]
  (let [counts (page-counts page)
        sheet (mapv / available counts)
        required (mapv (fn [count dimension outside]
                         (if outside (max count (js/Math.ceil (/ outside dimension))) count))
                       counts sheet overflow)]
    (when (some true? (map #(and (< %1 %2) (> %2 32767)) counts required))
      (throw (ex-info "The drawing exceeds ChemDraw's page count range. Use editable SVG to retain the full canvas." {})))
    (update page :properties
            (fn [properties]
              (reduce (fn [result [tag before after]]
                        (if (= before after) result (assoc result tag (cdx/bytes after 2))))
                      (set-page-bounds properties (mapv * sheet required))
                      (map vector [0x80f 0x810] counts required))))))

(defn- extend-poster [page available required]
  (let [max-extent (- 32768 (/ 1 65536))
        [width height :as extent] (mapv (fn [existing edge]
                                         (if edge
                                           (min max-extent (max existing (js/Math.ceil (+ edge page-margin))))
                                           existing))
                                       available required)]
    (update page :properties
            #(-> %
                 (dissoc 0x80f 0x810)
                 (assoc 0x811 [1] 0x812 (cdx/coordinate width) 0x813 (cdx/coordinate height))
                 (set-page-bounds extent)))))

(defn- single-page-path [tree]
  (when-not (next (filter #(= 0x8001 (:tag %)) (:children tree)))
    (page-path tree)))

(defn- translate-drawing [document offset]
  (cond-> (m/transform-selection document (m/all-items document) #(v/translate % offset) false)
    (seq (:cdx-imports document))
    (update :cdx-imports #(mapv (fn [record] (update record :offset (fnil v/translate [0 0]) offset)) %))))

(defn- rebase-native-page [document]
  (let [{:keys [tree baseline]} (:cdx-source document)]
    (when (and (retain-page-layout? document) (not= baseline (dissoc document :cdx-source)))
      (when-let [path (single-page-path tree)]
        (let [page (get-in tree path)
              space (number-prop page 0x811 0)]
          (when-let [extent (when (#{0 1} space) (page-dimensions page))]
            (let [[left top] (drawing/bounds (drawing/with-artwork-placeholders document))
                  [old-left old-top] (when (or (neg? left) (neg? top))
                                       (drawing/bounds (drawing/with-artwork-placeholders baseline)))
                  sheet (mapv / extent (page-counts page))
                  offset (mapv (fn [edge before span]
                                 (if (and (neg? edge) (< edge before))
                                   (if (zero? space) (* span (js/Math.ceil (/ (- edge) span)))
                                       (js/Math.ceil (- page-margin edge)))
                                   0))
                               [left top] [old-left old-top] sheet)]
              (when (some pos? offset)
                (let [grown (mapv + extent offset)
                      page (if (zero? space) (extend-page-grid page extent grown)
                               (extend-poster page grown [nil nil]))
                      tree (-> (assoc-in tree path page)
                               (update-in (conj path :children)
                                          #(mapv (fn [child] (source/translate-tree child offset true)) %))
                               (update :properties
                                       #(cond-> % (get % 0x204) (update 0x204 (fn [box] (source/translate 0x204 box offset true)))))
                               (dissoc :xml-original))]
                  (-> (translate-drawing document offset)
                      (assoc-in [:cdx-source :tree] tree)
                      (update-in [:cdx-source :baseline] translate-drawing offset)))))))))))

(defn- fit-transfer-page [tree document]
  (let [path (single-page-path tree)
        native? (retain-page-layout? document)
        {:keys [baseline] original :tree} (:cdx-source document)]
    (if (or (nil? path)
            (and native? (or (identical? tree original)
                             (= baseline (dissoc document :cdx-source)))))
      tree
      (let [page (get-in tree path)
            available (page-dimensions page)
            space (number-prop page 0x811 0)
            [_ _ right bottom] (drawing/bounds (drawing/with-artwork-placeholders document))
            ink [right bottom]]
        (when (and (not native?) (not (cdx/point-in-range? ink)))
          (throw (ex-info "The drawing exceeds ChemDraw's coordinate range. Use editable SVG to retain the full canvas." {})))
        (if (and available (or (not native?) (#{0 1} space)) (some true? (map > ink available)))
          (let [prior (if native? (subvec (drawing/bounds (drawing/with-artwork-placeholders baseline)) 2) available)
                ;; Grow for the edit. Leave pre-existing page and ink differences alone.
                overflow (mapv (fn [edge limit before] (when (> edge (max limit before)) edge))
                               ink available prior)]
            (cond
              (not-any? some? overflow) tree
              (some #(and % (not (cdx/point-in-range? [% 0]))) overflow)
              (throw (ex-info "The drawing exceeds ChemDraw's coordinate range. Use editable SVG to retain the full canvas." {}))
              (and native? (zero? space))
              (update-in tree path extend-page-grid available overflow)
              :else (update-in tree path extend-poster available (if native? overflow ink))))
          tree)))))

(defn write-for-transfer
  "Encode editable chemistry with the native drawing program's display conventions."
  [document & [binary? circles?]]
  (let [rebased (rebase-native-page document)
        document (-> (or rebased document) drawing/with-literal-query-labels decorations/project-electrons)
        curves (transferable-arrow-curves document)
        tree (-> (write document (set (keys curves)) binary?)
                 (decorations/write-triplets document)
                 (circular/write-order-review document)
                 bond-display/project
                 bold-stroke/project
                 (coordinate-width/project document)
                 (project-arrow-curves document curves)
                 (project-reaction-chords document)
                 (label-margins/project document)
                 (literal-labels/project document)
                 (fit-transfer-page document))
        tree (if (and (:xml-original tree) (identical? tree (get-in document [:cdx-source :tree])))
               tree
               (reactions/write-route-witnesses tree document))
        tree (cond-> (if circles? (circular-artwork/project tree document (color-table tree)) tree)
               rebased (assoc :rebased-page? true))
        ids (near-chemistry-ovals document)]
    (if (empty? ids) tree
      (let [resources {:colors (color-table tree)}]
        (letfn [(convert [source]
                  (let [id (:id source)
                        object (get-in document [:objects id])]
                    (if (and (ids id) (= :oval (source/shape-type source)))
                      (let [style (drawing/style document object)
                            colour (color-id resources (str/lower-case (:color style)))]
                        (shapes/oval-as-curve source object style colour))
                      (cond-> source (seq (:children source)) (update :children #(mapv convert %))))))]
          (let [updated (convert tree)]
            (if (= updated tree) tree (assoc updated :nonchemical-ovals? true))))))))

(defn reserve-source-ids
  "Keep future model IDs above the retained native objects, including hidden wrappers."
  [document tree]
  (cond-> document
    tree (update :last-id (fnil max 0) (source/maximum-id tree))))

(defn compact-source
  "Resolve copy records before portable serialization. Selected artwork must not
  embed unselected source objects or their old baselines in SVG/clipboard data."
  [document]
  (if-not (or (seq (:cdx-imports document)) (get-in document [:cdx-source :partial?])) document
    (let [tree (dissoc (write document) :xml-original)
          paths (read tree)
          document (reduce (fn [doc kind]
                             (update doc kind #(into {} (map (fn [[id entity]]
                                                              [id (assoc entity :cdx-path (get-in paths [kind id :cdx-path]))]) %))))
                           (dissoc document :cdx-source :cdx-imports) [:nodes :bonds :objects])
          document (reserve-source-ids document tree)]
      (assoc document :cdx-source (cond-> {:tree tree :baseline document}
                                    (get-in paths [:cdx-source :aromatic-graphics])
                                    (assoc :aromatic-graphics (get-in paths [:cdx-source :aromatic-graphics]))
                                    (get-in paths [:cdx-source :ring-fill-graphics])
                                    (assoc :ring-fill-graphics (get-in paths [:cdx-source :ring-fill-graphics])))))))

(defn restore-legacy-analysis [document]
  (if-let [tree (get-in document [:cdx-source :tree])]
    (-> (attach-analysis-captions document tree)
        (update-in [:cdx-source :baseline] #(when % (attach-analysis-captions % tree))))
    document))

(defn restore-legacy-brackets [document]
  (let [{:keys [tree baseline]} (:cdx-source document)
        bracket? #(= :bracket (:kind %))]
    ;; Older snapshots omitted the marks from both the drawing and its baseline.
    (if (and tree (not-any? bracket? (vals (:objects document)))
             (not-any? bracket? (vals (:objects baseline)))
             (some #(= :bracketed-group (:feature %)) (:warnings document)))
      (let [marks (fn [source]
                    (into {} (filter (comp bracket? val)) (:objects (read source))))
            original (marks tree)
            current (marks (move-bracket-graphics tree baseline document))]
        (-> document
            (update :objects merge current)
            (update-in [:cdx-source :baseline :objects] merge original)))
      document)))

(defn restore-legacy-alternatives [document]
  (if-let [tree (and (not (some :frames (:alternative-definitions document))) (get-in document [:cdx-source :tree]))]
    (let [restored (alternatives/read-definitions tree document)]
      (cond-> restored
        (:alternative-definitions restored)
        (as-> document
              (let [tree (alternatives/project-legacy-properties tree)]
                (-> (alternatives/read-definitions tree document)
                    (assoc-in [:cdx-source :tree] tree)
                    (update-in [:cdx-source :baseline] #(alternatives/read-definitions tree %)))))))
    document))

(defn restore-legacy-caption-rotations [document]
  (let [{:keys [tree baseline]} (:cdx-source document)]
    (reduce-kv (fn [doc id {:keys [kind cdx-path] :as original}]
                 (if-let [rotation (when (and (= :text kind) cdx-path (not (contains? original :rotation)))
                                     (coord-prop (get-in tree cdx-path) 0x205 nil))]
                   (let [current (get-in doc [:objects id])]
                     (cond-> (assoc-in doc [:cdx-source :baseline :objects id :rotation] rotation)
                       (and (= :text (:kind current)) (= cdx-path (:cdx-path current))
                            (not (contains? current :rotation)))
                       (assoc-in [:objects id :rotation] rotation)))
                   doc))
               document (:objects baseline))))

(defn place-on-page
  "Keep new/selected artwork inside the native page; retain imported page layouts."
  [document]
  (if (retain-page-layout? document) document
      (let [[left top] (drawing/bounds (drawing/with-literal-query-labels document))
            delta [(max 0 (- page-margin left)) (max 0 (- page-margin top))]]
        (if (= [0 0] delta) document
            (m/transform-selection document (m/all-items document) #(v/translate % delta))))))

(defn- binary-closed-shapes [tree document]
  (let [closed-ids (into #{} (keep (fn [[id object]]
                                    (when (and (= :shape (:kind object)) (seq (:beziers object))) id)))
                         (:objects document))]
    (if (empty? closed-ids) tree
      (letfn [(visit [object]
                (cond-> object
                  (and (= 0x8008 (:tag object)) (closed-ids (:id object))
                       (#{[0] [1]} (prop object 0xa38)))
                  (update :properties shapes/binary-closure)
                  (seq (:children object)) (update :children #(mapv visit %))))]
        (visit tree)))))

(defn- binary-tree [document circles?]
  (let [copied? (boolean (seq (:cdx-imports document)))
        document (place-on-page (cond-> document (not copied?) project-binary-captions))
        tree (-> (write-for-transfer document copied? circles?) (binary-closed-shapes document))]
    ;; Copied source records become addressable only after the trees are merged.
    (-> (cond-> tree (or copied? (:xml tree)) xml-schema/restore-source-settings)
        text/plain-object-tag-names)))

(defn write-binary [document & [circles?]]
  (cdx/write (binary-tree document circles?)))
