(ns molsketch-cljs.reaction-extension
  "Preview an editable molecule copy and extend its linked reaction."
  (:require [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.atom-mapping :as mapping]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.reaction-edit :as edit]
            [molsketch-cljs.reactions :as reactions]
            [molsketch-cljs.util :as v]))

(defn uses-source? [step role source]
  (some (comp #{source} set) (role step)))

(defn related-steps [document source]
  (into [] (keep (fn [[scheme steps]]
                   (when-let [step (or (last (filter #(uses-source? % :products source) steps))
                                       (first (filter #(uses-source? % :reactants source) steps)))]
                     [scheme step]))) (sort-by key (:schemes document))))

(defn- obstacles [document unit]
  (let [gap (* 0.18 unit)
        padded (fn [[l t r b]] (v/segment-box [[l t] [r b]] gap))
        molecules (map #(padded (arrange/bounds document (m/molecular-items document %))) (m/components document))]
    (into (vec molecules)
          (mapcat (fn [[id object]]
                    (cond
                      (= :arrow (:kind object))
                      (let [{:keys [line-width bold-width] :as style} (drawing/style document object)
                            clearance (+ gap (/ (if (= :bold (:line-type object)) bold-width line-width) 2))]
                        (for [path (arrows/painted-paths object style)
                              segment (partition 2 1 (curves/samples path))]
                          (v/segment-box segment clearance)))
                      (or (not (m/layerable-artwork? object))
                          (and (= :text (:kind object)) (not (m/background-artwork? document id))))
                      [(padded (arrange/bounds document #{[:objects id]}))])))
          (:objects document))))

(defn- source-for-selection [document selection side]
  (let [selection (m/expand-selection document selection)
        touched (m/selection-nodes document selection)
        arrows (edit/selected-arrows document selection)
        linked (when (= 1 (count arrows)) (reactions/linked-step document (first arrows)))
        previous (edit/current-step linked)
        sides (if (seq touched)
                [:product :precursor]
                (cond-> []
                  (= 1 (count (:products previous))) (conj :product)
                  (= 1 (count (:reactants previous))) (conj :precursor)))
        side (or side (first sides) :product)
        participants ((if (= side :precursor) :reactants :products) previous)
        seeds (if (seq touched) touched (when (= 1 (count participants)) (first participants)))
        source (when (seq seeds) (m/component document (first seeds)))
        candidates (related-steps document source)
        explicit? (and previous (some #(uses-source? previous % source) m/reaction-molecule-roles))]
    (when-not (and (seq source) (every? source seeds) (<= (count arrows) 1))
      (throw (ex-info (if (= side :precursor)
                        "Choose one molecule or a linked arrow with a single reactant"
                        "Choose one molecule or a linked arrow with a single product") {})))
    (when (and (not explicit?) (> (count candidates) 1))
      (throw (ex-info "This molecule belongs to several schemes. Select one of its linked arrows too." {})))
    (let [[scheme step] (if explicit? [(:scheme linked) previous] (first candidates))
          arrow-id (if explicit? (first arrows) (first (:arrows step)))]
      {:scheme scheme :arrow (get-in document [:objects arrow-id]) :source source :side side :sides sides})))

(defn extendable-selection? [document selection]
  (when (and (seq (:schemes document)) (seq selection))
    (let [items (m/expand-selection document selection)
          arrows (edit/selected-arrows document items)
          atom (some (fn [[kind id]] (when (= kind :nodes) id)) items)
          whole? (and atom (every? #(contains? items [:nodes %]) (m/component document atom)))]
      ;; A local atom or bond selection should offer local editing controls.
      (when (or (seq arrows) whole?)
        (try (some? (:scheme (source-for-selection document selection nil)))
             (catch :default _ false))))))

(defn- continuation-appearance [arrow]
  ;; The new step has its own direction and reaction outcome.
  (cond-> (select-keys arrow [:style])
    (#{:solid :dash :bold} (:line-type arrow)) (assoc :line-type (:line-type arrow))
    (#{:normal :retrosynthetic} (:arrow-type arrow :normal))
    (merge (cond-> (select-keys arrow [:arrow-type :head :head-type :tail :shaft-spacing])
             (= :none (:head arrow)) (dissoc :head)))))

(defn- continuation-offset [arrow center radius direction]
  (when (and (:from arrow) (:to arrow) (not-any? arrow [:arc :control :control2 :beziers]))
    (let [normal (arrows/normal direction)
          offset (v/inner-product normal (v/displacement center (:from arrow)))
          extent (v/inner-product radius (mapv abs normal))]
      (when (<= 1e-8 (abs offset) extent)
        (v/scale normal offset)))))

(defn prepare
  ([document selection] (prepare document selection nil))
  ([document selection side]
   (let [{:keys [scheme arrow source side sides]} (source-for-selection document selection side)
         fragment (m/separate-stereo-groups document (m/selected-document document (m/molecular-items document source)))
         [l t r b :as box] (arrange/bounds fragment (m/all-items fragment))
         center (arrange/center box)
         radius [(/ (- r l) 2) (/ (- b t) 2)]
         retro? (reactions/retrosynthetic? arrow)
         unit (get-in document [:style :bond-length])
         direction (if (and (:from arrow) (:to arrow) (> (v/distance (:from arrow) (:to arrow)) 1e-8))
                     (v/normalize (v/displacement (:from arrow) (:to arrow)) 1) [1 0])
         copy-at-tail? (not= retro? (= :precursor side))]
     {:base document :scheme scheme :source (vec (sort source)) :fragment fragment
      :selection selection :side side :sides sides :center center
      :box box :radius radius
      :unit unit :direction (if copy-at-tail? (v/invert direction) direction)
      :copy-at-tail? copy-at-tail?
      :appearance (continuation-appearance arrow)
      :continuation-offset (continuation-offset arrow center radius direction)
      :obstacles (delay (obstacles document unit))})))

(defn- geometry [{:keys [center radius unit appearance copy-at-tail?]} axis length extra]
  (let [clearance (+ (v/inner-product radius (mapv abs axis)) (* 0.85 unit))
        length (+ (max length (+ (* 2 clearance) (* 3 unit))) extra)
        at #(v/translate center (v/scale axis %))
        near (at clearance)
        far (at (- length clearance))
        [from to] (if copy-at-tail? [far near] [near far])
        arrow (assoc appearance :kind :arrow :from from :to to)]
    {:offset (v/scale axis length) :arrow arrow}))

(defn- check-placement [{:keys [base box unit obstacles]} {:keys [offset arrow] :as placement}]
  (let [[l t r b :as product] (arrange/translated-box box offset)
        arrow-ink (drawing/arrow-paint-regions base arrow)
        margin (* 0.18 unit)
        artwork (drawing/foreground-artwork-contact base
                  (cons {:box (v/segment-box [[l t] [r b]] margin)} arrow-ink)
                  #(not= :text (:kind %)))
        blocked? (or (seq artwork)
                     (some (fn [extent]
                             (or (v/boxes-intersect? product extent)
                                 (some #(drawing/ink-contact? % {:box extent}) arrow-ink)))
                           @obstacles))]
    (cond-> placement
      blocked? (assoc :blocked? true)
      (seq artwork) (assoc :obstructing-artwork artwork))))

(defn- preferred-placement [{:keys [direction continuation-offset] :as plan} axis length extra allow-overlap?]
  (let [centered (geometry plan axis length extra)
        aligned (when (and continuation-offset (> (abs (v/inner-product direction axis)) (- 1 1e-8)))
                  (update centered :arrow m/transform-object #(v/translate % continuation-offset)))]
    (if allow-overlap?
      (or aligned centered)
      (or (when aligned
            (let [checked (check-placement plan aligned)]
              (when-not (:blocked? checked) checked)))
          (check-placement plan centered)))))

(defn- automatic-placement [{:keys [unit direction] :as plan} snap?]
  (let [direction (if snap? (v/normalize (arrows/snap-direction direction) 1) direction)
        increment (if snap? 15 30)
        turns (concat [0] (mapcat (fn [turn] [turn (- turn)]) (range increment 180 increment)) [180])]
    (first (remove :blocked?
                   (for [extra [0 2 4]
                         turn turns]
                     (preferred-placement plan (v/rotate-degrees direction turn) 0 (* extra unit) false))))))

(defn preview
  ([plan point snap?] (preview plan point snap? false))
  ([{:keys [fragment center box] :as plan} point snap? allow-overlap?]
   (let [raw (when point (v/displacement center point))
         length (if raw (v/len raw) 0)
         placement (if (< length 1e-8)
                     (automatic-placement plan snap?)
                     (let [axis (v/normalize (if snap? (arrows/snap-direction raw) raw) 1)]
                       (preferred-placement plan axis length 0 allow-overlap?)))]
     (when-let [{:keys [offset arrow]} placement]
       (let [artwork (m/transform-selection fragment (m/all-items fragment) #(v/translate % offset))]
         (assoc placement :artwork (assoc-in artwork [:objects (m/next-id artwork)] arrow)
                          :molecule-box (arrange/translated-box box offset)))))))

(defn placeable? [preview] (and (:arrow preview) (not (:blocked? preview))))

(defn- insert-step [steps step source side]
  (let [steps (vec steps)]
    (if (= :precursor side)
      (let [index (or (first (keep-indexed (fn [i step]
                                           (when (some #(uses-source? step % source) m/reaction-molecule-roles) i))
                                         steps))
                      (count steps))]
        (into (conj (subvec steps 0 index) step) (subvec steps index)))
      (conj steps step))))

(defn place [{:keys [base scheme source fragment side]} {:keys [offset arrow] :as preview}]
  (when-not (placeable? preview)
    (throw (ex-info "Choose a clear position for the molecule and its arrow" {})))
  (let [[document selection ids] (m/append-document base fragment offset)
        copy (mapv #(ids [:nodes %]) source)
        incoming? (= :precursor side)
        [reactant product] (if incoming? [copy source] [source copy])
        pairs (into [] (keep (fn [[a b]]
                              (when (mapping/atom-kind (get-in base [:nodes a]))
                                (if incoming? [b a] [a b]))))
                    (map vector source copy))
        arrow-id (m/next-id document)
        document (assoc-in document [:objects arrow-id] arrow)
        step {:reactants [reactant] :products [product] :arrows [arrow-id] :atom-map pairs :auto-map pairs
              :follow-participants? true}
        [document scheme] (reactions/save-scheme document scheme
                                               (insert-step (get-in document [:schemes scheme]) step (set source) side))]
    {:document document :selection selection :scheme scheme :arrow arrow-id :copy copy
     :bonds (mapv #(ids [:bonds %]) (sort (keys (:bonds fragment))))}))
