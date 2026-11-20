(ns molsketch-cljs.reaction-extension
  "Place an editable product copy and extend its linked reaction."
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
                    (if (= :arrow (:kind object))
                      (let [{:keys [line-width bold-width] :as style} (drawing/style document object)
                            clearance (+ gap (/ (if (= :bold (:line-type object)) bold-width line-width) 2))]
                        (for [path (arrows/painted-paths object style)
                              segment (partition 2 1 (curves/samples path))]
                          (v/segment-box segment clearance)))
                      [(padded (arrange/bounds document #{[:objects id]}))])))
          (:objects document))))

(defn- source-for-selection [document selection]
  (let [selection (m/expand-selection document selection)
        touched (m/selection-nodes document selection)
        arrows (edit/selected-arrows document selection)
        linked (when (= 1 (count arrows)) (reactions/linked-step document (first arrows)))
        previous (edit/current-step linked)
        products (:products previous)
        seeds (if (seq touched) touched (when (= 1 (count products)) (first products)))
        source (when (seq seeds) (m/component document (first seeds)))
        candidates (related-steps document source)
        explicit? (and previous (some #(uses-source? previous % source) m/reaction-molecule-roles))]
    (when-not (and (seq source) (every? source seeds) (<= (count arrows) 1))
      (throw (ex-info "Choose one molecule or a linked arrow with a single product" {})))
    (when (and (not explicit?) (> (count candidates) 1))
      (throw (ex-info "This molecule belongs to several schemes. Select one of its linked arrows too." {})))
    (let [[scheme step] (if explicit? [(:scheme linked) previous] (first candidates))]
      {:scheme scheme :step step :source source})))

(defn linked-selection? [document selection]
  (when (and (seq (:schemes document)) (seq selection))
    (try (some? (:scheme (source-for-selection document selection)))
         (catch :default _ false))))

(defn prepare [document selection]
  (let [{:keys [scheme step source]} (source-for-selection document selection)
        fragment (m/separate-stereo-groups document (m/selected-document document (m/molecular-items document source)))
        [l t r b :as box] (arrange/bounds fragment (m/all-items fragment))
        arrow (get-in document [:objects (first (:arrows step))])
        unit (get-in document [:style :bond-length])
        direction (if (and (:from arrow) (:to arrow) (> (v/distance (:from arrow) (:to arrow)) 1e-8))
                    (v/normalize (v/displacement (:from arrow) (:to arrow)) 1) [1 0])]
    {:base document :scheme scheme :source (vec (sort source)) :fragment fragment
     :center (arrange/center box) :box box :radius [(/ (- r l) 2) (/ (- b t) 2)]
     :unit unit :direction direction :style (:style arrow) :obstacles (delay (obstacles document unit))}))

(defn- geometry [{:keys [center radius unit style]} axis length extra]
  (let [clearance (+ (v/inner-product radius (mapv abs axis)) (* 0.85 unit))
        length (+ (max length (+ (* 2 clearance) (* 3 unit))) extra)
        at #(v/translate center (v/scale axis %))
        arrow (cond-> {:kind :arrow :from (at clearance) :to (at (- length clearance))}
                (seq style) (assoc :style style))]
    {:offset (v/scale axis length) :arrow arrow}))

(defn- clear-placement? [box obstacles {:keys [offset arrow]}]
  (let [product (arrange/translated-box box offset)]
    (not-any? #(or (v/boxes-intersect? product %)
                   (v/segment-intersects-box? (:from arrow) (:to arrow) %))
              obstacles)))

(defn- automatic-placement [{:keys [unit direction box obstacles] :as plan}]
  (let [obstacles @obstacles]
    (first (filter #(clear-placement? box obstacles %)
                   (for [extra [0 2 4]
                         turn [0 30 -30 60 -60 90 -90 120 -120 150 -150 180]]
                     (geometry plan (v/rotate-degrees direction turn) 0 (* extra unit)))))))

(defn preview [{:keys [fragment center] :as plan} point snap?]
  (let [[x y :as raw] (when point (v/displacement center point))
        length (if raw (v/len raw) 0)
        placement (if (< length 1e-8) (automatic-placement plan)
                    (let [angle (* (/ js/Math.PI 6) (js/Math.round (/ (js/Math.atan2 y x) (/ js/Math.PI 6))))
                          axis (if snap? [(js/Math.cos angle) (js/Math.sin angle)] (v/normalize raw 1))]
                      (geometry plan axis length 0)))]
    (when-let [{:keys [offset arrow]} placement]
      (let [artwork (m/transform-selection fragment (m/all-items fragment) #(v/translate % offset))]
        (assoc placement :artwork (assoc-in artwork [:objects (m/next-id artwork)] arrow))))))

(defn place [{:keys [base scheme source fragment]} {:keys [offset arrow]}]
  (when-not arrow
    (throw (ex-info "Choose a clear position for the product" {})))
  (let [[document selection ids] (m/append-document base fragment offset)
        product (mapv #(ids [:nodes %]) source)
        pairs (into [] (keep (fn [[a b]] (when (mapping/atom-kind (get-in base [:nodes a])) [a b])))
                    (map vector source product))
        arrow-id (m/next-id document)
        document (assoc-in document [:objects arrow-id] arrow)
        step {:reactants [source] :products [product] :arrows [arrow-id] :atom-map pairs :auto-map pairs
              :follow-participants? true}
        [document scheme] (reactions/save-scheme document scheme (conj (vec (get-in document [:schemes scheme])) step))]
    {:document document :selection selection :scheme scheme :arrow arrow-id :product product
     :bonds (mapv #(ids [:bonds %]) (sort (keys (:bonds fragment))))}))
