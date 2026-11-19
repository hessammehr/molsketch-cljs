(ns molsketch-cljs.reaction-extension
  "Place an editable product copy and extend its linked reaction."
  (:require [molsketch-cljs.arrange :as arrange]
            [molsketch-cljs.atom-mapping :as mapping]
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

(defn prepare [document selection]
  (let [selection (m/expand-selection document selection)
        touched (m/selection-nodes document selection)
        arrows (edit/selected-arrows document selection)
        linked (when (= 1 (count arrows)) (edit/linked-step document (first arrows)))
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
    (let [[scheme step] (if explicit? [(:scheme linked) previous] (first candidates))
          fragment (m/separate-stereo-groups document (m/selected-document document (m/molecular-items document source)))
          [l t r b :as box] (arrange/bounds fragment (m/all-items fragment))
          arrow (get-in document [:objects (first (:arrows step))])
          direction (if (and (:from arrow) (:to arrow) (> (v/distance (:from arrow) (:to arrow)) 1e-8))
                      (v/normalize (v/displacement (:from arrow) (:to arrow)) 1) [1 0])]
      {:base document :scheme scheme :source (vec (sort source)) :fragment fragment
       :center (arrange/center box) :radius [(/ (- r l) 2) (/ (- b t) 2)]
       :unit (get-in document [:style :bond-length]) :direction direction :style (:style arrow)})))

(defn preview [{:keys [fragment center radius unit direction style]} point snap?]
  (let [[x y :as raw] (v/displacement center point)
        length (v/len raw)
        angle (* (/ js/Math.PI 6) (js/Math.round (/ (js/Math.atan2 y x) (/ js/Math.PI 6))))
        axis (cond (< length 1e-8) direction
                   snap? [(js/Math.cos angle) (js/Math.sin angle)]
                   :else (v/normalize raw 1))
        clearance (+ (v/inner-product radius (mapv abs axis)) (* 0.85 unit))
        length (max length (+ (* 2 clearance) (* 3 unit)))
        at #(v/translate center (v/scale axis %))
        offset (v/scale axis length)
        arrow (cond-> {:kind :arrow :from (at clearance) :to (at (- length clearance))}
                (seq style) (assoc :style style))
        artwork (m/transform-selection fragment (m/all-items fragment) #(v/translate % offset))]
    {:offset offset :arrow arrow
     :artwork (assoc-in artwork [:objects (m/next-id artwork)] arrow)}))

(defn place [{:keys [base scheme source fragment]} {:keys [offset arrow]}]
  (let [[document selection ids] (m/append-document base fragment offset)
        product (mapv #(ids [:nodes %]) source)
        pairs (into [] (keep (fn [[a b]] (when (mapping/atom-kind (get-in base [:nodes a])) [a b])))
                    (map vector source product))
        arrow-id (m/next-id document)
        document (assoc-in document [:objects arrow-id] arrow)
        step {:reactants [source] :products [product] :arrows [arrow-id] :atom-map pairs :auto-map pairs}
        [document scheme] (reactions/save-scheme document scheme (conj (vec (get-in document [:schemes scheme])) step))]
    {:document document :selection selection :scheme scheme :arrow arrow-id :product product
     :bonds (mapv #(ids [:bonds %]) (sort (keys (:bonds fragment))))}))
