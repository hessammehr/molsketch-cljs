(ns molsketch-cljs.atom-query
  (:require [clojure.string :as str]
            [molsketch-cljs.model :as m]))

(def ring-bond-counts
  (array-map
   :none         {:label "0"         :marker "r0" :cdx 0 :xml "NoRingBonds"    :mdl -1}
   :as-drawn     {:label "As drawn"  :marker "r*" :cdx 1 :xml "AsDrawn"        :mdl -2}
   :two          {:label "2"         :marker "r2" :cdx 2 :xml "SimpleRing"     :mdl 2}
   :three        {:label "3"         :marker "r3" :cdx 3 :xml "Fusion"         :mdl 3}
   :four-or-more {:label "4 or more" :marker "r4" :cdx 4 :xml "SpiroOrHigher" :mdl 4}))

(def cdx-count (into {} (map (fn [[mode {:keys [cdx]}]] [cdx mode])) ring-bond-counts))
(def mdl-count (into {} (map (fn [[mode {:keys [mdl]}]] [mdl mode])) ring-bond-counts))
(def cdx-xml-count (into {-1 "Unspecified"} (map (fn [[_ {:keys [cdx xml]}]] [cdx xml])) ring-bond-counts))

(def unsaturation-modes
  (array-map
   :unsaturated {:label "At least one unsaturated bond" :marker "u" :cdx 2 :xml "MustBePresent"}
   :saturated   {:label "No unsaturated bonds"          :marker "u0" :cdx 1 :xml "MustBeAbsent"}))

(def cdx-unsaturation (into {} (map (fn [[mode {:keys [cdx]}]] [cdx mode])) unsaturation-modes))
(def cdx-xml-unsaturation
  (into {0 "Unspecified"} (map (fn [[_ {:keys [cdx xml]}]] [cdx xml])) unsaturation-modes))

(defn substitution-text [{:keys [exact maximum minimum as-drawn]}]
  (cond
    as-drawn "*"
    minimum "6+"
    :else (str/join ", " (cond-> [] (some? exact) (conj (str exact))
                                    (some? maximum) (conj (str "≤" maximum))))))

(defn parse-substitution [text]
  (let [text (str/trim (or text ""))
        [_ exact bound standalone-bound] (re-matches #"(?:(\d+)(?:\s*,\s*(?:<=|≤)\s*(\d+))?|(?:<=|≤)\s*(\d+))" text)
        exact (some-> exact js/Number)
        maximum (some-> (or bound standalone-bound) js/Number)]
    (cond
      (empty? text) nil
      (= text "*") {:as-drawn true}
      (#{"6+" ">=6" "≥6"} text) {:minimum 6}
      (and (or exact maximum) (<= (or exact 0) 255) (<= (or maximum 0) 255))
      (cond-> {} (some? exact) (assoc :exact exact) (some? maximum) (assoc :maximum maximum))
      :else (throw (ex-info "Enter a count from 0 to 255, ≤ followed by a maximum, 6+, or * for as drawn" {})))))

(defn heavy-degree [document id]
  (count (remove #(#{:H :D :T} (get-in document [:nodes % :elem])) (m/neighbours document id))))

(defn mdl-substitution [code]
  (cond
    (= -2 code) {:as-drawn true}
    (= -1 code) {:exact 0}
    (and (js/Number.isInteger code) (<= 1 code 5)) {:exact code}
    (= 6 code) {:minimum 6}))

(defn substitution-mdl-code [{:keys [exact maximum minimum as-drawn]}]
  (cond
    as-drawn -2
    (= minimum 6) 6
    (and (= 0 maximum) (or (nil? exact) (= 0 exact))) -1
    (and (some? exact) (<= 0 exact 5) (or (nil? maximum) (<= exact maximum))) (if (zero? exact) -1 exact)))
