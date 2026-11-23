(ns molsketch-cljs.atom-query)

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
