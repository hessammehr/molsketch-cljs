(ns molsketch-cljs.formats.native
  (:require [cljs.reader :as reader]
            [molsketch-cljs.cip :as cip]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.math-formula :as math-formula]
            [molsketch-cljs.model :as model]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.raster-artwork :as raster-artwork]
            [molsketch-cljs.svg-artwork :as svg-artwork]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.molfile :as molfile]))

(defn read [text]
  (let [document (reader/read-string text)]
    (when-not (and (map? (:nodes document)) (map? (:bonds document))
                   (or (nil? (:objects document)) (map? (:objects document))))
      (throw (ex-info "This is not a molsketch drawing" {})))
    (when-let [data (:groups document)]
      (when-not (and (map? data) (every? set? (vals data)) (groups/valid? data (model/all-items document)))
        (throw (ex-info "The drawing contains invalid group membership" {}))))
    (when-some [data (:group-opacity document)]
      (when-not (and (map? data)
                     (every? (fn [[id value]]
                               (and (contains? (:groups document) id) (number? value) (< 0 value 1))) data))
        (throw (ex-info "The drawing contains invalid group opacity" {}))))
    (when-not (ring-fills/valid? document)
      (throw (ex-info "The drawing contains an invalid ring fill" {})))
    (run! svg-artwork/validate (vals (:objects document)))
    (run! math-formula/validate (vals (:objects document)))
    (run! raster-artwork/validate (vals (:objects document)))
    (molfile/validate (-> (merge model/blank document)
                          (update :nodes update-vals symbols/identify-lone-pairs)
                          (chemdraw/reserve-source-ids (get-in document [:cdx-source :tree]))
                          chemdraw/restore-legacy-brackets chemdraw/restore-legacy-alternatives
                          chemdraw/restore-legacy-caption-rotations chemdraw/restore-legacy-analysis
                          model/retain-arrow-anchors))))

(defn write [document] (pr-str (chemdraw/compact-source (cip/cache-values document))))
