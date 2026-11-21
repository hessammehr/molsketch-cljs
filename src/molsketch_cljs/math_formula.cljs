(ns molsketch-cljs.math-formula
  "Typeset source once and store the vector result with the editable formula."
  (:require [clojure.string :as str]
            [molsketch-cljs.svg-artwork :as svg-artwork]
            [molsketch-cljs.util :as v]))

(goog-define BROWSER_ONLY false)

(defonce ^:private browser-loader (atom nil))
(defonce ^:private pending (atom nil))

(defn configure-browser! [loader]
  (reset! browser-loader loader))

(defn- ready! []
  (or @pending
      (reset! pending
              (-> (js/Promise.resolve)
                  (.then (fn []
                           (if (or BROWSER_ONLY (exists? js/window))
                             (if-let [load! (or @browser-loader (aget js/globalThis "loadMolsketchFormulas"))]
                               (load!)
                               (throw (ex-info "The formula renderer is unavailable." {})))
                             (js/require "../scripts/formula-renderer.cjs"))))
                  (.catch (fn [error]
                            (reset! pending nil)
                            (throw error)))))))

(defn- validate-source [tex size]
  (when-not (and (string? tex) (not (str/blank? tex)))
    (throw (ex-info "Enter a formula in LaTeX." {})))
  (when-not (and (number? size) (js/Number.isFinite size) (pos? size))
    (throw (ex-info "Enter a positive formula size." {}))))

(defn validate [{:keys [kind tex point-size]}]
  (when (= kind :math-formula) (validate-source tex point-size)))

(defn typeset [tex size]
  (-> (js/Promise.resolve)
      (.then (fn [] (validate-source tex size) (ready!)))
      (.then (fn [render!] (render! tex size)))
      (.then (fn [source]
               (let [[object _] (svg-artwork/from-source source)]
                 (assoc object :kind :math-formula :tex tex :point-size size))))))

(defn placed
  "Change the glyph layout while preserving the centre, rotation and scale."
  [formula center previous]
  (let [base (or previous formula)
        ratios (if previous (map / (svg-artwork/size formula) (svg-artwork/size previous)) [1 1])
        [major minor] (map (fn [ratio axis] (v/translate center (v/scale (v/displacement (:center base) axis) ratio)))
                          ratios [(:major base) (:minor base)])]
    (merge (select-keys previous [:style :z-order :layer]) formula {:center center :major major :minor minor})))
