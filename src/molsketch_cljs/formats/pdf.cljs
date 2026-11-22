(ns molsketch-cljs.formats.pdf
  "Decode PDF pages into static SVG artwork at their original physical size."
  (:require [clojure.string :as str]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.svg-artwork :as artwork]))

(goog-define BROWSER_ONLY false)

(defonce ^:private browser-worker (atom nil))

(defn configure-browser! [url]
  (reset! browser-worker url))

(defn mime? [type] (= "application/pdf" type))

(defn filename? [filename]
  (str/ends-with? (str/lower-case (or filename "")) ".pdf"))

(defn- worker-convert [bytes options]
  (js/Promise.
   (fn [resolve reject]
     (let [url (or @browser-worker (aget js/globalThis "molsketchPdfWorker"))
           worker (js/Worker. (or url (throw (ex-info "The PDF decoder is unavailable." {}))) #js {:type "module"})
           finish (fn [event]
                    (.terminate worker)
                    (if-let [error (aget (.-data event) "error")]
                      (reject (ex-info error {}))
                      (resolve (.-data event))))
           fail (fn [_]
                  (.terminate worker)
                  (reject (ex-info "Could not start the PDF decoder." {})))]
       (.addEventListener worker "message" finish #js {:once true})
       (.addEventListener worker "error" fail #js {:once true})
       (.postMessage worker #js {:bytes bytes :options options} #js [bytes])))))

(defn- convert [bytes]
  (let [options #js {:includeLinks false :includeAnnotations false :includeHiddenText false
                     :fontStrategy "local" :collapseSpaceLocalFont 0 :minStrokeWidth 0.1}]
    (if (or BROWSER_ONLY (exists? js/window))
      (worker-convert bytes options)
      ((js/require "../scripts/pdf-import.cjs") bytes options))))

(defn- page-artwork [source]
  (let [tree (xml/element-tree (.-documentElement (xml/parse source)))
        [_ _ width height] (str/split (str/trim (get-in tree [:attrs "viewBox"] "")) #"[,\s]+")
        tree (update tree :attrs assoc "width" (str width "pt") "height" (str height "pt"))]
    (try
      (artwork/from-source (xml/write-tree tree))
      (catch cljs.core.ExceptionInfo error
        (let [{:keys [feature omitted?]} (ex-data error)]
          (when-not (= :empty-svg feature) (throw error))
          ;; Preserve a blank page's dimensions without painting a background.
          (let [box {:name "rect" :attrs {"width" width "height" height "fill" "none"}}
                [page] (artwork/from-source (xml/write-tree (assoc tree :children [box])))]
            [page omitted?]))))))

(defn read-pages [bytes]
  (-> (convert bytes)
      (.then (fn [result]
               (mapv #(page-artwork (aget % "svg")) (array-seq (aget result "pages")))))))
