(ns molsketch-cljs.printing
  "Print the same vector artwork as SVG on a sheet sized to the drawing."
  (:require [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.xml :as xml]))

(defn page [document & [title]]
  (let [{:keys [width height] :as frame} (drawing/export-frame document)
        ;; Round the paper up to whole points to keep print layout off page boundaries.
        paper-width (max 36 (js/Math.ceil width))
        paper-height (max 36 (js/Math.ceil height))]
    (str "<!doctype html><html><head><meta charset=\"utf-8\"><title>"
         (xml/escape-text (or title "Molsketch structure")) "</title>"
         "<style>@page{size:" paper-width "pt " paper-height "pt;margin:0}"
         "html,body{margin:0;padding:0;color-scheme:light;print-color-adjust:exact}"
         "body>svg{position:absolute;display:block;left:" (/ (- paper-width width) 2)
         "pt;top:" (/ (- paper-height height) 2) "pt}</style></head><body>"
         (xml/hiccup (svg/artwork document frame)) "</body></html>")))

(defn print-drawing [model title]
  (js/Promise.
   (fn [resolve reject]
     (let [frame (.createElement js/document "iframe")]
       (some-> (.querySelector js/document "iframe[data-molsketch-print]") .remove)
       (.setAttribute frame "data-molsketch-print" "")
       (.setAttribute frame "aria-hidden" "true")
       (.setAttribute frame "tabindex" "-1")
       ;; Keep the frame renderable without displaying a second drawing on the canvas.
       (.setAttribute frame "style" "position:fixed;left:-10000px;top:0;width:1px;height:1px;border:0")
       (set! (.-onload frame)
             (fn []
               (set! (.-onload frame) nil)
               (let [fonts (some-> frame .-contentDocument .-fonts)]
                 (-> (js/Promise.resolve (some-> fonts .-ready))
                     (.then (fn []
                              (when (.-isConnected frame)
                                (.print (.-contentWindow frame)))
                              (resolve nil)))
                     (.catch reject)))))
       (set! (.-srcdoc frame) (page model title))
       (.appendChild (.-body js/document) frame)))))
