(ns molsketch-cljs.formats.drawio
  (:require [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.xml :as xml]))

(defn- image-model [source {:keys [width height]}]
  ;; draw.io stores the SVG's base64 payload without the MIME parameter in cell styles.
  (let [image (str "data:image/svg+xml," (subs (svg/data-url source) (count svg/data-url-prefix)))
        model-length #(* % (/ 96 72))]
    [:mxGraphModel
     [:root
      [:mxCell {:id "0"}]
      [:mxCell {:id "1" :parent "0"}]
      [:mxCell {:id "2" :parent "1" :vertex 1
                :style (str "shape=image;imageAspect=1;aspect=fixed;image=" image ";")}
       [:mxGeometry {:as "geometry" :x 30 :y 30 :width (model-length width) :height (model-length height)}]]]]))

(defn- prepare-drawing [document wrap]
  (let [frame (drawing/export-frame document)
        svg (svg/prepare-drawing document frame)
        finish (fn [{:keys [source] :as result}]
                 (assoc result :source (xml/hiccup (wrap (image-model source frame)))))]
    (if (map? svg) (finish svg) (.then svg finish))))

(defn clipboard-drawing [document]
  (prepare-drawing document identity))

(defn export-drawing [document]
  (js/Promise.resolve
   (prepare-drawing document (fn [model] [:mxfile [:diagram {:id "drawing" :name "Drawing"} model]]))))
