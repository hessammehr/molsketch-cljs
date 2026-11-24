(ns molsketch-cljs.events)

(defn canvas-layer [canvas]
  (.querySelector canvas "[data-canvas-layer]"))

(defn svg-local-point [element [x y]]
  (when-let [matrix (.getScreenCTM element)]
    (let [point (.matrixTransform (js/DOMPoint. x y) (.inverse matrix))]
      [(.-x point) (.-y point)])))

(defn svg-point [element event]
  (svg-local-point element [(.-clientX event) (.-clientY event)]))
