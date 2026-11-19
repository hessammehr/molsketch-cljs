(ns molsketch-cljs.events
  (:require [molsketch-cljs.constants
             :refer [mouse-offset-horizontal
                     mouse-offset-vertical]]))


(defn parse-mouse-event [ev]
  {:x (- (aget ev "pageX") mouse-offset-horizontal)
   :y (- (aget ev "pageY") mouse-offset-vertical)
   :button (aget ev "button")})

(defn parse-keyboard-event [ev]
  {:key (char (aget ev "keyCode"))
   :shift (aget ev "shiftKey")
   :ctrl (aget ev "ctrlKey")})

(defn canvas-layer [canvas]
  (.querySelector canvas "[data-canvas-layer]"))

(defn svg-local-point [element [x y]]
  (when-let [matrix (.getScreenCTM element)]
    (let [point (.matrixTransform (js/DOMPoint. x y) (.inverse matrix))]
      [(.-x point) (.-y point)])))

(defn svg-point [element event]
  (svg-local-point element [(.-clientX event) (.-clientY event)]))
