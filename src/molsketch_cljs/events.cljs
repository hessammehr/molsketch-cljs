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

(defn svg-point [svg event]
  (let [p (.createSVGPoint svg)]
    (set! (.-x p) (.-clientX event))
    (set! (.-y p) (.-clientY event))
    (let [p (.matrixTransform p (.inverse (.getScreenCTM svg)))] [(.-x p) (.-y p)])))

(defn canvas-offset [svg [width height] [x y]]
  (let [rect (.getBoundingClientRect svg)
        screen-width (.-width rect)
        screen-height (.-height rect)]
    (when (and (pos? screen-width) (pos? screen-height))
      [(* width (/ (- x (.-left rect)) screen-width))
       (* height (/ (- y (.-top rect)) screen-height))])))
