(ns molsketch-cljs.events)

(defn focus-canvas! [canvas]
  (when canvas
    ;; Restore drawing shortcuts without scrolling the page that hosts the editor.
    (.focus canvas #js {:preventScroll true})))

(defn canvas-layer [canvas]
  (.querySelector canvas "[data-canvas-layer]"))

(defn- project [inverse [x y]]
  (let [point (.matrixTransform (js/DOMPoint. x y) inverse)]
    [(.-x point) (.-y point)]))

(defn svg-local-point [element position]
  (when-let [matrix (.getScreenCTM element)]
    (project (.inverse matrix) position)))

(defn- client-position [^js event]
  [(.-clientX event) (.-clientY event)])

(defn svg-point [element event]
  (svg-local-point element (client-position event)))

(defn coalesced-svg-points [element ^js event]
  (let [native (or (.-nativeEvent event) event)]
    (when-let [read-samples (aget native "getCoalescedEvents")]
      (when-let [samples (seq (.call read-samples native))]
        (let [positions (mapv client-position samples)
              intermediate (if (= (client-position event) (peek positions)) (pop positions) positions)]
          (when (seq intermediate)
            (when-let [matrix (.getScreenCTM element)]
              (mapv (partial project (.inverse matrix)) intermediate))))))))
