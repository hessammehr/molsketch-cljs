(ns molsketch-cljs.app
  (:require [reagent.dom.client :as dom]
            [molsketch-cljs.component :as component]))

(defonce root (atom nil))

(defn ^:dev/after-load render! []
  (when @root (dom/render @root [:r> component/editor-component #js {:standalone true}])))

(defn ^:export init []
  (when-not @root (reset! root (dom/create-root (.getElementById js/document "app"))))
  (render!))
