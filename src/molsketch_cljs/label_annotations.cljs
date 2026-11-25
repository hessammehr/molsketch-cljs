(ns molsketch-cljs.label-annotations
  "Keep atom labels in place when an inline mark becomes independently editable."
  (:require [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.util :as v]))

(defn keep-label-position [document id node removed-glyph?]
  (if (:label-pos node)
    (let [with-node #(assoc-in document [:nodes id] %)
          {:keys [pos native-pos]} (drawing/label-layout document id)
          ;; Preserve both the native trim origin and the ink position.
          node (cond-> node
                 (and (get-in document [:nodes id :label-box]) (not= pos native-pos))
                 (assoc :label-box (:native-box (drawing/label-layout (with-node node) id))))
          first-glyph-position #(:pos (first (drawing/label-glyphs % id (complement removed-glyph?))))
          old (first-glyph-position document)
          new (first-glyph-position (with-node node))]
      ;; A fixed end or middle anchor depends on the width of the remaining glyphs.
      (if (and old new (not= old new))
        (let [delta (v/displacement new old)]
          (cond-> (update node :label-pos v/translate delta)
            (:label-box node) (update :label-box #(mapv (fn [corner] (v/translate corner delta)) %))))
        node))
    node))

(defn detach-electron [document id dot position]
  (let [node (get-in document [:nodes id])
        mark (assoc (select-keys dot [:symbol :electron-id :span :style]) :offset
                    (v/displacement (:pos node) position))
        updated (-> node symbols/without-inline-electron (dissoc :label-box)
                    (update :chemical-symbols (fnil conj []) mark))]
    (keep-label-position document id updated symbols/electron-glyph?)))
