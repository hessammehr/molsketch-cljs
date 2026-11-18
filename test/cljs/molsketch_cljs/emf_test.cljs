(ns molsketch-cljs.emf-test
  (:require [cljs.test :refer-macros [deftest is]]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.emf :as emf]
            [molsketch-cljs.model-test :refer [ethanol]]))

(defn records [file]
  (let [view (js/DataView. (.-buffer file))]
    (loop [offset 0 result []]
      (if (= offset (.-length file)) result
        (let [tag (.getUint32 view offset true)
              size (.getUint32 view (+ offset 4) true)]
          (when (or (< size 8) (not (zero? (mod size 4))) (> (+ offset size) (.-length file)))
            (throw (ex-info "Bad EMF record length" {:offset offset :size size})))
          (recur (+ offset size) (conj result [tag (js/DataView. (.-buffer file) offset size)])))))))

(defn record-text [view]
  (let [count (.getUint32 view 44 true)
        offset (.getUint32 view 48 true)]
    (apply str (for [i (range count)]
                 (js/String.fromCharCode (.getUint16 view (+ offset (* i 2)) true))))))

(deftest enhanced-metafile-retains-vector-artwork
  (let [from [36 0] to [80 0]
        arrow {:kind :arrow :from from :to to :arrow-type :fishhook
               :arc (arrows/arc-through from [54 30] to)}
        caption {:kind :text :pos [35 38] :runs [{:text "ΔG° — 𝛼" :face 7 :color "#174b76"}]}
        document (-> ethanol
                     (assoc-in [:bonds 4 :display] :dash)
                     (assoc :objects {6 arrow 7 caption}))
        file (emf/write document)
        packets (records file)
        kinds (map first packets)
        header (second (first packets))
        frame (drawing/export-frame document)
        paints (filter (fn [[tag]] (= 95 tag)) packets)
        texts (keep (fn [[tag view]] (when (= tag 84) (record-text view))) packets)]
    (is (= [1 14] [(first kinds) (last kinds)]))
    (is (= 0x464d4520 (.getUint32 header 40 true)))
    (is (= (.-length file) (.getUint32 header 48 true)))
    (is (= (count packets) (.getUint32 header 52 true)))
    (is (<= (abs (- (:width frame) (* (/ 72 2540) (.getInt32 header 32 true)))) 0.015))
    (is (some #{[5 60 64]} (partition 3 1 kinds)) "An unstyled arrow group preserves its cubic shaft")
    (is (some #{[61 60 63]} (partition 3 1 kinds)) "The fishhook head retains its closed contour")
    (is (some #(< 0 (.getUint32 (second %) 48 true)) paints) "Dashes retain explicit lengths")
    (is (some #{"ΔG° — 𝛼"} texts) "The text run and supplementary UTF-16 character survive")
    (is (every? (set (vals emf/record-types)) kinds) "Only vector and drawing-state records are emitted")))
