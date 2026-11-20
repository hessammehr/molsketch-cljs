(ns molsketch-cljs.emf-test
  (:require [cljs.test :refer-macros [deftest is]]
            [clojure.string :as str]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.emf :as emf]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.model :as m]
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
    (is (some #{[61 60 62]} (partition 3 1 kinds)) "The fishhook head retains its closed contour without an outline")
    (is (some #(< 0 (.getUint32 (second %) 48 true)) paints) "Dashes retain explicit lengths")
    (is (some #{"ΔG° — 𝛼"} texts) "The text run and supplementary UTF-16 character survive")
    (is (every? (set (vals emf/record-types)) kinds) "Only vector and drawing-state records are emitted")))

(deftest palette-colours-survive-vector-and-chemdraw-exports
  (let [colours (into {} m/drawing-colours)
        gold (colours "Gold")
        teal (colours "Teal")
        vermilion (colours "Vermilion")
        leaf (colours "Leaf")
        document (-> (assoc ethanol :objects {6 {:kind :text :pos [36 25] :runs [{:text "EtOH" :face 1 :color "#000000"}]
                                                 :text "EtOH"}
                                             7 {:kind :arrow :from [32 0] :to [80 0]}})
                     (m/style-items #{[:nodes 3]} {:color vermilion})
                     (m/style-items #{[:bonds 5]} {:color gold})
                     (m/style-items #{[:objects 6]} {:color leaf})
                     (m/style-items #{[:objects 7]} {:color teal}))
        source (svg/write document)
        packets (records (emf/write document))
        paint (into #{} (keep (fn [[tag view]]
                                (case tag
                                  24 (.getUint32 view 8 true)
                                  39 (.getUint32 view 16 true)
                                  95 (.getUint32 view 40 true)
                                  nil))) packets)]
    (is (= ["#E54438" "#21773F" "#3B7E88" "#A86B00"] [vermilion leaf teal gold]))
    (is (nil? (get-in document [:bonds 4 :style])))
    (is (= document (svg/read source)))
    (doseq [colour [gold teal vermilion leaf]]
      (is (contains? paint (emf/color-ref colour))))
    (doseq [actual [(chemdraw/read (cdx/read (cdx/write (chemdraw/write document))))
                    (cdxml/read (cdxml/write document))]]
      (is (= (mapv str/lower-case [vermilion gold leaf teal])
             (mapv str/lower-case
                   [(get-in actual [:nodes 3 :style :color])
                    (get-in actual [:bonds 5 :style :color])
                    (get-in actual [:objects 6 :runs 0 :color])
                    (get-in actual [:objects 7 :style :color])]))))))
