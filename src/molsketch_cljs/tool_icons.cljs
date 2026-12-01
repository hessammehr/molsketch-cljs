(ns molsketch-cljs.tool-icons
  (:require [clojure.string :as str]))

(def ^:private outlines
  {:select "M3 2.5v8.5l2.2-2 1.9 3.6 1.6-.9L7 8.1l3 .1Z"
   :lasso "M6.7 11.4c-2-1.6-5-.5-4.7-3.7.3-2.7 2.9-4.5 5.4-4.5 3.9 0 5.7 1.8 5.4 4.3-.3 2.4-3.9 3.6-6.1 3.9l1.7 2.1"
   :eraser "m2 9.9 6.4-7 5.5 5-4.9 5.4H5.4L2 10.4Zm3-3 5.6 5M8.6 13.3h5.3"
   :bond "M2 12 14 4"
   :horizontal "M2 8h12"
   :vertical "M8 2v12"
   :align-left "M3 2v12m0-9h10m-10 6h6"
   :align-center "M8 2v12M3 5h10m-8 6h6"
   :align-right "M13 2v12M3 5h10m-6 6h6"
   :space-x "M2 5h3v6H2Zm9 0h3v6h-3ZM7 8h2"
   :space-y "M5 2h6v3H5Zm0 9h6v3H5ZM8 7v2"
   :space-start "M1.5 3v10M4 6h3v4H4Zm6 0h3v4h-3Z"
   :space-center "M8 3v10M2 6h3v4H2Zm9 0h3v4h-3Z"
   :space-end "M14.5 3v10M3 6h3v4H3Zm6 0h3v4H9Z"
   :parallel "M2 10 10 2m-4 12 8-8"
   :double "m2 10 11-7M3 13l11-7"
   :chain "m1.5 10.5 4.4-5 4.2 5 4.4-5"
   :clean-geometry "M2 12.5 9.4 5.1l2 2L4 14.5ZM7.4 7.1l2 2M12 1.4l.5 1.4 1.4.5-1.4.5-.5 1.4-.5-1.4-1.4-.5 1.4-.5ZM4.2 3v2.8M2.8 4.4h2.8"
   :ring "M5 2.8h6l3 5.2-3 5.2H5L2 8Z"
   :benzene "M5 2.8h6l3 5.2-3 5.2H5L2 8ZM6 4.8h4m1.7 3.6-2 3.5m-4.2-.5-2-3.5"
   :aromatic-circle "M5 2.8h6l3 5.2-3 5.2H5L2 8ZM11 8a3 3 0 1 1-6 0 3 3 0 1 1 6 0Z"
   :chair "M1.5 7.5 4.5 11l6-1.8 4 1.8-3-5.5L5.5 7Z"
   :bridge "M2 11L5.5 5h5l3.5 6H2m0 0 6-2 6 2"
   :file "M3.5 1.8h5.8L13 5.5v8.7H3.5ZM9.3 1.8v3.7H13M6 8.4h4.5M6 11h4.5"
   :information "M14 8a6 6 0 1 1-12 0 6 6 0 1 1 12 0ZM8 7v4m0-6h.01"
   :templates "M3 2h7l3 3v9H3ZM9 2v4h4M5 9l2-2 3 1v3l-3 1-2-2Z"
   :rectangle "M2.5 4.5h11v7h-11Z"
   :lock "M4 7h8v6H4ZM5.5 7V5a2.5 2.5 0 0 1 5 0v2M8 9.5v1.2"
   :unlock "M4 7h8v6H4ZM5.5 7V5a2.5 2.5 0 0 1 4.8-1M8 9.5v1.2"
   :oval "M14 8a6 4 0 1 1-12 0 6 4 0 1 1 12 0Z"
   :circle-radius "M13.5 8a5.5 5.5 0 1 1-11 0 5.5 5.5 0 1 1 11 0ZM8 8h5.5M8 7.5v1"
   :stroke-width "M2.3 5.8h6.6v4.4H2.3ZM11 5.8h3m-3 4.4h3m-1.5-4.4v4.4"
   :compare "M1.5 8c4.3-6 8.7-6 13 0-4.3 6-8.7 6-13 0Zm8.4 0a1.9 1.9 0 1 1-3.8 0 1.9 1.9 0 1 1 3.8 0Z"
   :hide-label "M2.5 2.5l11 11M6.3 4.2c2.8-.9 5.3.5 8.2 3.8-1 1.2-2 2.1-3.1 2.9M9.7 11.8c-2.8.9-5.3-.5-8.2-3.8 1-1.2 2-2.1 3.1-2.9"
   :ungroup-stereo "M14 8a6 6 0 1 1-12 0 6 6 0 1 1 12 0ZM4 12l8-8"
   :stereo "M3 12 8 4l5 8M8 4l1 8H7L8 4"
   :reset "M3 7a5 5 0 1 1 .5 4M3 3v4h4"
   :circle-charge "M14 8a6 6 0 1 1-12 0 6 6 0 1 1 12 0ZM5 8h6"
   :text "M3.5 3.6h9M8 3.6v9"
   :sample-text-size "M1.5 12 4 5l2.5 7m-4.1-2.3h3.2M9 12l2.5-8 3 8m-4.8-2.8h4"
   :abbreviation "M1.5 8h2.8m7.4 0h2.8M6.5 11V5h1.7a1.5 1.5 0 0 1 0 3H6.5m1.3 0 2 3"
   :edit "M9.4 3.3 12.7 6.6M3 13l.8-4.1 6.9-6.8L14 5.4l-6.9 6.8Z"
   :keyboard "M2 4h12v8H2ZM4.5 6.8h.5m2.7 0h.5m2.8 0h.5M5.5 9.5h5"
   :math "M13 2.5H3L8 8l-5 5.5h10"
   :square-brackets "M5.5 2.5H3v11h2.5m5-11H13v11h-2.5"
   :round-brackets "M5.5 2.5C2 5 2 11 5.5 13.5m5-11C14 5 14 11 10.5 13.5"
   :curly-brackets "M6 2.5c-3 0-1 5.5-4.3 5.5C5 8 3 13.5 6 13.5m4-11c3 0 1 5.5 4.3 5.5L14.3 8C11 8 13 13.5 10 13.5"
   :repeat-unit "M5 2.5H2.5v11H5m6-11h2.5v11H11M6.2 11V6.5m0 1.4c1-1.8 3.6-1.9 3.6.3V11"
   :head-to-tail "M1.4 8h5.2M4.8 6.1 6.7 8l-1.9 1.9m4.6-1.9h5.2m-1.8-1.9L14.7 8l-1.9 1.9"
   :head-to-head "M1.4 8h5.2M4.8 6.1 6.7 8l-1.9 1.9M14.6 8H9.4m1.8-1.9L9.3 8l1.9 1.9"
   :either "M5.5 5.2a2.5 2.5 0 1 1 4.6 1.5C9.2 8 8 8 8 10m0 2.7v.3"
   :double-dagger "M8 2.5v11M4 5.4h8M4 10.6h8"
   :number-atoms "M2 5l2-2v10M2 13h4M9.5 5c0-2.6 4.5-2.6 4.5 0 0 2.4-4.5 4.3-4.5 8H14"
   :flip-barb "M2 8h12M11 5l3 3m-3 3 3-3M5 5l-2 3 2 3"
   :flip-bend "M2 8l6-4 6 4m-9 2 3 2 3-2"
   :chair-flip "M1.5 6l2.8 3 4.9-1L14 9l-2.8-3-4.9 1ZM6 3h4m-1.5-1.5L10 3 8.5 4.5M10 12.5H6M7.5 11 6 12.5 7.5 14"
   :reaction-arrow "M1.5 8h13m-3-3 3 3-3 3"
   :reverse-arrow "M14.5 8h-13m3-3-3 3 3 3"
   :reaction-steps "M1.5 5h9m-2-2 2 2-2 2m-3 4h9m-2-2 2 2-2 2"
   :follow-molecules "M9.5 5h2a3 3 0 0 1 0 6h-2m-3 0h-2a3 3 0 0 1 0-6h2M5.5 8h5"
   :reverse-fusion "M1.5 5h13m-2.5-2.5 2.5 2.5L12 7.5M14.5 11h-13M4 8.5 1.5 11 4 13.5"
   :rotate-left "M3.1 6.5A5 5 0 1 1 5 12m-2.5-9v3.7h3.7"
   :rotate-right "M12.9 6.5A5 5 0 1 0 11 12m2.5-9v3.7H9.8"
   :overlap "M2.5 5.5h6v7h-6Zm5-2h6v7h-6Z"
   :reactants "M2.8 4.9h3.4L8 8l-1.8 3.1H2.8L1 8ZM9.5 8H15m-2-2 2 2-2 2"
   :products "M1 8h5.5m-2-2 2 2-2 2M9.8 4.9h3.4L15 8l-1.8 3.1H9.8L8 8Z"
   :above-arrow "M2 10.5h12m-2.5-2.5 2.5 2.5-2.5 2.5M5 4h6"
   :below-arrow "M2 5.5h12m-2.5-2.5 2.5 2.5L11.5 8M5 12h6"
   :atom-map "M5.4 5.1a2.1 2.1 0 1 1-4.2 0 2.1 2.1 0 1 1 4.2 0Zm9.4 5.8a2.1 2.1 0 1 1-4.2 0 2.1 2.1 0 1 1 4.2 0ZM5.1 6.2l1.6 1m1.4.9 1.6 1"
   :add-reaction-step "M1.5 9h7m-2.2-2.2L8.5 9l-2.2 2.2M10.5 6h4m-2-2v4"
   :suggest-roles "M7 2c.6 3.4 1.6 4.4 5 5-3.4.6-4.4 1.6-5 5-.6-3.4-1.6-4.4-5-5 3.4-.6 4.4-1.6 5-5Zm5.5 8v4m-2-2h4"
   :suggest-maps "M6 5a2 2 0 1 1-4 0 2 2 0 1 1 4 0Zm8 6a2 2 0 1 1-4 0 2 2 0 1 1 4 0ZM6.5 7l1.1.8m1.3 1 1.1.8M12.5 1.8v4.4m-2.2-2.2h4.4"
   :bond-changes "M1 8h4m1.8-2 2 2-2 2m4.2-4h4m-4 4h4"
   :fit-step "M2 6V2h4m4 0h4v4m0 4v4h-4m-4 0H2v-4m2-2h8m-2-2 2 2-2 2"
   :fit-drawing "M2 6V2h4m4 0h4v4m0 4v4h-4m-4 0H2v-4M5.5 5.5h5v5h-5Z"
   :arrange-reaction "M1.5 12h13M2.5 4.5h3v4h-3Zm4.5 0h3v4H7Zm4.5 0h3v4h-3Z"
   :cancel "m4.5 4.5 7 7m0-7-7 7"
   :trash "M2.5 4h11M6 4V2h4v2M3.5 4l.7 9.5h7.6l.7-9.5m-6 2.5V11m3-4.5V11"
   :apply "m2.7 8.3 3.5 3.5 7.1-7.6"
   :apply-all "m1.5 9 3 3L12 4m-5 8 7.5-8"
   :search "M10.2 10.2 14 14m-1.9-7.2a4.6 4.6 0 1 1-9.2 0 4.6 4.6 0 0 1 9.2 0Z"
   :previous "m10 3.5-4.5 4.5 4.5 4.5"
   :next "m6 3.5 4.5 4.5-4.5 4.5"
   :expand "m4 6 4 4 4-4"
   :formal-plus "M3.5 8h9M8 3.5v9"
   :formal-minus "M3.5 8h9"
   :circle-plus "M5 8h6M8 5v6M14 8a6 6 0 1 1-12 0 6 6 0 1 1 12 0Z"
   :circle-minus "M5 8h6M14 8a6 6 0 1 1-12 0 6 6 0 1 1 12 0Z"
   :overall-plus "M4 2.5H2v11h2m8-11h2v11h-2M5.5 8h5M8 5.5v5"
   :overall-minus "M4 2.5H2v11h2m8-11h2v11h-2M5.5 8h5"})

(defn icon [kind]
  [:svg.tool-icon {:viewBox "0 0 16 16" :aria-hidden true :focusable "false"
                   :fill "none" :stroke "currentColor" :stroke-width 1.25
                   :stroke-linecap "round" :stroke-linejoin "round"}
   (case kind
     :wedge [:path {:d "m2 12 11-9 1.5 3.2Z" :fill "currentColor" :stroke "none"}]
     :ring-fill [:path {:d (outlines :ring) :fill "currentColor" :fill-opacity 0.30}]
     :radical [:circle {:cx 8 :cy 8 :r 2.25 :fill "currentColor" :stroke "none"}]
     :lone-pair [:g {:fill "currentColor" :stroke "none"}
                 [:circle {:cx 5 :cy 8 :r 1.8}] [:circle {:cx 11 :cy 8 :r 1.8}]]
     :more [:g {:fill "currentColor" :stroke "none"}
            [:circle {:cx 3.5 :cy 8 :r 1.15}] [:circle {:cx 8 :cy 8 :r 1.15}] [:circle {:cx 12.5 :cy 8 :r 1.15}]]
     [:path {:d (outlines kind)}])])

(defn element-icon [element]
  (let [symbol (name element)]
    [:svg.tool-icon {:viewBox "0 0 16 16" :aria-hidden true :focusable "false"}
     [:text {:x 8 :y 12 :text-anchor "middle" :font-size (if (= 1 (count symbol)) 11 10)
             :font-weight 650 :fill "currentColor"} symbol]]))

(defn ring-icon [size alternating?]
  (let [corners (mapv (fn [i]
                        (let [angle (- (/ (* i 2 js/Math.PI) size) (if (odd? size) (/ js/Math.PI 2) 0))]
                          [(js/Math.cos angle) (js/Math.sin angle)]))
                      (range size))
        at (fn [radius [x y]] [(+ 8 (* radius x)) (+ 8 (* radius y))])]
    [:svg.tool-icon {:viewBox "0 0 16 16" :aria-hidden true :focusable "false"
                     :fill "none" :stroke "currentColor" :stroke-width 1.25 :stroke-linejoin "round"}
     [:polygon {:points (str/join " " (map #(str/join "," (at 6.25 %)) corners))}]
     (when alternating?
       (for [i (range 0 (dec size) 2)
             :let [[x1 y1] (at 4.35 (corners i)) [x2 y2] (at 4.35 (corners (inc i)))]]
         ^{:key i} [:line {:x1 x1 :y1 y1 :x2 x2 :y2 y2}]))]))
