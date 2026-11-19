(ns molsketch-cljs.tool-icons)

(def ^:private outlines
  {:select "M3 2.5v8.5l2.2-2 1.9 3.6 1.6-.9L7 8.1l3 .1Z"
   :lasso "M6.7 11.4c-2-1.6-5-.5-4.7-3.7.3-2.7 2.9-4.5 5.4-4.5 3.9 0 5.7 1.8 5.4 4.3-.3 2.4-3.9 3.6-6.1 3.9l1.7 2.1"
   :eraser "m2 9.9 6.4-7 5.5 5-4.9 5.4H5.4L2 10.4Zm3-3 5.6 5M8.6 13.3h5.3"
   :bond "M2 12 14 4"
   :double "m2 10 11-7M3 13l11-7"
   :chain "m1.5 10.5 4.4-5 4.2 5 4.4-5"
   :ring "M5 2.8h6l3 5.2-3 5.2H5L2 8Z"
   :five-ring "m8 2 5.7 4.2-2.2 6.8h-7L2.3 6.2Z"
   :benzene "M5 2.8h6l3 5.2-3 5.2H5L2 8ZM6 4.8h4m1.7 3.6-2 3.5m-4.2-.5-2-3.5"
   :arrow "M1.7 8h11.5m-3.5-3.4L13.3 8l-3.6 3.4"
   :curve "M2 11C3 4 9 2 13.2 7m-4.7-1.1 4.7 1.2.2-4.5"
   :text "M3.5 3.6h9M8 3.6v9"})

(defn icon [kind]
  [:svg.tool-icon {:viewBox "0 0 16 16" :aria-hidden true :focusable "false"
                   :fill "none" :stroke "currentColor" :stroke-width 1.25
                   :stroke-linecap "round" :stroke-linejoin "round"}
   (case kind
     :wedge [:path {:d "m2 12 11-9 1.5 3.2Z" :fill "currentColor" :stroke "none"}]
     :ring-fill [:path {:d (outlines :ring) :fill "currentColor" :fill-opacity 0.30}]
     [:path {:d (outlines kind)}])])
