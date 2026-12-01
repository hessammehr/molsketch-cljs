(ns molsketch-cljs.transfer-test
  (:require [cljs.test :refer-macros [deftest is async]]
            [clojure.string :as str]
            [molsketch-cljs.transfer :as transfer]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.editor :as editor]
            [molsketch-cljs.printing :as printing]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.drawio :as drawio]
            [molsketch-cljs.formats.emf :as emf]
            [molsketch-cljs.formats.molfile :as molfile]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.svg :as svg]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.raster-artwork :as raster-artwork]
            [molsketch-cljs.raster-ink :as raster-ink]
            [molsketch-cljs.raster-pixels :as raster-pixels]
            [molsketch-cljs.selection :as selection]
            [molsketch-cljs.reaction-smiles :as reaction-smiles]
            [molsketch-cljs.util :as v]
            [molsketch-cljs.cdxml-test :refer [source]]
            ["fs" :as fs]))

(deftest drawio-image-cells-honour-svg-aspect-and-artwork-mirroring
  (async done
    (let [artwork (subs (svg/data-url "<svg xmlns='http://www.w3.org/2000/svg' width='40' height='24'><rect x='0' y='0' width='20' height='24'/></svg>")
                       (count svg/data-url-prefix))
          read-cell (fn [style]
                      (drawio/read-drawing
                       (str "<mxGraphModel><root><mxCell id='0'/><mxCell id='1' parent='0'/>"
                            "<mxCell id='2' parent='1' vertex='1' style='shape=image;image=data:image/svg+xml," artwork ";" style "'>"
                            "<mxGeometry width='80' height='72' as='geometry'/></mxCell></root></mxGraphModel>")))]
      (-> (js/Promise.all #js [(read-cell "rotation=90;") (read-cell "rotation=90;imageAspect=0;flipH=1;imageFlipH=1;")])
          (.then (fn [[fit stretch]]
                   (doseq [[document major minor] [[fit [15 39] [-3 9]] [stretch [15 -21] [-12 9]]]]
                     (let [item (first (vals (:objects document)))]
                       (is (= [15 9] (:center item)))
                       (is (< (v/distance major (:major item)) 1e-8))
                       (is (< (v/distance minor (:minor item)) 1e-8))
                       (is (str/includes? (get-in item [:artwork :source]) "<rect"))))))
          (.catch #(is false (str %)))
          (.finally done)))))

(deftest drawio-protects-editable-chemistry-from-image-stretching-and-single-flips
  (async done
    (let [document (-> m/blank
                       (assoc :nodes {1 {:pos [0 0]} 2 {:pos [14 0]}})
                       (assoc :bonds {3 {:nodes #{1 2} :ends [1 2] :order 1}}))
          image (subs (svg/data-url (svg/write document)) (count svg/data-url-prefix))
          model (str "<mxGraphModel><root><mxCell id='0'/><mxCell id='1' parent='0'/>"
                     "<mxCell id='2' parent='1' vertex='1' style='shape=image;imageAspect=0;flipH=1;image=data:image/svg+xml," image ";'>"
                     "<mxGeometry width='120' height='80' as='geometry'/></mxCell></root></mxGraphModel>")]
      (-> (drawio/read-drawing model)
          (.then (fn [result]
                   (is (str/includes? (m/import-notice result) "Kept editable chemistry proportional"))
                   (is (str/includes? (m/import-notice result) "Kept the original handedness"))
                   (is (pos? (first (v/displacement (get-in result [:nodes 1 :pos]) (get-in result [:nodes 2 :pos])))))
                   (is (= (:bonds document) (:bonds result)))))
          (.catch #(is false (str %)))
          (.finally done)))))

(deftest drawio-reopens-only-the-visible-reaction-cells
  (async done
    (let [source (fs/readFileSync "test/fixtures/native/drawio-visible-reaction.svg" "utf8")
          diagram (fs/readFileSync "test/fixtures/native/drawio-reaction-layout.drawio" "utf8")
          full-model (.getAttribute (.-documentElement (xml/parse source)) "content")
          mixed (-> source
                    (str/replace #"href=\"#mx-image-[^\"]+\"" "href=\"#missing\"")
                    (str/replace "</svg>" "<rect width='10' height='10' fill='red'/></svg>"))]
      (-> (js/Promise.all #js [(drawio/read-drawing diagram)
                              (transfer/read-text full-model "hidden-layer.drawio")
                              (transfer/read-text (js/encodeURIComponent full-model))
                              (transfer/read-text source "from-drawio.svg")
                              (transfer/read-text (svg/data-url source))
                              (transfer/read-text mixed "mixed.svg")])
          (.then (fn [[expected direct copied-model file clipboard mixed]]
                   (is (str/includes? source "hidden-reaction-cell"))
                   (is (= 34 (count (:bonds expected))))
                   (is (= 34 (count (:bonds direct)) (count (:bonds copied-model))))
                   (is (= expected direct copied-model))
                   (is (= expected file clipboard))
                   (is (= "Recovered SVG cells · Omitted hidden or collapsed diagram items"
                          (m/import-notice direct) (m/import-notice copied-model)))
                   (is (= "Recovered SVG cells" (m/import-notice file)))
                   (is (empty? (:nodes mixed)))
                   (is (str/includes? (m/import-notice mixed) "Open the .drawio file"))
                   (is (str/includes? (svg/write mixed) "fill=\"red\""))))
          (.catch #(is false (str %)))
          (.finally done)))))

(deftest drawio-all-pages-svg-recovers-chemistry-and-artwork-in-page-order
  (async done
    (let [source (fs/readFileSync "test/fixtures/native/drawio-all-pages.svg" "utf8")]
      (-> (js/Promise.all #js [(transfer/read-text source "pages.svg")
                              (transfer/read-text (svg/data-url source))])
          (.then (fn [[file clipboard]]
                   (let [objects (map val (sort-by key (:objects file)))
                         [mechanism thick] (filter #(= :arrow (:kind %)) objects)
                         artwork (filter #(= :svg-artwork (:kind %)) objects)
                         [panel note] (sort-by (comp first :center) artwork)
                         markup (svg/write file)]
                     (is (= file clipboard))
                     (is (str/includes? source "hidden-double"))
                     (is (= 4 (count (:nodes file))))
                     (is (= [1 1 2] (sort (map :order (vals (:bonds file))))))
                     (is (= [:arrow :arrow :svg-artwork :svg-artwork] (mapv :kind objects)))
                     (is (= :O (get-in file (conj (get-in mechanism [:anchors :to :item]) :elem))))
                     (is (= 2 (get-in file (conj (get-in mechanism [:anchors :from :item]) :order))))
                     (is (= -180 (get-in thick [:arc :angle])))
                     (is (< (abs (- 3 (get-in thick [:style :line-width]))) 1e-8))
                     (is (< (abs (- 12 (v/distance (:from thick) (:to thick)))) 1e-8))
                     (is (< (apply max (map (comp first :pos) (vals (:nodes file))))
                            (first (:from thick)) (first (:center note))))
                     (is (= -1 (:layer panel)))
                     (is (str/includes? markup ">Vector notes</text>"))
                     (is (= "Recovered SVG cells · Preserved draw.io artwork" (m/import-notice file))))))
          (.catch #(is false (str %)))
          (.finally done)))))

(deftest drawio-hides-a-cell-and-the-contents-of-hidden-or-collapsed-groups
  (async done
    (let [document (assoc m/blank :nodes {1 {:pos [0 0]} 2 {:pos [14 0]}}
                          :bonds {3 {:nodes #{1 2} :ends [1 2] :order 1}})
          payload (subs (svg/data-url (svg/write document)) (count svg/data-url-prefix))
          image (fn [attrs]
                  [:mxCell (merge {:vertex 1 :style (str "shape=image;image=data:image/svg+xml," payload ";")} attrs)
                   [:mxGeometry {:as "geometry" :width 40 :height 24}]])
          model (fn [visible]
                  (xml/hiccup
                   [:mxGraphModel
                    [:root
                     [:mxCell {:id "0"}]
                     [:mxCell {:id "1" :parent "0"}]
                     [:mxCell {:id "hidden-layer" :parent "0" :visible 0}]
                     [:mxCell {:id "nested" :parent "hidden-layer" :vertex 1 :style "group;"}]
                     [:mxCell {:id "folded" :parent "1" :vertex 1 :collapsed 1 :style "group;"}]
                     [:object {:id "wrapped"} (image {:parent "1" :visible visible})]
                     (image {:id "hidden" :parent "1" :visible "false"})
                     (image {:id "nested-image" :parent "nested"})
                     (image {:id "folded-image" :parent "folded"})]]))]
      (-> (js/Promise.allSettled #js [(drawio/read-drawing (model 1)) (drawio/read-drawing (model 0))])
          (.then (fn [[visible hidden]]
                   (let [result (.-value visible)]
                     (is (= (:bonds document) (:bonds result)))
                     (is (= "Recovered SVG cells · Omitted hidden or collapsed diagram items"
                            (m/import-notice result))))
                   (is (= "This draw.io diagram has no readable visible artwork." (some-> hidden .-reason .-message)))))
          (.catch #(is false (str %)))
          (.finally done)))))

(deftest drawio-imports-native-artwork-without-image-cells
  (async done
    (let [diagram (xml/hiccup
                   [:mxGraphModel [:root
                    [:mxCell {:id "0"}] [:mxCell {:id "1" :parent "0"}]
                    [:mxCell {:id "group" :parent "1" :vertex 1 :style "group;"}
                     [:mxGeometry {:x 40 :y 50 :width 90 :height 60}]]
                    [:mxCell {:id "oval" :parent "group" :vertex 1 :value "Workup"
                              :style "ellipse;fillColor=#DCF0E4;strokeColor=#32845A;rotation=90;"}
                     [:mxGeometry {:x 10 :y 20 :width 60 :height 40}]]
                    [:mxCell {:id "panel" :parent "1" :vertex 1 :value "<b>Formatted</b>"
                              :style "rounded=1;absoluteArcSize=1;arcSize=12;fillColor=#F2E9DC;"}
                     [:mxGeometry {:x 140 :y 50 :width 90 :height 60}]]
                    [:mxCell {:id "routed" :parent "1" :edge 1 :source "oval" :target "panel"
                              :style "edgeStyle=orthogonalEdgeStyle;"}]
                    [:mxCell {:id "hidden" :parent "1" :vertex 1 :visible 0}
                     [:mxGeometry {:width 60 :height 40}]]]])]
      (-> (drawio/read-drawing diagram)
          (.then (fn [result]
                   (let [[oval panel] (map val (sort-by key (:objects result)))
                         markup (svg/write result)]
                     (is (empty? (:nodes result)))
                     (is (and oval panel (= 2 (count (:objects result)))))
                     (is (= [:svg-artwork :svg-artwork] (mapv :kind [oval panel])))
                     (is (< (v/distance (v/displacement (:center oval) (:center panel)) [78.75 -7.5]) 1e-8))
                     (is (< (abs (- (v/distance (:center oval) (:major oval)) 23.25)) 1e-8))
                     (is (str/includes? markup ">Workup</text>"))
                     (is (str/includes? markup "rx=\"6\""))
                     (is (not (str/includes? markup ">Formatted<")))
                     (is (= "Preserved draw.io artwork · Skipped 2 diagram items · Omitted hidden or collapsed diagram items"
                            (m/import-notice result))))))
          (.catch #(is false (str %)))
          (.finally done)))))

(deftest headless-pdf-import-keeps-physical-page-sizes-and-vector-content
  (async done
    (-> (transfer/read-pdf (fs/readFileSync "test/fixtures/transfer/vector-pages.pdf"))
        (.then (fn [document]
                 (let [artwork (map second (sort-by first (:objects document)))
                       sizes (map (fn [{:keys [center major minor]}]
                                    [(* 2 (v/distance center major)) (* 2 (v/distance center minor))])
                                  artwork)
                       source (svg/write document)
                       root (xml/parse source)]
                   (is (= 3 (count sizes)))
                   (is (every? #(< % 1e-9) (map v/distance sizes [[160 100] [72 112] [64 40]])))
                   (is (every? #(= :svg-artwork (:kind %)) artwork))
                   (is (zero? (.-length (.getElementsByTagName root "image"))))
                   (is (= "Rate  A" (.-textContent (.item (.getElementsByTagName root "text") 0))))
                   (is (= (:objects document) (:objects (svg/read source))))
                   (is (empty? (:warnings document))))
                 (done)))
        (.catch (fn [error] (is false (.-message error)) (done))))))

(deftest ring-bond-counts-round-trip-through-native-and-ctfile-formats
  (let [modes [:none :as-drawn :two :three :four-or-more]
        document (assoc m/blank :nodes
                        (into {} (map-indexed (fn [i mode] [(inc i) {:elem :C :pos [(* i 25) 0]
                                                                   :ring-bond-count mode}])) modes))
        counts (fn [drawing] (mapv (comp :ring-bond-count second) (sort-by key (:nodes drawing))))
        codecs [[cdxml/write cdxml/read]
                [chemdraw/write-binary (comp chemdraw/read cdx/read)]
                [molfile/write-v2000 molfile/read] [molfile/write-v3000 molfile/read]
                [svg/write svg/read]]]
    (doseq [[write read] codecs]
      (let [reopened (read (write document))
            changed (-> reopened (assoc-in [:nodes 2 :ring-bond-count] :three)
                        (update-in [:nodes 3] dissoc :ring-bond-count))]
        (is (= modes (counts reopened)))
        (is (empty? (:warnings reopened)))
        (is (= [:none :three nil :three :four-or-more] (counts (read (write changed)))))))
    (is (thrown-with-msg? cljs.core.ExceptionInfo #"retain atom ring-bond queries"
                         (chemistry/check-expanded-graph document :chemical)))
    (let [invalid (molfile/read (str/replace (molfile/write-v3000 document) "RBCNT=-1" "RBCNT=7"))]
      (is (= :ring-bond-count (-> invalid :warnings first :feature)))
      (is (nil? (get-in invalid [:nodes 1 :ring-bond-count]))))))

(deftest plain-svg-places-vector-artwork-with-its-original-size
  (let [source (fs/readFileSync "test/fixtures/transfer/inkscape-stereo-artwork.svg" "utf8")
        fragment (svg/read source)
        state (editor/insert-document (editor/create m/blank) fragment [70 45])
        document (editor/document state)
        rendered (svg/write document)
        [l t r b] (drawing/bounds document)
        root (xml/parse rendered)]
    (is (empty? (:nodes document)))
    (is (empty? (:bonds document)))
    (is (= :svg-artwork (get-in document [:objects 1 :kind])))
    (is (< (abs (- (- r l) 59.588732205810544)) 1e-8))
    (is (< (abs (- (- b t) 46.42156982421875)) 1e-8))
    (is (= [70 45] (v/scale (v/translate [l t] [r b]) 0.5)))
    (is (pos? (.-length (.getElementsByTagName root "line"))))
    (is (= 5 (.-length (.getElementsByTagName root "text"))))
    (is (zero? (.-length (.getElementsByTagName root "image"))))
    (is (= document (svg/read rendered) (native/read (native/write document))))
    (is (empty? (:objects (editor/document (editor/undo state)))))
    (is (= [:shape :rectangle true]
           ((juxt :kind :shape :dashed?) (get-in (cdxml/read (cdxml/write-for-transfer document)) [:objects 1]))))
    (is (empty? (:warnings (emf/export document))))
    (is (some #(str/includes? % "dashed frames") (cdxml/export-warnings document)))))

(deftest svg-styles-remain-local-and-use-the-cascade
  (let [source (str "<svg xmlns='http://www.w3.org/2000/svg' width='40' height='20'>"
                    "<style>@import url(https://example.invalid/remote.css);"
                    "@media all { .mark { stroke:#f00 !important } }"
                    "g > .mark { fill:#355cab !important; stroke:#21773f }"
                    "[class=mark] { opacity:0 }"
                    ".mark { stroke:url(https://example.invalid/external.svg); }"
                    "</style>"
                    "<g><rect class='mark' width='12' height='12' fill='#fff'"
                    " style='fill:#e54438;fill:#a86b00 !important;fill:#000'/>"
                    "<rect class='mark' x='20' width='12' height='12' fill='#fff'/></g></svg>")
        document (svg/read source)
        stored (get-in document [:objects 1 :artwork :source])
        xml (xml/parse stored)
        rects (.getElementsByTagName xml "rect")
        fill (fn [index] (.getAttribute (.item rects index) "fill"))]
    (is (= ["#a86b00" "#355cab"] (mapv fill [0 1])))
    (is (= "#21773f" (.getAttribute (.item rects 0) "stroke")))
    (is (every? #(not (str/includes? stored %)) ["example.invalid" "<style" "class=" "opacity="]))
    (is (= :svg-import (get-in document [:warnings 0 :kind])))
    (is (= document (svg/read (svg/write document)) (native/read (native/write document))))))

(deftest svg-component-transfer-only-keeps-static-channel-functions
  (let [import (fn [channels]
                 (svg/read (str "<svg xmlns='http://www.w3.org/2000/svg' width='50' height='30'>"
                                "<defs><filter id='tone'><feComponentTransfer>" channels
                                "</feComponentTransfer></filter></defs>"
                                "<path d='M2 2H38V20H2Z' filter='url(#tone)'/></svg>")))
        valid (import (str "<feFuncR type='table' tableValues='0 .2 .7 1'/>"
                           "<feFuncG type='discrete' tableValues='0,.55,1'/>"
                           "<feFuncB type='gamma' amplitude='0.8' exponent='2' offset='1e-2'/>"
                           "<feFuncA type='linear' slope='0.6' intercept='.1'/>"))
        stored (get-in valid [:objects 1 :artwork :source])]
    (is (empty? (:warnings valid)))
    (is (every? #(str/includes? stored %) ["tableValues" "exponent" "offset=\"1e-2\"" "intercept"]))
    (is (= valid (svg/read (svg/write valid)) (native/read (native/write valid))))
    (doseq [invalid ["<feFuncA type='linear' slope='1e999'/>"
                     "<feFuncR type='gamma' offset='99%'/>"
                     "<feFuncB type='table' tableValues='0 Infinity'/>"
                     "<feFuncG href='https://example.invalid/remote.svg'/>"
                     "<feFuncG><feFlood/></feFuncG>"]]
      (let [document (import invalid)]
        (is (= :svg-import (get-in document [:warnings 0 :kind])))
        (is (not (str/includes? (svg/write document) "<feComponentTransfer")))))))

(deftest svg-font-shorthand-obeys-longhand-order-and-priority
  (let [source (str "<svg xmlns='http://www.w3.org/2000/svg' width='50' height='20'>"
                    "<style>.label {font-weight:900; font: italic 600 small-caps 12px Arial;}"
                    ".label {font-size:14px;} .important {font: normal 8pt Helvetica !important;}</style>"
                    "<text class='label' style='font-weight:400;'>A</text>"
                    "<text class='label important' style='font-size:9pt;'>B</text>"
                    "<text style='font: italic oblique 12px Arial;'>C</text></svg>")
        document (svg/read source)
        texts (.getElementsByTagName (xml/parse (svg/write document)) "text")
        parent (.-parentNode (.-parentNode (.item texts 2)))
        style (fn [index]
                (mapv #(.getAttribute (.item texts index) %)
                      ["font-style" "font-variant" "font-weight" "font-size" "font-family"]))]
    (is (= ["italic" "small-caps" "400" "14px" "Arial"] (style 0)))
    (is (= ["normal" "normal" "normal" "8pt" "Helvetica"] (style 1)))
    (is (= [nil nil nil nil nil] (style 2)))
    (is (= "Arial, sans-serif" (.getAttribute parent "font-family")))
    (is (= "16" (.getAttribute parent "font-size")))
    (is (= :svg-import (get-in document [:warnings 0 :kind])))))

(deftest raster-artwork-retains-its-bytes-and-native-formats-show-a-placeholder
  (doseq [[file mime] [["transparent-artwork.png" "image/png"]
                       ["placed-artwork.jpg" "image/jpeg"]
                       ["transparent-artwork.gif" "image/gif"]
                       ["transparent-artwork.webp" "image/webp"]]]
    (let [bytes (fs/readFileSync (str "test/fixtures/transfer/" file))
          object (raster-artwork/from-bytes bytes)
          asset (:artwork object)
          document (assoc m/blank :objects {1 object})
          rendered (svg/write document)
          xml (xml/parse rendered)
          img (.item (.getElementsByTagName xml "image") 0)]
      (is (= {:mime mime :pixels [64 41]} (dissoc asset :base64)))
      (is (= (.toString bytes "base64") (:base64 asset)))
      (is (= [0 0 48 30.75] (drawing/bounds document)))
      (is (= object (raster-artwork/from-data-url (.getAttribute img "xlink:href"))))
      (is (= document (svg/read rendered) (native/read (native/write document))))
      (doseq [restored [(cdxml/read (cdxml/write-for-transfer document))
                        (chemdraw/read (cdx/read (chemdraw/write-binary document)))]]
        (is (= [[:shape :rectangle true]]
               (mapv (juxt :kind :shape :dashed?) (vals (:objects restored)))))
        (is (empty? (:nodes restored))))
      (is (thrown-with-msg? js/Error #"does not match"
            (raster-artwork/from-data-url
             (str "data:" (if (= mime "image/png") "image/jpeg" "image/png") ";base64," (:base64 asset)))))
      (is (thrown? js/Error (native/read (native/write (assoc-in document [:objects 1 :artwork :pixels] [1 1]))))))))

(deftest raster-ink-keeps-transparent-regions-clear-after-decoding-and-rotation
  (async done
    (let [check (fn [extension]
                  (let [bytes (fs/readFileSync (str "test/fixtures/transfer/transparent-artwork." extension))
                        image (raster-artwork/from-bytes bytes)
                        document (assoc m/blank :objects {1 image})
                        clear [0.375 0.375]
                        paint [4.125 4.125]
                        marks [{:box [0.3 0.3 0.45 0.45]}]
                        exposed? (fn [doc]
                                   ((selection/sweep-visibility doc [0.25 0.375] [0.5 0.375]) [:bonds 2] [0 1]))]
                    ;; Read both caches while the renderer only has the image frame.
                    (is (= #{1} (drawing/foreground-artwork-contact document marks)))
                    (is (not (exposed? document)))
                    (-> (raster-ink/prepare-document! document)
                        (.then (fn [_]
                                 (let [turn #(v/transform-with-origin (fn [p] (v/rotate-degrees p 35)) % (:center image))
                                       rotated (update-in document [:objects 1] m/transform-object turn)]
                                   (is (empty? (drawing/foreground-artwork-contact document marks)))
                                   (is (exposed? document))
                                   (is (= #{[:objects 1]} (selection/rectangle document [2 2] [46 29.5])))
                                   (is (= [0 1] (selection/object-hit rotated (turn paint) 0.1)))
                                   (is (= [0.1 nil] (selection/object-hit rotated (turn clear) 0.1)))))))))]
      (-> (js/Promise.all (into-array (map check ["png" "webp"])))
          (.then (fn [_] (done)))
          (.catch (fn [error] (is false (.-message error)) (done)))))))

(deftest plain-svg-retains-a-safe-embedded-image-alongside-vector-paths
  (let [asset (:artwork (raster-artwork/from-bytes (fs/readFileSync "test/fixtures/transfer/transparent-artwork.png")))
        url (raster-artwork/data-url asset)
        source (str "<svg xmlns='http://www.w3.org/2000/svg' width='64' height='41'>"
                    "<image width='64' height='41' href='" url "'/>"
                    "<path d='M 0 20 L 64 20' stroke='blue'/>"
                    "<image width='4' height='5' href='https://example.invalid/external.png'/></svg>")
        document (svg/read source)
        rendered (svg/write (native/read (native/write document)))
        tree (xml/parse rendered)]
    (is (= 1 (.-length (.getElementsByTagName tree "image"))))
    (is (= url (.getAttribute (.item (.getElementsByTagName tree "image") 0) "xlink:href")))
    (is (= 1 (.-length (.getElementsByTagName tree "path"))))
    (is (not (str/includes? rendered "example.invalid")))
    (is (= :svg-import (get-in document [:warnings 0 :kind])))))

(deftest portable-svg-resolves-inherited-alpha-at-the-painted-element
  (let [document (svg/read (fs/readFileSync "test/fixtures/transfer/inherited-svg-paint.svg" "utf8"))
        output (svg/write document)
        root (xml/element-tree (.-documentElement (xml/parse output)))
        nodes (filter map? (tree-seq map? :children root))
        attrs (fn [tag property value]
                (some #(when (and (= tag (:name %)) (= value (get-in % [:attrs property]))) (:attrs %)) nodes))
        blue (get (attrs "rect" "x" "95") "fill")
        solid (some #(when (= blue (str "url(#" (get-in % [:attrs "id"]) ")")) %) nodes)
        fade (some #(when (and (= "linearGradient" (:name %))
                                (= "#0066cc80" (get-in % [:attrs "color"]))) %) nodes)
        fade-start (:attrs (first (filter map? (:children fade))))
        swatch (some-> (attrs "use" "x" "169") (get "href") (subs 1))
        alpha 0.5]
    (is (= document (svg/read output)))
    (is (= "none" (get (attrs "rect" "x" "5") "fill")))
    (is (= "#dd4433" (get (attrs "rect" "x" "50") "fill")))
    (is (= ["#0066cc" "#0066cc"] (mapv #(get-in % [:attrs "stop-color"]) (:children solid))))
    (is (= [alpha alpha] (mapv #(js/Number (get-in % [:attrs "stop-opacity"])) (:children solid))))
    (is (= blue (get (attrs "path" "stroke-width" "7") "stroke")))
    (is (= ".5" (get (attrs "path" "stroke-width" "7") "stroke-opacity")))
    (is (= "#117733" (get (attrs "rect" "x" "140") "color")))
    (is (nil? (get (attrs "rect" "x" "140") "fill")))
    (is (= "none" (get (attrs "text" "x" "7") "fill")))
    (is (= "currentColor" (get (attrs "tspan" "color" "#117733") "fill")))
    (is (= "#0066cc" (get fade-start "stop-color")))
    (is (= (* 0.5 alpha) (js/Number (get fade-start "stop-opacity"))))
    (is (= "currentColor" (get (attrs "rect" "id" swatch) "fill")))
    (is (not-any? #(= "image" (:name %)) nodes))))

(deftest portable-svg-keeps-colours-local-to-reused-symbols
  (let [document (svg/read (fs/readFileSync "test/fixtures/transfer/reused-svg-paint.svg" "utf8"))
        output (svg/write document)
        root (xml/element-tree (.-documentElement (xml/parse output)))
        nodes (filter map? (tree-seq map? :children root))
        ids (keep #(get-in % [:attrs "id"]) nodes)
        id-index (into {} (keep (fn [node] (when-let [id (get-in node [:attrs "id"])] [id node]))) nodes)
        target (fn [node] (some-> (or (get-in node [:attrs "href"]) (get-in node [:attrs "xlink:href"]))
                                 (subs 1) id-index))
        placement (fn [x] (some #(when (and (= "use" (:name %)) (= x (get-in % [:attrs "x"]))) %) nodes))
        resolve-tile (fn [placement]
                       (let [symbol (target placement)
                             reference (some #(when (= "use" (:name %)) %) (filter map? (:children symbol)))]
                         (target reference)))
        blue (placement "4")
        faded-blue (placement "47")
        stroke-and-fill (fn [placement]
                          (let [rectangles (filter #(= "rect" (:name %)) (:children (resolve-tile placement)))]
                            [(get-in (first rectangles) [:attrs "fill"])
                             (get-in (second rectangles) [:attrs "stroke"])]))
        [fill stroke] (stroke-and-fill blue)
        [orange] (stroke-and-fill (placement "90"))
        original (target (placement "133"))
        visible (some (fn [node]
                        (when (= "rgba(148,43,99,.5)" (get-in node [:attrs "color"]))
                          (first (filter #(= "rect" (:name %)) (:children node)))))
                      nodes)
        uses (filter #(= "use" (:name %)) nodes)]
    (is (= document (svg/read output)))
    (is (= (count ids) (count (set ids))))
    (is (= (target blue) (target faded-blue)))
    (is (= ".5" (get-in faded-blue [:attrs "opacity"])))
    (is (= 3 (count (set [original (target blue) (target (placement "90"))]))))
    (is (= "xMidYMid meet" (get-in (target blue) [:attrs "preserveAspectRatio"])))
    (is (= fill stroke))
    (is (str/starts-with? fill "url(#"))
    (is (str/starts-with? orange "url(#"))
    (is (not= fill orange))
    (is (= ["none" "none"] (stroke-and-fill (placement "176"))))
    (is (= "currentColor" (get-in (resolve-tile (placement "133")) [:attrs "fill"])))
    (is (str/starts-with? (get-in visible [:attrs "fill"]) "url(#"))
    (is (= "currentColor" (get-in (target (placement "43")) [:attrs "fill"])))
    (is (str/starts-with? (get-in (target (placement "96")) [:attrs "fill"]) "url(#"))
    (is (every? target uses))
    (is (every? #(get-in % [:attrs "xlink:href"]) uses))
    (is (not-any? #(= "image" (:name %)) nodes))))

(deftest portable-svg-keeps-image-clips-in-their-own-coordinate-system
  (let [fixture (fs/readFileSync "test/fixtures/transfer/clipped-raster-artwork.svg" "utf8")
        source (-> fixture
                   (str/replace-first "<image x=" "<image id='clipped-photo' transform='rotate(8 32 31)' x=")
                   (str/replace "</svg>" "<use href='#clipped-photo' x='50'/></svg>"))
        document (svg/read source)
        output (svg/write document)
        parsed (xml/parse output)
        images (.getElementsByTagName parsed "image")
        clipped (.item images 0)
        scope (.-parentNode clipped)
        reused (.item (.getElementsByTagName parsed "use") 0)
        clip-id (.getAttribute (.item (.getElementsByTagName parsed "clipPath") 0) "id")]
    (is (= 2 (.-length images)))
    (is (= "g" (.-tagName scope)))
    (is (= (str "url(#" clip-id ")") (.getAttribute scope "clip-path")))
    (is (= "rotate(8 32 31)" (.getAttribute scope "transform")))
    (is (= (str "#" (.getAttribute scope "id")) (.getAttribute reused "href")))
    (is (not-any? #(.hasAttribute clipped %) ["id" "transform" "clip-path"]))
    (is (= ["11" "9" "42" "44" "xMidYMid slice" ".7"]
           (mapv #(.getAttribute clipped %) ["x" "y" "width" "height" "preserveAspectRatio" "opacity"])))
    (is (= 1 (.-length (.getElementsByTagName parsed "path"))))
    (is (= document (svg/read output)))))

(deftest portable-svg-keeps-alpha-mask-resources-independent-of-visible-paint
  (let [document (svg/read (fs/readFileSync "test/fixtures/transfer/portable-alpha-masks.svg" "utf8"))
        output (svg/write document)
        root (xml/element-tree (.-documentElement (xml/parse output)))
        nodes (filter map? (tree-seq map? :children root))
        ids (keep #(get-in % [:attrs "id"]) nodes)
        links (mapcat #(map second (re-seq #"(?:url\()?#([^\s()\"]+)" %))
                      (keep (fn [[key value]]
                              (when (or (#{"href" "xlink:href"} key) (str/starts-with? value "url(")) value))
                            (mapcat :attrs nodes)))
        extent (fn [coordinates]
                 (some #(and (= "clipPath" (:name %))
                             (= coordinates (get-in % [:children 0 :attrs]))) nodes))]
    (is (= document (svg/read output)))
    (is (= (count ids) (count (set ids))))
    (is (every? (set ids) links))
    (is (not-any? #(= "filter" (:name %)) nodes))
    (is (extent {"x" "0.16" "y" "0.14" "width" "0.68" "height" "0.71"}))
    (is (extent {"x" "0.22" "y" "0.19" "width" "0.58" "height" "0.62"}))
    (is (some #(= {"offset" "0" "stop-color" "#ffffff" "stop-opacity" ".15"} (:attrs %)) nodes))
    (is (some #(= "#c27b43" (get-in % [:attrs "stop-color"])) nodes))))

(deftest portable-svg-whitens-only-the-image-used-as-an-alpha-mask
  (let [asset (:artwork (raster-artwork/from-bytes (fs/readFileSync "test/fixtures/transfer/transparent-artwork.png")))
        url (raster-artwork/data-url asset)
        source (str "<svg xmlns='http://www.w3.org/2000/svg' width='120' height='40'><defs>"
                    "<mask id='photo' mask-type='alpha' maskUnits='userSpaceOnUse' x='0' y='0' width='40' height='40'>"
                    "<image width='40' height='40' href='" url "'/></mask></defs>"
                    "<rect width='40' height='40' fill='#233554' mask='url(#photo)'/>"
                    "<image x='60' width='40' height='40' href='" url "'/></svg>")
        document (svg/read source)
        output (svg/write document)
        tree (xml/parse output)
        images (.getElementsByTagName tree "image")
        filters (.getElementsByTagName tree "filter")
        generated (.item images 0)
        visible (.item images 2)]
    (is (= document (svg/read output)))
    (is (= 1 (.-length filters)))
    (is (= 3 (.-length images)))
    (is (= "url(#molsketch-mask-image-white)" (.getAttribute generated "filter")))
    (is (not (.hasAttribute visible "filter")))
    (is (= url (.getAttribute generated "xlink:href") (.getAttribute visible "xlink:href")))))

(deftest portable-svg-projects-linear-gradient-level-lines-and-retains-hard-stops
  (let [source (str "<svg xmlns='http://www.w3.org/2000/svg' width='200' height='90' viewBox='0 0 200 90'>"
                    "<defs><linearGradient id='ramp' gradientTransform='matrix(1 0 1 1 0 0)'>"
                    "<stop offset='0' stop-color='#000000' stop-opacity='.15'/>"
                    "<stop offset='.4' stop-color='#ff8000'/><stop offset='.4' stop-color='#205080'/>"
                    "<stop offset='1' stop-color='#205080'/></linearGradient>"
                    "<linearGradient id='light' href='#ramp' color-interpolation='linearRGB'/>"
                    "<rect id='relative' width='50%' height='20' fill='url(#ramp)'/></defs>"
                    "<g fill='url(#ramp)'><path d='M16 32H96V72H16Z'/>"
                    "<ellipse cx='146' cy='52' rx='30' ry='20' fill='none' stroke='url(#ramp)'/></g>"
                    "<svg viewBox='0 0 40 20'><use href='#relative'/></svg></svg>")
        document (svg/read source)
        output (svg/write document)
        tree (xml/element-tree (.-documentElement (xml/parse output)))
        nodes (filter map? (tree-seq map? :children tree))
        generated (filter #(str/starts-with? (get-in % [:attrs "id"] "") "molsketch-gradient-") nodes)
        path (first (filter #(= "path" (:name %)) nodes))
        ellipse (first (filter #(= "ellipse" (:name %)) nodes))
        rect (first (filter #(= "rect" (:name %)) nodes))
        [outline stroke] generated
        authored (drop 2 (filter #(= "linearGradient" (:name %)) nodes))
        first-intermediate (fn [gradient] (get-in (second (:children gradient)) [:attrs "stop-color"]))
        axis (fn [node] (mapv #(js/Number (get-in node [:attrs %])) ["x1" "y1" "x2" "y2"]))
        stops (filter #(= "stop" (:name %)) (:children outline))]
    (is (= document (svg/read output)))
    (is (= 2 (count generated)))
    (is (every? #(< % 1e-8) (map #(abs (- %1 %2)) (axis outline) [16 32 32 0])))
    (is (every? #(< % 1e-8) (map #(abs (- %1 %2)) (axis stroke) [116 32 134.46153846 4.30769231])))
    (is (= "url(#molsketch-gradient-0)" (get-in path [:attrs "fill"])))
    (is (= "url(#molsketch-gradient-1)" (get-in ellipse [:attrs "stroke"])))
    (is (str/starts-with? (get-in rect [:attrs "fill"]) "url(#svg-artwork"))
    (is (= ["#110900" "#492000"] (mapv first-intermediate authored)))
    (is (every? #(= "userSpaceOnUse" (get-in % [:attrs "gradientUnits"])) generated))
    (is (every? #(nil? (get-in % [:attrs "gradientTransform"])) generated))
    (is (< 4 (count stops)))
    (is (= ["#ff8000" "#205080"] (mapv #(get-in % [:attrs "stop-color"])
                                     (filter #(= "0.4" (get-in % [:attrs "offset"])) stops))))))

(deftest portable-svg-encodes-literal-alpha-without-changing-the-source
  (let [source (fs/readFileSync "test/fixtures/transfer/transparent-vector-artwork.svg" "utf8")
        document (svg/read source)
        output (svg/write document)
        parsed (xml/parse output)
        gradients (.getElementsByTagName parsed "linearGradient")
        stops (.getElementsByTagName parsed "stop")
        rects (.getElementsByTagName parsed "rect")
        groups (.getElementsByTagName parsed "g")
        attribute (fn [nodes index key] (.getAttribute (.item nodes index) key))
        authored-stops (filter #(#{0 0.5 1} (js/Number (attribute stops % "offset"))) (range (.-length stops)))
        paint-ref (str "url(#" (attribute gradients 0 "id") ")")]
    (is (empty? (:warnings document)))
    (is (= 2 (.-length gradients)))
    (is (= "userSpaceOnUse" (attribute gradients 0 "gradientUnits")))
    (is (= ["#ff0000" "#ff0000" "#000000" "#ff0000" "#ff8800"]
           (mapv #(attribute stops % "stop-color") authored-stops)))
    (is (= ["0.4" "0.4" "0" "0.2" "1"]
           (mapv #(attribute stops % "stop-opacity") authored-stops)))
    (is (= ["none" "none" "none"] (mapv #(attribute rects % "fill") [1 2 3])))
    (is (= "none" (attribute rects 4 "stroke")))
    (is (= "0.5" (attribute rects 5 "fill-opacity")))
    (is (= "#21773f" (attribute rects 6 "fill")))
    (is (= paint-ref (attribute groups 2 "fill") (attribute groups 3 "stroke")))
    (is (= 2 (.-length (.getElementsByTagName parsed "use"))))
    (is (= document (svg/read output)))))

(deftest portable-svg-writes-percentage-opacity-as-fractions
  (let [source (str "<svg xmlns='http://www.w3.org/2000/svg' width='50' height='40'>"
                    "<defs><linearGradient id='tone'><stop stop-color='#777' stop-opacity='35%'/></linearGradient></defs>"
                    "<circle cx='15' cy='20' r='10' opacity=' 60% ' fill='url(#tone)'"
                    " fill-opacity='45%' stroke='#000' stroke-opacity='25%'/></svg>")
        document (svg/read source)
        output (svg/write document)
        parsed (xml/parse output)
        circle (.item (.getElementsByTagName parsed "circle") 0)
        stop (.item (.getElementsByTagName parsed "stop") 0)]
    (is (= ["0.6" "0.45" "0.25"]
           (mapv #(.getAttribute circle %) ["opacity" "fill-opacity" "stroke-opacity"])))
    (is (= "0.35" (.getAttribute stop "stop-opacity")))
    (is (= document (svg/read output)))))

(deftest portable-svg-converts-only-visible-webp-payloads
  (async done
    (let [webp (raster-artwork/from-bytes (fs/readFileSync "test/fixtures/transfer/transparent-artwork.webp"))
          jpeg (raster-artwork/from-bytes (fs/readFileSync "test/fixtures/transfer/placed-artwork.jpg"))
          source (raster-artwork/data-url (:artwork webp))
          nested (svg/read (str "<svg xmlns='http://www.w3.org/2000/svg' width='64' height='41'>"
                                "<g transform='translate(2 3)'><image width='60' height='38' href='" source "'/></g>"
                                "<path d='M0 0 L60 40' stroke='black'/></svg>"))
          document (assoc m/blank :objects {1 webp 2 jpeg 3 (get-in nested [:objects 1])})]
      (-> (svg/export-drawing document)
          (.then (fn [{exported :source :keys [warnings]}]
                   (let [xml (xml/parse exported)
                         images (array-seq (js/Array.from (.getElementsByTagName xml "image")))
                         urls (mapv #(.getAttribute % "xlink:href") images)
                         pngs (filter #(str/starts-with? % "data:image/png;base64,") urls)]
                     (is (empty? warnings))
                     (is (= 3 (count urls)))
                     (is (= 2 (count pngs)))
                     (is (apply = pngs) "The same source is reused in a top-level and nested image")
                     (is (some #{(raster-artwork/data-url (:artwork jpeg))} urls))
                     (is (= 1 (.-length (.getElementsByTagName xml "path"))))
                     (is (= "translate(2 3)" (.getAttribute (.-parentNode (last images)) "transform")))
                     (is (= document (svg/read exported)) "The editable metadata keeps the original image source")
                     (is (= [64 41] (:pixels (raster-artwork/read-data-url (first pngs)))))
                     (js/Promise.all #js [(raster-pixels/rgba source identity)
                                          (raster-pixels/rgba (first pngs) identity)]))))
          (.then (fn [[original png]]
                   (let [alpha #(take-nth 4 (drop 3 (array-seq (:rgba %))))]
                     (is (= (vec (alpha original)) (vec (alpha png))))
                     (is (some #(< 0 % 255) (alpha png))))
                   (done)))
          (.catch (fn [error] (is false (ex-message error)) (done)))))))

(deftest undecodable-webp-survives-in-the-editable-svg-with-a-notice
  (async done
    (let [bytes (fs/readFileSync "test/fixtures/transfer/transparent-artwork.webp")
          damaged (raster-artwork/from-bytes (.subarray bytes 0 30))
          document (assoc m/blank :objects {1 damaged})]
      (-> (svg/export-drawing document)
          (.then (fn [{:keys [source warnings]}]
                   (is (some #(str/includes? % "could not be converted to PNG") warnings))
                   (is (= (svg/write document) source))
                   (is (= document (svg/read source)))
                   (done)))
          (.catch (fn [error] (is false (ex-message error)) (done)))))))

(deftest imported-svg-only-renders-static-content-and-scopes-local-references
  (let [source (str "<svg xmlns='http://www.w3.org/2000/svg' xmlns:xlink='http://www.w3.org/1999/xlink' "
                    "width='120' height='64' viewBox='0 0 120 64' onload='alert(1)'>"
                    "<defs><linearGradient id='paint'><stop offset='0' stop-color='#449988'/></linearGradient>"
                    "<path id='outline' d='M 0 0 L 20 10 Z'/></defs>"
                    "<use xlink:href='#outline' style='fill:url(#paint);stroke:#332211'/>"
                    "<rect width='100' height='60' fill='url(https://example.invalid/paint.svg)'/>"
                    "<script>bad()</script><foreignObject><div>untrusted</div></foreignObject>"
                    "<use href='https://example.invalid/file.svg#x'/></svg>")
        fragment (svg/read source)
        document (chemistry/combine-records [fragment fragment])
        rendered (svg/write document)
        xml (xml/parse rendered)
        uses (array-seq (js/Array.from (.getElementsByTagName xml "use")))
        references (keep #(.getAttribute % "xlink:href") uses)
        nonempty-refs (remove str/blank? references)]
    (is (every? #(= :svg-artwork (:kind %)) (vals (:objects document))))
    (is (= 2 (count (set nonempty-refs))))
    (is (every? #(some? (.getElementById xml (subs % 1))) nonempty-refs))
    (is (= 0 (.-length (.getElementsByTagName xml "foreignObject"))))
    (is (= 0 (.-length (.getElementsByTagName xml "script"))))
    (is (not (str/includes? rendered "example.invalid")))
    (is (not (str/includes? rendered "onload")))
    (is (every? #(= :svg-import (:kind %)) (:warnings document)))
    (is (> (nth (drawing/bounds document) 2) 180))))

(deftest inserted-smiles-retains-live-drawing-defaults
  (async done
    (let [style (assoc m/default-style :bond-length 24 :line-width 1.25 :bond-spacing-abs 3)
          base (assoc m/blank :style style)]
      (-> (js/Promise.all #js [(transfer/read-text "C=C" nil style)
                               (transfer/read-text "C=C\nCC" "two.smi")])
          (.then (fn [results]
                   (let [fragment (aget results 0)
                         opened (aget results 1)
                         state (editor/insert-document (editor/create base) fragment [90 80])
                         before (editor/document state)
                         id (first (keys (:bonds before)))
                         edited (-> state editor/begin-style-edit
                                    (editor/preview-style-dimension :line-width "0.75")
                                    (editor/preview-style-dimension :spacing "10%")
                                    editor/apply-style-edit)
                         after (editor/document edited)
                         spacing #(drawing/bond-separation % (get-in % [:bonds id]))]
                     (is (= style (:style before)))
                     (is (< (abs (- 24 (m/median-bond-length before))) 1e-8))
                     (is (= 3 (spacing before)))
                     (is (nil? (get-in after [:bonds id :style])))
                     (is (= 0.75 (:line-width (drawing/style after (get-in after [:bonds id])))))
                     (is (< (abs (- 2.4 (spacing after))) 1e-8))
                     (is (= before (editor/document (editor/undo edited))))
                     (is (= 2 (count (m/components opened))))
                     (is (every? (comp nil? :style) (vals (:bonds opened))))
                     (is (nil? (m/import-style-mode opened)))
                     (chemistry/write-smiles after))))
          (.then (fn [smiles] (is (= "C=C" smiles)) (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest mixed-file-placement-keeps-native-style-and-generated-inheritance
  (async done
    (let [style (assoc m/default-style :bond-length 24 :line-width 1.25)
          base (assoc m/blank :style style)
          file (fn [name text] #js {:name name :text (fn [] (js/Promise.resolve text))})
          input (str/replace source "BondLength='30'" "BondLength='30' LineWidth='1.75'")]
      (-> (js/Promise.all #js [(transfer/read-file (file "drawing.cdxml" input) style)
                               (transfer/read-file (file "structures.smi" "CC\nC=C") style)])
          (.then (fn [fragments]
                   (doseq [sources [(vec fragments) (vec (reverse (vec fragments)))]]
                     (let [combined (chemistry/combine-records sources)
                           [inserted] (m/append-document base combined [100 100])
                           edited (assoc-in inserted [:style :line-width] 0.75)
                           saved (native/read (native/write edited))]
                       (is (= style (:style inserted)))
                       (doseq [result [edited saved (cdxml/read (cdxml/write edited))
                                       (-> edited chemdraw/write cdx/write cdx/read chemdraw/read)]]
                         (let [widths (fn [document]
                                        (sort (map #(:line-width (drawing/style document %)) (vals (:bonds document)))))]
                           (is (= [0.75 0.75 1.75] (widths result)))
                           (is (= [0.5 0.5 1.75] (widths (assoc-in result [:style :line-width] 0.5))))))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest cdxml-file-and-text-share-the-import-path
  (async done
    (-> (transfer/read-text source)
        (.then (fn [document]
                 (is (= source (cdxml/write document)) "Text detection keeps trailing whitespace")
                 (transfer/read-file #js {:name "drawing.CDXML" :text (fn [] (js/Promise.resolve source))})))
        (.then (fn [document]
                 (is (= 2 (count (:nodes document))))
                 (is (= source (cdxml/write document)))
                 (done)))
        (.catch (fn [error] (is false (str error)) (done))))))

(deftest chemdraw-clipboard-paste-keeps-styled-route-and-mapped-chemistry
  (async done
    (let [read-clipboard #(transfer/read-text (fs/readFileSync % "utf8"))
          sources [(read-clipboard "test/fixtures/transfer/clipboard-route.cdxml")
                   (read-clipboard "test/fixtures/native/clipboard-route.cdxml")]
          assignments (fn [document]
                        (mapv #(select-keys % [:reactants :products :above :below :atom-map])
                              (mapcat val (:schemes document))))
          styled-captions (fn [document]
                            (into {} (for [[id object] (:objects document) :when (= :text (:kind object))]
                                       [id (mapv #(select-keys % [:text :size :face :font :color]) (:runs object))])))]
      (-> (js/Promise.all (into-array sources))
          (.then
           (fn [[authored pasted]]
             (is (= 33 (count (:nodes authored)) (count (:nodes pasted))))
             (is (= 33 (count (:bonds authored)) (count (:bonds pasted))))
             (is (= 5 (count (assignments authored))))
             (is (= (assignments authored) (assignments pasted)))
             (is (= [[29 40]] (vec (mapcat :atom-map (assignments pasted)))))
             (is (= (styled-captions authored) (styled-captions pasted)))
             (doseq [[id node] (:nodes authored)]
               (is (< (v/distance (:pos node) (get-in pasted [:nodes id :pos])) 0.006)))
             (let [accent (drawing/style pasted (get-in pasted [:bonds 7]))
                   plain (drawing/style pasted (get-in pasted [:bonds 8]))]
               (is (= "#0a805e" (:color accent)))
               (is (< (abs (- 1.7 (:line-width accent))) 0.0001))
               (is (< (abs (- 1.45 (:line-width plain))) 0.0001)))
             (js/Promise.all #js [(reaction-smiles/write authored) (reaction-smiles/write pasted)])))
          (.then (fn [[authored pasted]]
                   (is (= authored pasted))
                   (is (= 5 (count (str/split-lines pasted))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest svg-clipboard-url-retains-editable-data-and-unicode
  (async done
    (let [document (assoc-in (cdxml/read source) [:objects 99]
                             {:kind :text :pos [40 20] :text "ΔG° & λ — 𝛼"})
          text (svg/write document)
          clipboard-text [(svg/data-url text)
                          (str "data:image/svg+xml;charset=utf-8," (js/encodeURIComponent text))
                          (str "DATA:IMAGE/SVG+XML;CHARSET=utf-8;BASE64," (subs (svg/data-url text) (count svg/data-url-prefix)))]]
      (is (every? svg/data-url? clipboard-text))
      (-> (js/Promise.all (into-array (map #(transfer/read-text (str " " % "\n")) clipboard-text)))
          (.then (fn [restored]
                   (doseq [copy (array-seq restored)]
                     (is (= document copy))
                     (is (= text (svg/write copy))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest structured-clipboard-chemistry-takes-precedence-over-an-svg-preview
  (async done
    (let [preview "<svg xmlns='http://www.w3.org/2000/svg' width='25' height='25'><rect width='20' height='20'/></svg>"
          style (:style m/blank)
          paste (fn [plain]
                  (transfer/read-data #js {:files #js [] :items #js []
                                            :getData (fn [type]
                                                       (case type
                                                         "text/plain" plain
                                                         "image/svg+xml" preview
                                                         ""))} style true))
          fixtures ["native/isotope-ammonium.mol" "transfer/enhanced-stereo.sdf" "transfer/mapped-rxn-step.rxn"]
          pairs (for [path fixtures
                      :let [text (fs/readFileSync (str "test/fixtures/" path) "utf8")]]
                  (js/Promise.all #js [(paste text) (transfer/read-text text nil style)]))]
      (-> (js/Promise.all (into-array pairs))
          (.then (fn [documents]
                   (doseq [[actual expected] (map array-seq (array-seq documents))]
                     (is (seq (:bonds expected)))
                     (is (= (select-keys expected [:nodes :bonds :schemes])
                            (select-keys actual [:nodes :bonds :schemes]))))
                   (paste "Chart release V2000")))
          (.then (fn [document]
                   (is (empty? (:nodes document)))
                   (is (= 1 (count (drawing/embedded-artwork-items document))))
                   (done)))
          (.catch (fn [error] (is false (str error)) (done)))))))

(deftest print-page-uses-selection-artwork-at-its-vector-size
  (let [document (assoc m/blank :objects {1 {:kind :text :pos [18 23] :text "H⁺ & ΔG°"}
                                         2 {:kind :text :pos [65 90] :text "Omit this caption"}})
        selected (m/selected-document document #{[:objects 1]})
        {:keys [width height] :as frame} (drawing/export-frame selected)
        page (printing/page selected)
        artwork (xml/hiccup (svg/artwork selected frame))
        spans (array-seq (.getElementsByTagName (xml/parse artwork) "tspan"))]
    (is (str/includes? page artwork))
    (is (str/includes? page (str "@page{size:" (max 36 (js/Math.ceil width)) "pt "
                                 (max 36 (js/Math.ceil height)) "pt;margin:0}")))
    (is (= ["H" "+" " & ΔG°"] (mapv #(.-textContent %) spans)))
    (is (= ["10" "7.5" "10"] (mapv #(.getAttribute % "font-size") spans)))
    (is (not (str/includes? page "Omit this caption")))
    (is (not (str/includes? page "<metadata")))))
