(ns molsketch-cljs.visual-fixtures
  (:require [clojure.string :as str]
            [molsketch-cljs.chemistry :as chemistry]
            [molsketch-cljs.agent :as agent]
            [molsketch-cljs.drawing :as drawing]
            [molsketch-cljs.formats.cdx :as binary]
            [molsketch-cljs.formats.cdxml :as cdxml]
            [molsketch-cljs.formats.chemdraw :as chemdraw]
            [molsketch-cljs.formats.native :as native]
            [molsketch-cljs.formats.xml :as xml]
            [molsketch-cljs.model :as model]
            [molsketch-cljs.transfer :as transfer]
            ["fs" :as fs]))

(def fixture-root "test/fixtures/")
(def actual-root "target/visual-regressions/")

(defn cases []
  (js->clj (js/JSON.parse (fs/readFileSync (str fixture-root "cases.json") "utf8")) :keywordize-keys true))

(defn load-document [{:keys [cdx cdxml drawing svg drawio ket raster mol sdf rxn smi smiles style commands]}]
  (-> (cond
        cdx (js/Promise.resolve (chemdraw/read (binary/read (fs/readFileSync (str fixture-root cdx)))))
        cdxml (js/Promise.resolve (cdxml/read (fs/readFileSync (str fixture-root cdxml) "utf8")))
        drawing (js/Promise.resolve (native/read (fs/readFileSync (str fixture-root drawing) "utf8")))
        svg (transfer/read-text (fs/readFileSync (str fixture-root svg) "utf8") svg)
        drawio (transfer/read-text (fs/readFileSync (str fixture-root drawio) "utf8") drawio)
        ket (transfer/read-text (fs/readFileSync (str fixture-root ket) "utf8") ket)
        raster (transfer/read-raster (fs/readFileSync (str fixture-root raster)))
        mol (js/Promise.resolve (chemistry/read-mol (fs/readFileSync (str fixture-root mol) "utf8")))
        sdf (transfer/read-text (fs/readFileSync (str fixture-root sdf) "utf8") sdf)
        rxn (transfer/read-text (fs/readFileSync (str fixture-root rxn) "utf8") rxn)
        smi (transfer/read-text (fs/readFileSync (str fixture-root smi) "utf8") smi)
        commands (-> (agent/apply-plan model/blank #{} {:version 1 :base (agent/revision model/blank #{}) :commands commands})
                     (.then (fn [result] (:document result))))
        :else (chemistry/read-smiles smiles))
      (.then (fn [document]
               (if style
                 (-> document (model/normalize-bonds (:bond-length style (get-in document [:style :bond-length])))
                     (update :style merge style)) document)))))

(defn artwork [document]
  (let [[left top right bottom] (drawing/bounds document)
        padding 6 width (+ (- right left) (* 2 padding)) height (+ (- bottom top) (* 2 padding))]
    (xml/hiccup [:svg (cond-> {:xmlns "http://www.w3.org/2000/svg" :width (str width "pt") :height (str height "pt")
                              :viewBox (str (- left padding) " " (- top padding) " " width " " height)}
                       (seq (drawing/embedded-artwork-items document))
                       (assoc :xmlns:xlink "http://www.w3.org/1999/xlink"))
                 (drawing/structure document)])))

(defn output! [id source]
  (fs/mkdirSync actual-root #js {:recursive true})
  (fs/writeFileSync (str actual-root id ".svg") source))

(defn svg-size [filename]
  (when (fs/existsSync filename)
    (let [root (.-documentElement (xml/parse (fs/readFileSync filename "utf8")))
          values (mapv js/parseFloat (str/split (.getAttribute root "viewBox") #"[\s,]+"))
          [width height] (drop 2 values)]
      (when (and (= 4 (count values)) (every? #(and (js/Number.isFinite %) (pos? %)) [width height]))
        [width height]))))

(defn comparison-figure [{:keys [href caption size]} scale height]
  (let [[width image-height] size]
    (xml/hiccup
     [:figure [:div {:class "artwork" :style (str "height:" height "px")}
               [:a {:href href} [:img {:alt caption :src href
                                      :style (str "width:" (* scale width) "px;height:" (* scale image-height) "px")}]]]
      [:figcaption caption]])))

(defn gallery! [cases]
  (fs/mkdirSync actual-root #js {:recursive true})
  (fs/writeFileSync
   (str actual-root "index.html")
   (str "<!doctype html><meta charset='utf-8'><title>Drawing regression review</title>"
        "<style>body{font:15px system-ui;margin:2rem;background:#f6f7f4}section{background:white;padding:1rem;margin:1rem 0}"
        ".renders{display:flex;gap:2rem;overflow:auto}figure{margin:0;flex:1;min-width:300px}.artwork{display:flex;align-items:center;justify-content:center}img{display:block}figcaption{margin:1rem 0;color:#52605c}</style>"
        "<h1>Drawing regression review</h1><p>Expected editor snapshots detect changes. Native ChemDraw artwork provides an independent visual target; known differences remain. Each row uses a shared display scale in document units.</p>"
        (apply str
               (for [{:keys [id covers native]} cases
                     :let [sources (cond-> [[(str id ".svg") "Current renderer"]
                                           [(str "../../test/fixtures/expected/" id ".svg") "Recorded editor baseline"]]
                                     native (conj [(str "../../test/fixtures/" native) "Independent ChemDraw render"]))
                           images (mapv (fn [[href caption]] {:href href :caption caption :size (or (svg-size (str actual-root href)) [100 100])}) sources)
                           width (apply max (map #(first (:size %)) images))
                           height (apply max (map #(second (:size %)) images))
                           scale (min 3 (/ 360 width) (/ 360 height))]]
                 (str "<section><h2>" (xml/escape-text id) "</h2><p>" (xml/escape-text (str/join ", " covers)) "</p><div class='renders'>"
                      (apply str (map #(comparison-figure % scale (max 120 (* scale height))) images))
                      "</div></section>"))))))

(defn main [& args]
  (let [fixtures (cases) record? (some #{"--record"} args)]
    (-> (reduce (fn [promise {:keys [id] :as fixture}]
                  (.then promise
                         (fn [_]
                           (-> (load-document fixture)
                               (.then (fn [document]
                                        (let [source (artwork document)]
                                          (output! id source)
                                          (when record?
                                            (fs/mkdirSync (str fixture-root "expected") #js {:recursive true})
                                            (fs/writeFileSync (str fixture-root "expected/" id ".svg") source)))))))))
                (js/Promise.resolve nil) fixtures)
        (.then (fn [_] (gallery! fixtures) (println (str "Rendered " (count fixtures) " cases: " actual-root "index.html"))))
        (.catch (fn [error] (js/console.error error) (set! (.-exitCode js/process) 1))))))
