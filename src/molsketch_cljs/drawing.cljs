(ns molsketch-cljs.drawing
  (:require [clojure.string :as str]
            [molsketch-cljs.abbreviations :as abbreviations]
            [molsketch-cljs.aromatic :as aromatic]
            [molsketch-cljs.arrows :as arrows]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.atom-query :as atom-query]
            [molsketch-cljs.brackets :as brackets]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.cip :as cip]
            [molsketch-cljs.symbols :as symbols]
            [molsketch-cljs.crossings :as crossings]
            [molsketch-cljs.curves :as curves]
            [molsketch-cljs.groups :as groups]
            [molsketch-cljs.model :as m]
            [molsketch-cljs.pick-bounds :as pick-bounds]
            [molsketch-cljs.polygon-clip :as polygon]
            [molsketch-cljs.ring-fills :as ring-fills]
            [molsketch-cljs.shapes :as shapes]
            [molsketch-cljs.embedded-artwork :as artwork]
            [molsketch-cljs.raster-artwork :as raster-artwork]
            [molsketch-cljs.raster-ink :as raster-ink]
            [molsketch-cljs.svg-artwork :as svg-artwork]
            [molsketch-cljs.stereo-labels :as stereo-labels]
            [molsketch-cljs.stroke :as stroke]
            [molsketch-cljs.typography :as typography]
            [molsketch-cljs.util :as v]))

(defonce ^:private base-styles (js/WeakMap.))

(defn style [document entity]
  (let [base (if-let [overrides (:style document)]
               (or (.get base-styles overrides)
                   (let [base (m/inherit-style m/reference-style overrides)]
                     (.set base-styles overrides base)
                     base))
               m/reference-style)]
    (if-let [overrides (:style entity)]
      (m/inherit-style base overrides)
      base)))

(defn formula-runs [text]
  (mapv (fn [part] {:text part :face (if (re-matches #"[0-9]+" part) 32 0)})
        (re-seq #"[0-9]+|[^0-9]+" text)))

(defn- formula-in-style [runs text]
  (if (= 1 (count runs))
    [(assoc (first runs) :text text)]
    (let [[style & more] (map #(-> (dissoc % :text :start :formula?) (update :face (fnil bit-and 0) 31)) runs)]
      (when (and style (every? #{style} more))
        (mapv #(merge style (update % :face bit-or (:face style 0))) (formula-runs text))))))

(defn with-literal-query-labels [document]
  (vary-meta document assoc ::literal-query-labels true))

(defn- label-element-list [document node]
  (cond-> (:element-list node)
    (and (not (::literal-query-labels (meta document))) (empty? (:label-runs node)))
    atoms/display-element-list))

(defn linear-double-centre? [document id]
  (let [{:keys [pos elem] :or {elem :C}} (get-in document [:nodes id])
        [a b & others] (m/incident-bonds document id)]
    (and (= :C elem) (= 2 (:order a) (:order b))
         (empty? others) (not (or (:query-order a) (:query-order b) (:hidden? a) (:hidden? b)))
         (let [direction (fn [bond]
                           (let [peer (first (disj (:nodes bond) id))]
                             (v/normalize (v/displacement pos (get-in document [:nodes peer :pos])) 1)))]
           ;; Allow native coordinate rounding when recognising the straight junction.
           (< (v/inner-product (direction a) (direction b)) (js/Math.cos (v/degree-to-radian 179)))))))

(defn- compute-atom-runs [document id]
  (let [{:keys [elem label mol-alias label-runs label-face label-visibility hide-hydrogens? charge isotope radical element-list]
         :or {elem :C charge 0 label-face 0} :as node} (get-in document [:nodes id])
        hydrogen-isotope (when (= elem :H) (get {2 "D" 3 "T"} isotope))
        facing (abbreviations/oriented-linker-label document id)
        marks (into #{} (map :symbol) (symbols/marks node))]
    (cond
      (m/attachment-point? node) []
      mol-alias [{:text mol-alias :face label-face}]
      (seq label-runs) (or (when facing (formula-in-style label-runs facing)) label-runs)
      (and (nil? label) (nil? element-list) (not= label-visibility :show) (= elem :C) (zero? charge) (nil? isotope) (not (pos? (or radical 0)))
           (seq (m/neighbours document id)) (not (linear-double-centre? document id))) []
      :else (let [h (if (or (:ring-bond-count node) (:unsaturation node) (:substitution-count node) (:hydrogen-query node))
                      (:hydrogen-count node 0)
                      (m/hydrogens document id))]
              (mapv #(update % :face (fn [face] (bit-or label-face (or face 0))))
                    (concat (when (and isotope (not hydrogen-isotope)) [{:text (str isotope) :face 64}])
                            (cond (and (:nickname? element-list) (seq label)) [{:text label}]
                                  element-list [{:text (atoms/element-list-text (label-element-list document node))}]
                                  label (formula-runs (or facing label))
                                  :else [{:text (or hydrogen-isotope (name elem))}])
                            (when (and (not label) (not element-list) (not hide-hydrogens?) (pos? h))
                              (cond-> [{:text "H"}] (> h 1) (conj {:text (str h) :face 32})))
                            (when (and (not (zero? charge)) (not-any? symbols/charge-signs marks))
                              [{:text (str (when (> (abs charge) 1) (abs charge))
                                           (cond (pos? charge) "+" label "−" :else "-")) :face 64}])
                            (when (and (pos? (or radical 0)) (not (marks :electron)))
                              [{:text (get symbols/radical-glyph radical ":") :face (if (= radical 1) 1 65)}])))))))

(defn- cached-geometry [cache document key compute]
  ;; Use the immutable snapshot as the owner so an edit cannot stale a result.
  (let [entries (or (.get cache document)
                    (let [entries (volatile! {})]
                      (.set cache document entries)
                      entries))]
    (if-let [entry (find @entries key)]
      (val entry)
      (let [result (compute)]
        (vswap! entries assoc key result)
        result))))

(defonce ^:private atom-run-cache (js/WeakMap.))

(defn atom-runs [document id]
  (cached-geometry atom-run-cache document id #(compute-atom-runs document id)))

(defn formula-groups [runs]
  (let [radical (when (symbols/radical-literal (:text (last runs))) (last runs))
        runs (if radical (vec (butlast runs)) runs)
        charge (when (and (= 64 (bit-and 96 (:face (last runs) 0)))
                          (re-matches #"[0-9]*[+−-]+" (:text (last runs)))) (last runs))
        runs (if charge (vec (butlast runs)) runs)
        text (apply str (map :text runs))
        tokens (re-seq #"(?:[0-9]+)?[A-Z][a-z]?[0-9]*|[0-9]*[+−-]+" text)]
    (if (= text (apply str tokens))
      (let [characters (vec (mapcat (fn [run] (map #(assoc run :text (str %)) (:text run))) runs))
            groups (loop [offset 0 tokens tokens result []]
                     (if-let [token (first tokens)]
                       (let [end (+ offset (count token))]
                         (recur end (rest tokens) (conj result (subvec characters offset end)))) result))]
        {:groups groups :charge charge :radical radical}))))

(defn join-runs [runs]
  (mapv #(assoc (first %) :text (apply str (map :text %))) (partition-by #(dissoc % :text) runs)))

(defn reverse-formula-runs [runs]
  (if-let [{:keys [groups charge radical]} (formula-groups runs)]
    (join-runs (concat (when radical [radical]) (when charge [charge]) (mapcat identity (reverse groups)))) runs))

(defn stack-formula-runs [runs above?]
  (if-let [{:keys [groups charge radical]} (formula-groups runs)]
    (let [groups (cond-> groups (and charge (seq groups)) (update 0 conj charge)
                                (and radical (seq groups)) (update 0 conj radical))
          groups (if above? (reverse groups) groups)]
      (join-runs (mapcat identity (interpose [{:text "\n"}] groups)))) runs))

(defn- stacked-label [style node runs alignment]
  (when (and (#{:above :below} alignment) (contains? #{nil :start} (:label-anchor node))
             (some #(pos? (bit-and 96 (:face % 0))) runs)
             (not (or (:abbreviation node) (:element-list node))))
    (let [{:keys [groups charge radical]} (formula-groups runs)
          principal (first groups)
          element (name (:elem node :C))
          attachment (typography/attachment style (typography/layout style (join-runs principal)) element false)
          origin (:glyph-start attachment)]
      (when (and (next groups) (some? origin))
        (let [main (cond-> principal radical (conj radical))
              outward (cond-> (into [main] (next groups)) charge (conj [charge]))
              above? (= :above alignment)
              rows (if above? (vec (reverse outward)) outward)
              lines (mapv join-runs rows)
              boxes (mapv #(-> (typography/layout style %) :box) lines)
              ;; At the reference 10 pt size, neutral NH baselines are 8.342 pt apart.
              line-height (or (when-not (:cdx-path node) (:line-height style)) (/ 1001 1200))
              gap (max 0 (- (* line-height (:font-size style)) (:ascent attachment)))
              advances (map (fn [[upper lower]] (+ gap (- (get-in upper [1 1]) (get-in lower [0 1]))))
                            (partition 2 1 boxes))
              main-row (if above? (dec (count lines)) 0)
              origins (mapv (fn [row y] [(if (= row main-row) 0 origin) y])
                            (range) (reductions + 0 advances))]
          {:runs (vec (mapcat identity (interpose [{:text "\n"}] lines)))
           :style (assoc style :line-origins origins)
           :principal-box (boxes main-row) :ascent (:ascent attachment)})))))

(defn- automatic-stack-cache? [node {:keys [style principal-box ascent]} alignment [x y]]
  (let [[cx cy] (:label-pos node)
        atom-y (second (:pos node))
        [top bottom] (map second principal-box)]
    (and (:cdx-path node) (:label-box node) cx cy
         (< (abs (- cx x)) 0.016)
         (or (< (abs (- cy y)) 0.016)
             (if (= :below alignment)
               ;; Below, the cached origin belongs to the principal row. The native
               ;; cache can include an isotope in its measure of that row's ascent.
               (< (abs (- cy atom-y (/ (max ascent (- top)) 2))) 0.06)
               ;; Above, the cached box ends at the principal row even when its
               ;; stored origin belongs to the outer charge or hydrogen row.
               (< (abs (- (get-in node [:label-box 1 1]) atom-y (/ ascent 2) bottom))
                  (* 0.05 (:font-size style))))))))

(defn automatic-label-alignment [document id]
  (let [{:keys [pos elem label isotope charge radical hide-hydrogens?]} (get-in document [:nodes id])
        vectors (map #(v/displacement pos (get-in document [:nodes % :pos])) (m/neighbours document id))
        [x y] (reduce v/translate [0 0] (map #(v/normalize % 1) vectors))]
    (cond
      ;; Neutral, unmarked chalcogen and halogen hydrides read hydrogen first in isolation.
      (and (empty? vectors) (#{:O :S :Se :Te :F :Cl :Br :I :At} elem)
           (nil? label) (nil? isotope) (zero? (or charge 0)) (zero? (or radical 0))
           (not hide-hydrogens?) (pos? (m/hydrogens document id))) :right
      (and (= :N elem) (>= (count vectors) 2) (pos? (m/hydrogens document id))
           (> (abs y) (max 0.1 (abs x)))) (if (pos? y) :above :below)
      (> x (* 0.1 (count vectors))) :right
      :else :left)))

(defn- stale-implicit-formula? [before after id {:keys [hydrogen-count label label-runs mol-alias] :as node}]
  (and (nil? hydrogen-count) (nil? mol-alias) (seq label-runs) (seq label)
       (= label (get-in before [:nodes id :label]))
       (let [previous (m/hydrogens before id)]
         (and (not= previous (m/hydrogens after id))
              (atoms/simple-label? node)
              (= previous (or (:hydrogen-count (atoms/parse-label label)) 0))))))

(declare label-layout)

(defn reflow-imported-labels [before after ids]
  (reduce (fn [document id]
            (let [node (get-in document [:nodes id])]
              (cond
                (stale-implicit-formula? before after id node)
                (m/edit-atom document id (atoms/update-node node {:label nil}))

                (or (and (#{:start :end} (get-in before [:nodes id :label-anchor]))
                         (not= (automatic-label-alignment before id) (automatic-label-alignment after id)))
                    (and (:label-pos node)
                         (:terminal-double-aligned? (label-layout before id))
                         (not (:terminal-double-aligned? (label-layout after id)))))
                (update-in document [:nodes id] dissoc :label-pos :label-box :label-anchor :label-reverse? :label-alignment)

                :else document))) after ids))

(defn- inline-script-position [node style layout anchor [x _ :as default-pos]]
  (let [y (second (:pos node))
        cached (:label-pos node)
        base-run (some (fn [{:keys [run]}] (when (zero? (bit-and 96 (:face run 0))) run)) (:runs layout))
        top (get-in layout [:box 0 1])]
    ;; ChemDraw draws the base line at half the cap height. Some native saves cache
    ;; an origin based on the taller formula ink instead. Match both cached axes
    ;; before adjusting a saved origin so explicitly placed labels keep their pose.
    ;; Allow for rounding the text and atom coordinates to hundredths of a point.
    (or (when (and base-run
                   (or (nil? cached)
                       (and (:label-box node) top
                            (< (v/distance cached [x (- y (/ top 2))]) 0.016)
                            ;; Regenerated ink boxes already use the authored baseline.
                            (not (every? #(< % 0.016)
                                         (map v/distance (:label-box node)
                                              (typography/placed-bounds layout anchor cached)))))))
          [(if cached (first cached) x) (+ y (/ (typography/cap-height style base-run) 2))])
        cached default-pos)))

(defn- outward-formula [node runs]
  (when-let [text (abbreviations/outward-label (:label node) (:abbreviation node))]
    (formula-in-style runs text)))

(defn- automatic-label-ink-position [node style {:keys [side-bearing run]} right? default-pos position]
  (when (and side-bearing (#{"Helvetica" "Arial" "Times New Roman"} (:family (typography/font style run))))
    (let [[x y] default-pos
          baseline (+ (second (:pos node)) (/ (typography/cap-height style run) 2))
          cached (:label-pos node)]
      ;; The saved origin follows the attachment character's advance. Native
      ;; vector ink uses its visible width and the font's cap-height baseline.
      (when (or (nil? cached)
                (and (:cdx-path node) (:label-box node)
                     (< (abs (- (first cached) x)) 0.016)
                     (or (not= position cached)
                         (< (abs (- (second cached) y)) 0.016)
                         (< (abs (- (second cached) baseline)) 0.016))))
        [(+ x (* (if right? -1 1) side-bearing)) baseline]))))

(declare double-side bond-separation)

(defn- symmetric-multiple-strokes? [document id]
  (some (fn [bond]
          (or (= 3 (:order bond))
              (and (m/positionable-double? bond) (zero? (double-side document bond)))))
        (m/incident-bonds document id)))

(defn- terminal-double [document id]
  (let [[bond & others] (m/incident-bonds document id)]
    (when (and (nil? others) (m/positionable-double? bond) (not (:hidden? bond))
               (#{:solid :bold :dash} (:display bond :solid)))
      bond)))

(defn- terminal-double-label-shift [document bond]
  (when bond
    (let [offset (* 0.5 (double-side document bond) (bond-separation document bond))]
      (when-not (zero? offset)
        (let [[a b] (m/ends bond)
              axis (v/displacement (get-in document [:nodes a :pos]) (get-in document [:nodes b :pos]))]
          ;; Place the label on the midpoint of the two strokes.
          (v/scale (arrows/normal (v/normalize axis 1)) offset))))))

(defn- saved-terminal-label? [node style layout anchor position scripted?]
  (let [{cached :label-pos box :label-box} node
        authored (if scripted?
                   (inline-script-position (dissoc node :label-pos) style layout anchor position)
                   position)
        top (get-in layout [:box 0 1])]
    ;; Match the saved ink as well as the origin to preserve deliberate
    ;; placement. Native scripted formulas can store a height-based origin.
    (or (and box (< (v/distance cached authored) 0.016)
             (every? #(< % 0.016) (map v/distance box (typography/placed-bounds layout anchor authored))))
        (and scripted? top
             (< (v/distance cached [(first position) (- (second (:pos node)) (/ top 2))]) 0.016)))))

(defn- layout-label [document id canonical-runs]
  (let [node (get-in document [:nodes id])
        element (name (:elem node :C))
        s (style document node)
        minus (when (and (neg? (:charge node 0)) (or (:formal-minus? node) (empty? (:label-runs node))))
                (:charge (formula-groups canonical-runs)))
        canonical-runs (cond->> canonical-runs
                         minus (mapv #(if (= % minus)
                                        (assoc % :formal-minus? true :text (str/replace (:text %) "-" "−")
                                               :rise (* 0.06 (:font-size s)))
                                        %)))
        query (label-element-list document node)
        ;; Centre the element's leading glyph, even when a formula has other
        ;; characters or the atom has other incident bonds.
        symmetric? (and (seq canonical-runs) (atoms/simple-label? node)
                        (not-any? node [:abbreviation :mol-alias :element-list])
                        (symmetric-multiple-strokes? document id))
        cached (:label-pos node)
        automatic? (and (nil? cached) (not (and (:cdx-path node) (seq (:label-runs node)))))
        centred-symbol? (and symmetric? automatic? (not-any? node [:label-anchor :label-alignment])
                              (= 1 (count canonical-runs)) (= (:text (first canonical-runs)) element))
        centered? (and (nil? (:label-pos node))
                       (or centred-symbol?
                           (= :center (:label-alignment node))
                           (and (= [{:text "C" :face (:label-face node 0)}] canonical-runs)
                                (not-any? node [:label-alignment :label-anchor :label-runs :label :mol-alias])
                                (linear-double-centre? document id))
                           (seq (get-in node [:abbreviation :ports]))
                           (and (:element-list node) (not (:label-alignment node))
                                (not= 1 (count (m/neighbours document id))))))
        alignment (or (:label-alignment node)
                      (when centered? :center)
                      (when (:label-reverse? node) :right)
                      (if (:label-anchor node) :left (automatic-label-alignment document id)))
        stacked (stacked-label s node canonical-runs alignment)
        s (if (and (#{:above :below} alignment) (nil? (get-in node [:style :line-height])))
            (assoc s :line-height (* (/ 7 6) (/ (- (get-in (typography/measure-run s {:text "N"}) [:box 0 1])) (:font-size s)))) s)
        s (or (:style stacked) s)
        right? (= alignment :right)
        runs (or (when (:mol-alias node) canonical-runs)
                 (when right? (outward-formula node canonical-runs))
                 (:runs stacked)
                 (case alignment
                   :above (stack-formula-runs canonical-runs true)
                   :below (stack-formula-runs canonical-runs false)
                   (if right? (reverse-formula-runs canonical-runs) canonical-runs)))
        runs (if (and minus (not (#{:above :below} alignment)))
               (mapv #(cond-> % (:formal-minus? %)
                        (assoc (if right? :space-after :space-before) (* 0.08 (:font-size s)))) runs)
               runs)
        anchor (if centered? "middle"
                   (case (:label-anchor node) :end "end" :middle "middle" :start "start" (if right? "end" "start")))
        layout (typography/layout s runs)
        width (:width layout)
        ;; The condensed label is connected at its facing letter. Its hidden
        ;; attachment element need not occur anywhere in the printed name.
        edge (cond
               (and (get-in node [:element-list :nickname?]) (seq (:label node)))
               ((if right? last first) (:label node))
               query (if right? "]" (if (:exclude? query) "N" "["))
               (:mol-alias node) ((if right? last first) (str/trim (:mol-alias node)))
               (:abbreviation node) (let [letters (filter #(re-matches #"[A-Za-z]" %) (mapcat :text runs))]
                                      ((if right? last first) letters)))
        attachment (typography/attachment s layout (or edge element) right? symmetric?)
        [x y] (:pos node)
        center-x (when centered?
                   (when-let [[[left _] [right _]] (typography/placed-bounds layout "middle" [0 0])]
                     (/ (+ left right) 2)))
        ;; An explicit centre aligns the entire label. Automatic placement
        ;; on symmetric strokes aligns the leading glyph of the element.
        attachment-origin (when (and symmetric? (not= :center (:label-alignment node))
                                     (= 1 (count (:line-widths layout))))
                            (when-let [[gx gy] (:ink-centre attachment)]
                              [(- x (+ gx (typography/anchor-offset layout anchor (:line attachment)))) (- y gy)]))
        ;; Rounded native coordinates near the measured origin already position the glyph.
        exact-attachment? (and attachment-origin (or automatic? (and cached (< (v/distance cached attachment-origin) 0.016))))
        default-pos (if exact-attachment? attachment-origin
                        [(if centered? (- x (or center-x 0)) (+ x (- (:x attachment)) (if right? width 0)))
                         (+ y (/ (:ascent attachment) 2) (- (:y attachment)))])
        measured-scripts? (and (some #(= 64 (bit-and 96 (:face % 0))) runs)
                               (every? #(#{"Helvetica" "Arial"} (:family (typography/font s %))) runs))
        inline-script? (and (not exact-attachment?) measured-scripts? (#{:left :right} alignment) (= 1 (count (:line-widths layout)))
                            ;; A short superscript already fits above the atom's baseline.
                            (> (- (get-in layout [:box 0 1] 0)) (:ascent attachment))
                            (not (:abbreviation node))
                            (or (:isotope node) (not (zero? (:charge node 0))) (= 2 (:radical node))))
        terminal (when (and (seq canonical-runs) (atoms/simple-label? node)
                            (not-any? node [:abbreviation :mol-alias :element-list]))
                   (terminal-double document id))
        shift (when (and terminal (not exact-attachment?)
                         (#{:left :right} alignment) (= anchor (if right? "end" "start"))
                         (or (not-any? node [:label-alignment :label-reverse? :label-anchor])
                             (= alignment (automatic-label-alignment document id))))
                (terminal-double-label-shift document terminal))
        shifted-pos (when shift (v/translate default-pos shift))
        shifted-node (when shift (update node :pos v/translate shift))
        attachment-shift (when (and shift (or (nil? cached)
                                              (saved-terminal-label? shifted-node s layout anchor shifted-pos inline-script?)))
                           shift)
        label-node (if attachment-shift shifted-node node)
        default-pos (if attachment-shift shifted-pos default-pos)
        native-stack? (and stacked cached (automatic-stack-cache? node stacked alignment default-pos))
        native-pos (cond native-stack? [(first cached) (second default-pos)]
                         inline-script? (inline-script-position label-node s layout anchor default-pos)
                         :else (or cached default-pos))
        ink-pos (when (and (not exact-attachment?) (#{:left :right} alignment) (= anchor (if right? "end" "start"))
                           (= 1 (count (:line-widths layout)))
                           (or attachment-shift (not-any? node [:abbreviation :mol-alias :element-list :label-alignment])))
                  (automatic-label-ink-position label-node s attachment right? default-pos native-pos))
        pos (or ink-pos native-pos)
        ink (typography/placed-bounds layout anchor pos)
        native-box (or (:label-box node)
                       (if ink-pos (typography/placed-bounds layout anchor native-pos) ink)
                       [[x y] [x y]])]
    {:runs runs :pos pos :anchor anchor :alignment alignment :style s :attachment-shift attachment-shift
     :terminal-double-aligned? (and terminal (or attachment-shift exact-attachment?))
     ;; Native formula boxes can include extra leading above their scripts.
     :box (if (or ink-pos stacked measured-scripts?) (or ink native-box) native-box)
     :native-pos native-pos :native-box native-box}))

(defonce ^:private label-layout-cache (js/WeakMap.))

(defn label-layout [document id]
  (cached-geometry label-layout-cache document id #(layout-label document id (atom-runs document id))))

(defn label-glyphs [document id include?]
  (let [{:keys [style runs pos anchor]} (label-layout document id)]
    (typography/glyph-ink style {:text-anchor anchor} runs pos include?)))

(defn glyph-electron [node {:keys [pos scale box run]}]
  (let [[a b :as ink] (mapv #(v/translate pos (v/scale % scale)) box)
        span (v/displacement a b)
        colour (or (:color run) (get-in node [:style :color]))]
    {:symbol :electron :electron-id 1 :run run :box ink :span span
     :pos (v/box-center (into a b))
     :style (cond-> {:line-width (/ (apply min span) 1.5)} colour (assoc :color colour))}))

(defn inline-doublet [document id]
  (let [node (get-in document [:nodes id])]
    (when (and (= 2 (:radical node)) (not (symbols/electron? node)) (not (:abbreviation node))
               (atoms/simple-label? (symbols/without-inline-electron node)))
      (let [[dot & more] (label-glyphs document id symbols/electron-glyph?)]
        (when (and dot (empty? more)) (glyph-electron node dot))))))

(defn inline-unit-charge [document id]
  (let [node (get-in document [:nodes id])
        charge (:charge node 0)]
    (when (and (= 1 (abs charge)) (not-any? (comp symbols/charge-signs :symbol) (symbols/marks node)))
      (when-let [run (:charge (formula-groups (atom-runs document id)))]
        (when (contains? (if (pos? charge) #{"+"} #{"-" "−"}) (:text run))
          (let [{:keys [runs pos anchor style]} (label-layout document id)
                layout (typography/layout style runs)
                ink (typography/placed-bounds (update layout :runs #(filterv (fn [{part :run}]
                                                                              (or (= run part) (:formal-minus? part))) %))
                                               anchor pos)]
            (when ink {:run run :box ink :symbol (if (pos? charge) :plus :minus)})))))))

(defn- limit-electron-offset [origin offset positions]
  (let [fraction (reduce
                  (fn [limit pos]
                    (let [axis (v/displacement origin pos)
                          projection (v/inner-product offset axis)]
                      (if (pos? projection)
                        ;; Stay short of the midpoint so native apps keep the
                        ;; electron on this atom after rounding its position.
                        (min limit (/ (* 0.45 (v/len-squared axis)) projection))
                        limit)))
                  1 positions)]
    (v/scale offset fraction)))

(defn owned-electron-offset [document id offset]
  (let [nodes (:nodes document)]
    (limit-electron-offset (:pos (nodes id)) offset (map :pos (vals nodes)))))

(defn- electron-defaults [document id [[left top] [right bottom]] {:keys [font-size line-width]} amount]
  (let [[x y :as origin] (get-in document [:nodes id :pos])
        gap (* 1.6 line-width)
        step (* 0.28 font-size)
        spread (* step (/ (dec amount) 2))
        offsets (map #(- (* step %) spread) (range amount))
        row (fn [x y] (mapv #(vector (+ x %) y) offsets))
        column (fn [x y] (mapv #(vector x (+ y %)) offsets))
        ends (for [bond (m/incident-bonds document id)
                   :let [other (first (remove #{id} (m/ends bond)))
                         local (style document bond)
                         width (if (or (m/wedged-atom bond) (= :bold (:display bond)))
                                 (:bold-width local) (:line-width local))]]
               [(get-in document [:nodes other :pos]) (+ line-width (* 0.5 width))])
        clamp (fn [point] (limit-electron-offset origin (v/displacement origin point) (map first ends)))
        clear? (fn [point]
                 (let [offset (v/displacement origin point)]
                   (and (< (v/distance-squared offset (clamp point)) 1e-8)
                        (every? (fn [[end margin]] (> (v/distance-line-section origin end point) margin)) ends))))
        candidates [(row (+ right gap spread) (+ top (* 0.12 font-size)))
                    (row x (- top gap))
                    (row x (+ bottom gap))
                    (column (- left gap) y)
                    (column (+ right gap) y)]]
    (or (some #(when (every? clear? %) %) candidates)
        (mapv #(v/translate origin (clamp %)) (second candidates)))))

(defn- automatic-charge? [{:keys [symbol offset]}]
  (and (symbols/charge-signs symbol) (nil? offset)))

(defn- symbol-ink-box [document {:keys [symbol pos span] :as mark}]
  (let [style (style document mark)]
    (case symbol
      :lone-pair (v/points-box (symbols/bounds mark))
      :electron (v/segment-box [pos pos] (symbols/electron-radius style))
      (let [[rx ry] (v/scale span 0.5)
            ry (if (= :minus symbol) 0 ry)]
        (v/segment-box [(v/translate pos [(- rx) (- ry)]) (v/translate pos [rx ry])]
                       (* 0.395 (:line-width style)))))))

(defn- clear-charge [document origin {:keys [pos] :as charge} occupied]
  (let [[x y] pos
        [l t r b] (symbol-ink-box document (assoc charge :pos [0 0]))
        gap (* 0.8 (:line-width (style document charge)))
        forbidden (mapv #(mapv + (symbol-ink-box document %) [(- (+ r gap)) (- (+ b gap)) (- gap l) (- gap t)])
                        occupied)
        clear? (fn [[px py]] (and (<= x px) (not-any? #(v/boxes-intersect? [px py px py] %) forbidden)))]
    (if (clear? pos)
      charge
      ;; Stay near the atom so ChemDraw keeps the sign attached on re-save.
      (let [pad 1e-6
            positions (mapcat (fn [[_ top right]] [[(+ right pad) y] [x (- top pad)]]) forbidden)
            target (first (sort-by #(v/distance-squared origin %) (filter clear? positions)))]
        (assoc charge :pos target)))))

(defn atom-symbols [document id]
  (let [node (get-in document [:nodes id])
        marks (seq (symbols/marks node))]
    (when marks
      (let [s (style document node)
            [[_ top] [right _] :as box] (or (:box (label-layout document id)) [(:pos node) (:pos node)])
            size (* 0.46 (:font-size s))
            electrons (filter #(= :electron (:symbol %)) marks)
            defaults (when (some (comp nil? :offset) electrons)
                       (electron-defaults document id box s (count electrons)))
            electron-index (volatile! -1)
            placed (mapv (fn [{:keys [offset span symbol] :as mark}]
                           (let [circled? (symbols/circled-charges symbol)
                                 diameter (if circled? (* symbols/circled-charge-scale size) size)
                                 span (or span [diameter diameter])
                                 width (if circled? (first span) size)
                                 electron (when (= symbol :electron) (vswap! electron-index inc))]
                             (assoc mark :pos (cond
                                                offset (v/translate (:pos node) offset)
                                                electron (defaults electron)
                                                :else [(+ right (/ (+ size width) 2)) (- top (* 0.12 size))])
                                         :span span))) marks)]
        (if (and (next placed) (some automatic-charge? placed))
          (let [occupied (remove automatic-charge? placed)]
            (mapv #(if (automatic-charge? %) (clear-charge document (:pos node) % occupied) %) placed))
          placed)))))

(defn rich-text [document entity runs [x y]]
  (typography/text (style document entity) entity runs [x y]))

(defn caption-corners [document caption]
  (let [pos (:pos caption)]
    (or (typography/caption-corners (style document caption) caption (captions/runs caption) pos) [pos])))

(defn caption-line-corners [document caption]
  (typography/caption-line-corners (style document caption) caption (captions/runs caption) (:pos caption)))

(defn caption-ink-corners [document {:keys [pos rotation] :as caption}]
  (let [rotate (partial typography/caption-point pos (or rotation 0))]
    (mapv (fn [{origin :pos :keys [box scale]}]
            (mapv #(rotate (v/translate origin (v/scale % scale)))
                  (v/box-corners (apply into box))))
          (typography/glyph-ink (style document caption) caption (captions/runs caption) pos))))

(defn atom-label [document id]
  (when (seq (atom-runs document id))
    (let [{:keys [runs pos anchor style]} (label-layout document id)]
      (rich-text document (assoc (get-in document [:nodes id]) :text-anchor anchor :style style) runs pos))))

(defn- label-trim [{:keys [runs pos native-pos anchor style]} origin angle width margin clearance]
  (let [entity {:text-anchor anchor}
        margin (or margin (:margin style))
        ;; ChemDraw trims to the attachment origin before positioning the SVG
        ;; glyphs. Measure underlines from the painted origin so the full
        ;; margin applies to the actual decoration.
        trim-origin (if (some typography/underlined? runs) pos native-pos)
        trim (clearance style entity runs trim-origin origin angle margin width)]
    (if (< margin (v/distance trim-origin pos))
      (max trim (typography/stroke-label-clearance style entity runs pos origin angle 0 (or width 0)))
      trim)))

(defn- clipped-label [document id toward width margin between-strokes?]
  (let [origin (get-in document [:nodes id :pos])
        [dx dy :as axis] (v/displacement origin toward)
        length (v/len axis)]
    (if (or (zero? length) (empty? (atom-runs document id))) origin
      (let [{:keys [attachment-shift] :as layout} (label-layout document id)
            reference (if (and between-strokes? attachment-shift) (v/translate origin attachment-shift) origin)
            clearance (label-trim layout reference (js/Math.atan2 dy dx) width margin typography/label-clearance)]
        (v/translate origin (v/scale axis (/ clearance length)))))))

(defn clip-label
  ([document id toward] (clip-label document id toward (:line-width (style document {}))))
  ([document id toward width] (clip-label document id toward width nil))
  ([document id toward width margin]
   (clipped-label document id toward width margin false)))

(defn- clear-multiple-label [document id origin toward endpoint width margin axial?]
  (if (seq (atom-runs document id))
    (let [{:keys [attachment-shift style anchor runs pos] :as layout} (label-layout document id)
          [dx dy :as direction] (v/displacement origin toward)
          axis (v/normalize direction 1)
          angle (js/Math.atan2 dy dx)
          required (if (or axial? attachment-shift)
                     ;; The common trim plane supplies the margin. Check the
                     ;; stroke's full width against the displayed ink as well.
                     (typography/stroke-label-clearance style {:text-anchor anchor} runs pos origin angle 0 width)
                     (label-trim layout origin angle width margin typography/stroke-label-clearance))]
      (if (> required (+ (v/inner-product axis (v/displacement origin endpoint)) 1e-8))
        (v/translate origin (v/scale axis required))
        endpoint))
    endpoint))

(defn- triple-label-end [document id origin toward endpoint normal spacing width margin]
  (if (seq (atom-runs document id))
    ;; All three strokes stop at the first plane that clears the label.
    (let [axis (v/normalize (v/displacement origin toward) 1)
          distance (fn [offset]
                     (let [shift (v/scale normal offset)
                           from (v/translate origin shift)
                           along (v/translate toward shift)
                           cap (v/translate endpoint shift)
                           clear (clear-multiple-label document id from along cap width margin (zero? offset))]
                       (v/inner-product axis (v/displacement from clear))))]
      (v/translate origin (v/scale axis (max (distance (- spacing)) (distance 0) (distance spacing)))))
    endpoint))

(defonce ^:private visible-axis-cache (js/WeakMap.))

(defn- clipped-axis [document a b width margin]
  (let [from (get-in document [:nodes a :pos])
        to (get-in document [:nodes b :pos])
        p (clipped-label document a to width margin true)
        q (clipped-label document b from width margin true)]
    (when (pos? (v/inner-product (v/displacement from to) (v/displacement p q)))
      [p q])))

(defn visible-bond-axis
  ([document a b] (visible-bond-axis document a b (:line-width (style document {}))))
  ([document a b width] (visible-bond-axis document a b width nil))
  ([document a b width margin]
   (cached-geometry visible-axis-cache document [a b width margin] #(clipped-axis document a b width margin))))

(defn space-new-bond
  ([document anchor terminal]
   (space-new-bond document anchor terminal (:line-width (style document {})) nil))
  ([document anchor terminal width margin]
   (let [from (get-in document [:nodes anchor :pos])
         to (get-in document [:nodes terminal :pos])
         axis (v/displacement from to)
         length (v/len axis)
         clearance (+ (v/distance from (clip-label document anchor to width margin))
                      (v/distance to (clip-label document terminal from width margin)))
         required (+ clearance (* 0.55 (:bond-length (style document {}))))]
     (if (and (> length 1e-8) (> required (+ length 1e-8)))
       (assoc-in document [:nodes terminal :pos] (v/translate from (v/normalize axis required)))
       document))))

(declare bond-paint-regions)

(defn- shortest-parallel-stroke [document bond-id direction order]
  (let [strokes (vec (bond-paint-regions document bond-id))]
    (if (= order (count strokes))
      (reduce min (for [{:keys [contours]} strokes
                        :let [projections (map #(v/inner-product direction %) (mapcat identity contours))]]
                    (- (reduce max projections) (reduce min projections))))
      0)))

(defn- space-terminal-multiple [document id neighbour bond-id bond]
  (let [point (get-in document [:nodes id :pos])
        start (get-in document [:nodes neighbour :pos])
        axis (v/displacement start point)
        length (v/len axis)
        direction (v/normalize axis 1)
        ink (style document bond)
        gap (bond-separation document bond)
        order (:order bond)
        minimum (max gap (* 2 (:line-width ink)))
        shortest #(shortest-parallel-stroke % bond-id direction order)]
    (if (and (> length 1e-8) (< (shortest document) minimum))
      (let [target (max minimum (* 0.38 (:bond-length (style document {}))))
            ;; Keep the gap in points throughout the search. The terminal has
            ;; no other attachments, and its label travels along the same ray.
            fixed (assoc-in document [:bonds bond-id :style :bond-spacing-abs] (m/stroke-gap ink length))
            trial #(assoc-in fixed [:nodes id :pos] (v/translate point (v/scale direction %)))
            fits? #(>= (shortest (trial %)) target)
            label-span (fn [atom]
                         (let [{:keys [runs box]} (label-layout document atom)]
                           (if (seq runs) (apply v/distance box) 0)))
            upper (+ (label-span id) (label-span neighbour) (* 2 (+ target gap (:margin ink))))]
        (if (fits? upper)
          (let [extra (loop [lo 0 hi upper]
                        (if (< (- hi lo) 0.01) hi
                          (let [mid (* 0.5 (+ lo hi))]
                            (if (fits? mid) (recur lo mid) (recur mid hi)))))
                moved (assoc-in document [:nodes id :pos] (get-in (trial extra) [:nodes id :pos]))]
            (m/preserve-multiple-bond-spacing document moved #{id}))
          document))
      document)))

(defn space-terminal-label [document id]
  (let [[neighbour & others] (m/neighbours document id)
        bond (when (and neighbour (empty? others))
               (first (filter #(= #{id neighbour} (:nodes %)) (m/incident-bonds document id))))]
    (if (and bond (seq (atom-runs document id)) (nil? (get-in document [:nodes id :label-pos])))
      (cond
        (m/plain-single-bond? bond)
        (let [width (:line-width (style document bond))
              margin (get-in bond [:style :margin])
              axis (visible-bond-axis document neighbour id width margin)
              length (if axis (apply v/distance axis) 0)
              minimum (* 0.38 (:bond-length (style document {})))]
          (if (< length (- minimum 1e-8))
            (space-new-bond document neighbour id width margin)
            document))

        (and (#{2 3} (:order bond)) (nil? (:query-order bond)) (not (:hidden? bond))
             (#{:solid :bold} (:display bond :solid)) (#{:solid :bold} (or (:display2 bond) :solid)))
        (let [bond-id (some (fn [[key candidate]] (when (identical? bond candidate) key)) (:bonds document))]
          (space-terminal-multiple document id neighbour bond-id bond))

        :else document)
      document)))

(defn space-abbreviation [document id]
  (let [{:keys [pos abbreviation cdx-path replace-source-atom?]} (get-in document [:nodes id])
        [other & others] (m/neighbours document id)]
    (if (and abbreviation (not (:ports abbreviation)) (or (not cdx-path) replace-source-atom?) other (not others)
             (= 1 (m/bond-order document id)) (seq (atom-runs document other)))
      (let [from (get-in document [:nodes other :pos])
            axis (v/displacement from pos)
            distance (v/len axis)]
        (if (< distance 1e-8) document
          (let [a (v/distance from (clip-label document other pos))
                b (v/distance pos (clip-label document id from))
                visible (* 0.38 (:bond-length (style document {})))
                required (+ a b visible)]
            (if (> required (+ distance 1e-8))
              (update-in document [:nodes id] m/transform-node #(v/translate % (v/normalize axis (- required distance))))
              document))))
      document)))

(defn line [a b attrs]
  (let [[x1 y1] a [x2 y2] b]
    [:line (merge {:x1 x1 :y1 y1 :x2 x2 :y2 y2} attrs)]))

(defn points [ps]
  (str/join " " (map #(str/join "," %) ps)))

(def ^:private attachment-radius 4.2)

(defn- attachment-marker [document id]
  (let [{[x y] :pos number :attachment-point :as node} (get-in document [:nodes id])]
    (when (m/attachment-point? node)
      (let [d attachment-radius
            ink (style document node)
            lettering (assoc ink :font-size 5.8 :color "#ffffff")]
        [:g {:data-attachment-point id}
         [:polygon {:points (points [[(- x d) y] [x (- y d)] [(+ x d) y] [x (+ y d)]]) :fill (:color ink)}]
         (when (pos? number)
           (typography/text lettering {:text-anchor "middle"} [{:text (str number)}] [x (+ y 2.05)]))]))))

(defn query-rank-layout [document id order]
  (let [from (get-in document [:nodes id :pos])]
    (keep-indexed (fn [i bond-id]
                    (let [bond (get-in document [:bonds bond-id])
                          other (when ((:nodes bond #{}) id) (first (disj (:nodes bond) id)))
                          to (get-in document [:nodes other :pos])]
                      (when (and from to)
                        (let [[p q] (or (visible-bond-axis document id other) [from to])
                              axis (v/displacement from to)
                              mid (mapv #(/ % 2) (v/translate p q))
                              d (min 3.2 (/ (v/len axis) 4))
                              box (fn [[x y]] [(- x d) (- y d) (+ x d) (+ y d)])
                              labels (keep (fn [atom]
                                             (let [{:keys [runs box]} (label-layout document atom)]
                                               (when (seq runs) (into (box 0) (box 1)))))
                                           [id other])
                              normal (v/normalize [(- (second axis)) (first axis)] 1)
                              candidates (cons mid (map #(v/translate mid (v/scale normal %)) [5 -5 9 -9]))
                              pos (or (some (fn [point]
                                              (when-not (some #(v/boxes-intersect? (box point) %) labels) point))
                                            candidates)
                                      mid)
                              [l t r b] (box pos)]
                          {:bond bond-id :rank (inc i) :pos pos :radius d :box [[l t] [r b]]})))) order)))

(defn query-rank-marks [document id order]
  (let [ink (style document (get-in document [:nodes id]))]
    (for [{:keys [bond rank pos radius]} (query-rank-layout document id order)
          :let [[x y] pos d radius]]
      ^{:key bond}
      [:g {:data-query-attachment-rank bond}
       [:polygon {:points (points [[(- x d) y] [x (- y d)] [(+ x d) y] [x (+ y d)]])
                  :fill "#ffffff" :stroke (:color ink) :stroke-width 0.55}]
       (typography/text (assoc ink :font-size (* 1.5 d)) {:text-anchor "middle"}
                        [{:text (str rank)}] [x (+ y (* 0.52 d))])])))

(defn alternative-frame-edges [document definition]
  (distinct
   (for [[[l t] [r _] [_ b] :as corners] (map v/box-corners (m/alternative-frames document definition))
         ;; Give coincident edges the same direction so the shared rule is painted once.
         edge [[(corners 0) (corners 1)] [[r t] [r b]] [[l b] [r b]] [[l t] [l b]]]] edge)))

(defn alternative-frame [document {:keys [title] :as definition} overrides]
  (when-let [edges (seq (alternative-frame-edges document definition))]
    (let [{:keys [color line-width]} (merge (style document definition) overrides)
          pen {:stroke color :stroke-width line-width :stroke-linecap "square"}]
      [:g {:data-alternative-frame (second title)}
       (for [[a b :as edge] edges] (with-meta (line a b pen) {:key edge}))])))

(defn- alternating-ring-path [document a b]
  (loop [queue [[a]] seen #{[a 1]}]
    (when-let [path (first queue)]
      (let [id (peek path) order (if (odd? (count path)) 1 2) next-order (- 3 order)]
        (if (= id b)
          path
          (let [next (for [bond (m/incident-bonds document id) :when (= order (:order bond 1))
                           :let [atom (first (disj (:nodes bond) id))]
                           :when (and (not (some #{atom} path)) (not (seen [atom next-order]))
                                      (or (not= b atom) (= 1 order)))]
                       atom)]
            (recur (into (subvec queue 1) (map #(conj path %) next))
                   (into seen (map #(vector % next-order)) next))))))))

(defn- single-bond-path? [document path]
  (every? (fn [[a b]]
            (some #(and ((:nodes %) b) (= 1 (:order % 1))) (m/incident-bonds document a)))
          (partition 2 1 path)))

(defn aldehyde-side [document [a b]]
  (let [element #(get-in document [:nodes % :elem] :C)
        [carbon oxygen] (if (= :O (element a)) [b a] [a b])]
    (when (and (= :C (element carbon)) (= :O (element oxygen))
               (= 1 (count (m/neighbours document oxygen))))
      (let [branches (disj (m/neighbours document carbon) oxygen)]
        (when (and (= 1 (count branches)) (= 1 (m/hydrogens document carbon))
                   (empty? (atom-runs document carbon)))
          (let [position #(get-in document [:nodes % :pos])
                axis (v/displacement (position a) (position b))
                branch (v/displacement (position carbon) (position (first branches)))
                side (v/inner-product (arrows/normal axis) branch)]
            (when (> (abs side) 1e-8) (if (pos? side) 1 -1))))))))

(defn- linear-ray-side [axis ray]
  (let [cross (crossings/cross axis ray)
        along (abs (v/inner-product axis ray))]
    ;; Allow the small angle introduced by coordinate rounding on import.
    (when (> (abs cross) (max 1e-8 (* 0.001 along)))
      (compare cross 0))))

(defn- straight-continuation? [document end opposite direction]
  (let [origin (get-in document [:nodes end :pos])]
    (some (fn [bond]
            (when (and (= 1 (:order bond 1)) (#{:solid :bold} (:display bond :solid))
                       (not ((:nodes bond) opposite)))
              (let [other (first (disj (:nodes bond) end))
                    ray (v/displacement origin (get-in document [:nodes other :pos]))]
                (and (pos? (v/inner-product ray direction)) (nil? (linear-ray-side direction ray))))))
          (m/incident-bonds document end))))

(defn- chain-double-placement [document a b]
  (let [position #(get-in document [:nodes % :pos])
        axis (v/normalize (v/displacement (position a) (position b)) 1)
        start-branches (disj (m/neighbours document a) b)
        end-branches (disj (m/neighbours document b) a)
        branch-sides (fn [end branches]
                       (keep (fn [branch]
                               (linear-ray-side axis (v/displacement (position end) (position branch))))
                             branches))
        begin (branch-sides a start-branches)
        end (branch-sides b end-branches)
        start-label? (seq (atom-runs document a))
        end-label? (seq (atom-runs document b))
        side (compare (reduce + (concat begin end)) 0)]
    (cond
      ;; A centred double leaves two gaps beside an axial single stroke.
      (or (and (not start-label?) (straight-continuation? document a b (v/invert axis)))
          (and (not end-label?) (straight-continuation? document b a axis)))
      (let [preferred (or (when-not (zero? side) side)
                          (first (if (< a b) (concat begin end) (concat end begin))))]
        {:side (or preferred (if (< a b) 1 -1)) :write-side? true :axial-tie? (nil? preferred)})
      ;; At a single unlabelled junction, keep the main stroke connected
      ;; and inset the other stroke on the inside of the angle.
      (and (not start-label?) (= 1 (count start-branches)) (or end-label? (empty? end-branches))) {:side (first begin)}
      (and (not end-label?) (= 1 (count end-branches)) (or start-label? (empty? start-branches))) {:side (first end)}
      ;; With opposed branches, both joins need the axial stroke. Use the
      ;; same junction to pick the inset side if the bond endpoints reverse.
      (and (not start-label?) (not end-label?) (= 1 (count start-branches) (count end-branches))
           (= #{-1 1} (set (concat begin end))))
      {:side (if (< a b) (first begin) (first end)) :write-side? true}
      ;; At two forks, an axial stroke joins both branches at each end.
      (and (not start-label?) (not end-label?) (= #{-1 1} (set begin) (set end)))
      {:side (if (< a b) -1 1) :write-side? true :axial-tie? true}
      (and (not start-label?) (not end-label?) (some #{side} begin) (some #{side} end)) {:side side})))

(defn- compute-double-placement [document bond]
  (or (when (= 2 (:order bond)) (when-let [side (aldehyde-side document (m/ends bond))] {:side side}))
      (let [[a b] (m/ends bond)]
        (if-let [ring (m/ring-path document a b)]
          (let [;; A shared double can belong to an alternating ring beside a shorter, saturated path.
                ring (or (when (and (= 2 (:order bond)) (> (count (m/neighbours document a)) 2)
                                    (> (count (m/neighbours document b)) 2) (single-bond-path? document ring))
                           (alternating-ring-path document a b))
                         ring)
                positions (map #(get-in document [:nodes % :pos]) ring)
                center (v/scale (reduce v/translate [0 0] positions) (/ 1 (count positions)))
                pa (get-in document [:nodes a :pos]) pb (get-in document [:nodes b :pos])
                [dx dy] (v/displacement pa pb) [cx cy] (v/displacement pa center)]
            {:side (if (pos? (- (* dx cy) (* dy cx))) 1 -1)})
          (when (= 2 (:order bond)) (chain-double-placement document a b))))))

(defonce ^:private double-placement-cache (js/WeakMap.))

(defn automatic-double-placement [document bond]
  (cached-geometry double-placement-cache document [(m/ends bond) (:order bond)]
                   #(compute-double-placement document bond)))

(defn automatic-double-side [document bond] (:side (automatic-double-placement document bond)))

(defn double-side [document bond]
  (or (:double-side bond) (automatic-double-side document bond) 0))

(defn offset-bond-insets [document bond offset length]
  (let [[a b] (m/ends bond)]
    (let [inset (fn [id toward offset]
                  (if (seq (atom-runs document id)) 0
                    (let [p (get-in document [:nodes id :pos])
                          [ux uy :as axis] (v/normalize (v/displacement p (get-in document [:nodes toward :pos])) 1)
                          distances (for [other (disj (m/neighbours document id) toward)
                                          :let [[vx vy :as edge] (v/normalize (v/displacement p (get-in document [:nodes other :pos])) 1)]
                                          :when (> (* offset (- (* ux vy) (* uy vx))) 1e-9)
                                          :let [cosine (max -1 (min 1 (v/inner-product axis edge)))]]
                                      (* (abs offset) (js/Math.sqrt (/ (+ 1 cosine) (max 1e-12 (- 1 cosine))))))]
                      ;; Label clipping is already applied; unlabelled joins
                      ;; meet the bisector of neighbours on this stroke's side.
                      (min (* 0.45 length) (reduce max 0 distances)))))]
      [(inset a b offset) (inset b a (- offset))])))

(defn bond-draw-order [bond] (or (::draw-order bond) (:order bond 1)))

(defn bond-clearance-width [bond style]
  (when (= 1 (bond-draw-order bond))
    (case (:display bond :solid)
      :bold (:bold-width style)
      (:solid :dash) (:line-width style)
      nil)))

(defn newly-covered-bond-labels [before after bonds & [replacements]]
  (let [visible? (fn [document bond]
                   (let [[a b] (m/ends bond)
                         width (bond-clearance-width bond (style document bond))]
                     (some? (visible-bond-axis document a b width (get-in bond [:style :margin])))))]
    (into #{} (mapcat (fn [bond]
                      (let [updated (get replacements bond bond)]
                        (when-not (or (:hidden? bond) (:hidden? updated))
                          (let [labels (filterv #(seq (atom-runs after %)) (m/ends updated))]
                            (when (and (seq labels) (not (visible? after updated)) (visible? before bond))
                              labels))))))
          bonds)))

(defn stroke-display [bond index]
  (let [display (:display bond :solid) order (bond-draw-order bond)]
    (cond (and (= 3 order) (= :bold display)) :solid
          (and (> order 1) (< order 3) (pos? index)) (or (:display2 bond) (if (= :dash display) :dash :solid))
          :else display)))

(defn bond-separation [document bond]
  (let [s (style document bond)
        base (m/stroke-gap s (m/bond-length document bond))
        widths (for [i [0 1]] (if (= :bold (stroke-display bond i)) (:bold-width s) (:line-width s)))]
    (max 0 (+ base (if (#{2 1.5} (:order bond)) (/ (apply - widths) 2) 0)))))

(defn centred-double? [document bond]
  (and (= 2 (bond-draw-order bond)) (not (m/crossed-double? bond)) (zero? (double-side document bond))))

(def ^:private filled-wedges #{:wedge :wedge-end})
(def ^:private hashed-wedges #{:hash :hash-end})
(def ^:private hollow-wedges #{:hollow :hollow-end})

(defn- wedge-widths [{:keys [bold-width line-width]}]
  (let [outer (* 0.75 bold-width)]
    [(min outer (/ line-width 2)) outer]))

(defn- painted-incident-bonds [document id]
  (remove :hidden? (m/incident-bonds document id)))

(defn- axial-display [bond]
  (if (= 3 (bond-draw-order bond)) (stroke-display bond 1) (:display bond :solid)))

(defn- axial-junction-bond? [document bond]
  (and (#{:solid :bold} (axial-display bond))
       (#{1 1.5 2 3} (bond-draw-order bond))
       (not (or (m/crossed-double? bond) (centred-double? document bond)))))

(defn- join-axes [document end opposite displays bonds]
  (when-not (seq (atom-runs document end))
    (for [bond bonds
          :let [display (axial-display bond)]
          :when (and (not ((:nodes bond) opposite))
                     (displays display)
                     (not (centred-double? document bond)))
          :let [other (first (disj (:nodes bond) end))
                s (style document bond)
                visible (visible-bond-axis document end other (bond-clearance-width bond s) (get-in bond [:style :margin]))]
          :when visible
          :let [tip (get-in document [:nodes end :pos])
                direction (v/normalize (v/displacement tip (get-in document [:nodes other :pos])) 1)]]
      [direction
       (/ (if (= :bold display) (:bold-width s) (:line-width s)) 2)
       (:color s) visible (bond-draw-order bond) (m/crossed-double? bond)])))

(defn axial-joins
  ([document end opposite] (axial-joins document end opposite #{:solid :bold}))
  ([document end opposite displays]
   (join-axes document end opposite displays (painted-incident-bonds document end))))

(defonce ^:private outside-join-cache (js/WeakMap.))

(defn- outside-join-axes [document id]
  (cached-geometry outside-join-cache document id
    #(let [incident (m/incident-bonds document id)
           painted (remove :hidden? incident)
           degree (count painted)
           hidden-neighbour? (and (= 2 (count incident)) (= 1 degree))
           [a b & more] (join-axes document id nil #{:solid :bold} (if hidden-neighbour? incident painted))]
       ;; A hidden neighbour can shape the cap of the visible bond without adding ink.
       (when (and b (empty? more)
                  (or hidden-neighbour? (= degree 2)
                      (and (= degree 3)
                           (some (fn [bond]
                                   (or (hashed-wedges (:display bond)) (centred-double? document bond)))
                                 painted))))
         {:axes [a b] :hidden-neighbour? hidden-neighbour?}))))

(defn- junction-profile [document atom bond]
  (let [display (axial-display bond)
        wedge? (filled-wedges display)]
    (when (or wedge? (axial-junction-bond? document bond))
      (let [[a b] (m/ends bond)
            opposite (if (= a atom) b a)
            ink (style document bond)]
        (when-let [[from to] (visible-bond-axis document atom opposite (bond-clearance-width bond ink)
                                               (get-in bond [:style :margin]))]
          (let [length (v/distance from to)
                axis (v/normalize (v/displacement from to) 1)
                narrow? (and wedge? (= atom (if (m/reversed-wedge? bond) b a)))
                [inner outer] (when wedge? (wedge-widths ink))
                width (if wedge? (if narrow? inner outer)
                        (/ (if (= :bold display) (:bold-width ink) (:line-width ink)) 2))]
            {:opposite opposite :axis axis :width width :length length :color (:color ink)
             :narrow? narrow? :wedge? wedge? :hidden? (:hidden? bond)
             :slope (if wedge? (/ (* (if narrow? 1 -1) (- outer inner)) length) 0)}))))))

(defn- junction-edge [{:keys [axis width slope]} side]
  (let [normal (v/scale (arrows/normal axis) side)]
    [(v/scale normal width) (v/translate axis (v/scale normal slope))]))

(defn- junction-corner [extended-miter? left right]
  (let [[a d] (junction-edge left 1)
        [b e] (junction-edge right -1)
        cross (crossings/cross d e)
        delta (v/displacement a b)
        limit (fn [profile]
                (let [reach (* 0.45 (:length profile))]
                  (if (or extended-miter? (:wedge? left) (:wedge? right)) reach
                    (min reach (* 2 (max (:width left) (:width right)))))))]
    (if (> (abs cross) 1e-8)
      (let [t (/ (crossings/cross delta e) cross)
            u (/ (crossings/cross delta d) cross)]
        (when (and (<= (abs t) (limit left)) (<= (abs u) (limit right)))
          (v/translate a (v/scale d t))))
      (when (< (v/len delta) 1e-8) a))))

(defn- junction-seam [origin extended-miter? left right]
  (if-let [intersection (junction-corner extended-miter? left right)]
    (let [corner (v/translate origin intersection)]
      {:left [corner] :right [corner] :corner corner})
    (let [a (v/translate origin (first (junction-edge left 1)))
          b (v/translate origin (first (junction-edge right -1)))
          ;; An exterior bevel spans the two shoulders. In an acute interior
          ;; sector the shoulders already overlap, so keep their own edges.
          mid (when-not (pos? (crossings/cross (:axis left) (:axis right)))
                (curves/interpolate a b 0.5))]
      {:left (cond-> [a] mid (conj mid)) :right (cond-> [b] mid (conj mid))})))

(defonce ^:private bond-junction-cache (js/WeakMap.))

(defn- opaque-bond-colour? [colour]
  (and (string? colour) (re-matches #"(?i)^#(?:[0-9a-f]{3}|[0-9a-f]{6})$" colour)))

(defn- positive-outline [outline]
  (if (neg? (aromatic/signed-area-twice outline)) (rseq outline) outline))

(defn- outline-path [outline]
  (str "M" (str/replace (points outline) " " " L") " Z"))

(defn- seam-edge [outline inner]
  ;; Stay just inside the silhouette so the underlay does not darken its edge.
  (curves/interpolate outline inner 0.04))

(defn- seam-shoulders [origin [corner bevel] inner {:keys [axis length width] :as profile} side through-atom?]
  (let [farther (max (crossings/projection origin axis corner) (crossings/projection origin axis inner))
        reach (min (- (* 0.5 length) farther) (* 2.5 width))
        outline (second (junction-edge profile side))
        inside (if through-atom? axis (second (junction-edge profile (- side))))
        end (v/translate inner (v/scale inside reach))]
    (conj (if bevel [(seam-edge corner inner)] [])
          (seam-edge (v/translate corner (v/scale outline reach)) end) end)))

(defn- seam-patches [origin spokes seams through-atom?]
  (let [n (count spokes)]
    (into []
          (keep-indexed (fn [i left]
                          (let [right (spokes (mod (inc i) n))
                                color (:color left)
                                adjacent (:color right)
                                seam (seams i)
                                a (or (:corner seam) (second (:left seam)))]
                            (when (and a (not (or (:hidden? left) (:hidden? right)))
                                       (opaque-bond-colour? color) (opaque-bond-colour? adjacent)
                                       (or through-atom? (zero? i)))
                              (let [b (if through-atom? origin (:corner (seams 1)))
                                    left-edge (seam-shoulders origin (:left seam) b left 1 through-atom?)
                                    right-edge (seam-shoulders origin (:right seam) b right -1 through-atom?)
                                    outline (into [(seam-edge a b)] (concat left-edge [b] (rseq right-edge)))]
                                {:paint [color (= color adjacent)]
                                 :opposites [(:opposite left) (:opposite right)]
                                 :outline outline})))))
          spokes)))

(defn- axial-branch-patches [origin spokes]
  (let [color (:color (first spokes))]
    (when (and (opaque-bond-colour? color) (every? #(= color (:color %)) spokes))
      (into []
            (keep (fn [[{a :axis left-width :width :as left} {b :axis right-width :width :as right}]]
                    (let [corner (junction-corner false left right)
                          gap? (if corner
                                 (or (< (v/inner-product a corner) -1e-8)
                                     (< (v/inner-product b corner) -1e-8))
                                 (< (crossings/cross a b) -1e-8))]
                      ;; Forward intersections are already inside the two strokes.
                      ;; At a gap, overlap their shoulders to keep the ink continuous.
                      (when gap?
                        (let [edge-a (first (junction-edge left 1))
                              edge-b (first (junction-edge right -1))
                              overlap (* 0.25 (min left-width right-width))
                              shoulder-a (v/translate edge-a (v/scale a overlap))
                              shoulder-b (v/translate edge-b (v/scale b overlap))
                              edge (if corner [corner] [edge-a edge-b])]
                          {:paint [color true] :axial? true
                           :opposites [(:opposite left) (:opposite right)]
                           :outline (mapv (partial v/translate origin)
                                          (into [shoulder-a] (concat edge [shoulder-b [0 0]])))})))))
            (map vector spokes (concat (rest spokes) [(first spokes)]))))))

(defn- seam-underlay [patches]
  (when (seq patches)
    (with-meta
      (if (:axial? (first patches))
        [:g {:data-bond-junction true}
         (map-indexed (fn [i {[color] :paint :keys [outline]}]
                        (with-meta [:polygon {:fill color :points (points outline)}] {:key i}))
                      patches)]
        [:g {:data-stereo-junction true}
         (for [[[color :as key] seams] (sort-by key (group-by :paint patches))]
           (let [paths (map (comp outline-path positive-outline :outline) seams)]
             (with-meta [:path {:fill color :d (str/join " " paths)}] {:key (str key)})))])
      {::seam-patches patches})))

(defn- mixed-axial-junction? [document bonds]
  (and (<= 3 (count bonds))
       (every? (partial axial-junction-bond? document) bonds)
       (not (apply = (map #(:color (style document %)) bonds)))))

(defn- bond-junction [document atom]
  (cached-geometry bond-junction-cache document atom
    #(let [incident (m/incident-bonds document atom)
           painted (remove :hidden? incident)
           ;; Open wedges leave their hollow outline separate, while the
           ;; neighbouring filled strokes still share their corner.
           stereo? (some (comp (some-fn filled-wedges hashed-wedges hollow-wedges) :display) painted)
           mixed-axial? (mixed-axial-junction? document painted)
           axial-branch? (and (not stereo?) (not mixed-axial?) (<= 3 (count painted))
                              (not-any? m/crossed-double? painted))
           hidden-branch? (and (not stereo?) (= 3 (count incident)) (= 2 (count painted)))]
       (when (and (or (and stereo? (next painted)) hidden-branch? mixed-axial? axial-branch?)
                  (empty? (atom-runs document atom)))
         (let [origin (get-in document [:nodes atom :pos])
               ;; The hidden ray determines the cap corners of its neighbours.
               spokes (->> (if hidden-branch? incident painted)
                           (keep (partial junction-profile document atom))
                           (sort-by (fn [{[x y] :axis}] (js/Math.atan2 y x)))
                           vec)
               n (count spokes)]
           (cond
             (and axial-branch? (= n (count painted)))
             (when-let [patches (seq (axial-branch-patches origin spokes))]
               {:patches (vec patches)})

             (or (and stereo? (> n 1))
                 (and mixed-axial? (<= 3 n))
                 (and hidden-branch? (= n 3) (not-any? :wedge? spokes)))
             (let [seams (mapv (partial junction-seam origin mixed-axial?) spokes (concat (rest spokes) [(first spokes)]))
                   bevel? (some (comp nil? :corner) seams)
                   through-atom? (or bevel? (> n 2) (some :narrow? spokes))
                   caps (into {} (keep-indexed
                                  (fn [i {:keys [opposite hidden?]}]
                                    (when-not hidden?
                                      (let [before (:right (seams (mod (dec i) n)))
                                            after (:left (seams i))]
                                        [opposite (into (cond-> before through-atom? (conj origin)) (rseq after))])))
                                  spokes))]
               {:caps caps
                :patches (seam-patches origin spokes seams through-atom?)})))))))

(defn- shared-bond-cap [document id normal]
  (when-let [{[[a wa colour axis-a order-a crossed-a?] [b wb other-colour axis-b order-b crossed-b?]] :axes
              hidden-neighbour? :hidden-neighbour?} (outside-join-axes document id)]
    (let [cross (crossings/cross a b)]
      (when (and (#{1 2 3} order-a) (#{1 2 3} order-b) (not (or crossed-a? crossed-b?))
                 (or hidden-neighbour? (not= colour other-colour)) (> (abs cross) 1e-8))
        (let [side (if (neg? cross) 1 -1)
              ea (v/scale (arrows/normal a) (* side wa))
              eb (v/scale (arrows/normal b) (* (- side) wb))
              along (/ (crossings/cross (v/displacement ea eb) b) cross)
              outer (v/translate ea (v/scale a along))
              limit (* 2 (max wa wb))]
          ;; Both outlines share the two edge intersections. Keep the ordinary
          ;; caps where very short or nearly parallel bonds cannot fit a miter.
          (when (and (<= (abs along) (min limit (* 0.45 (apply v/distance axis-a))))
                     (<= (abs (v/inner-product outer b)) (min limit (* 0.45 (apply v/distance axis-b)))))
            (let [origin (get-in document [:nodes id :pos])
                  outside (v/translate origin outer)
                  inside (v/displacement outer origin)]
              (if (pos? (v/inner-product outer normal)) [inside outside] [outside inside]))))))))

(defn- axial-stroke [document a z from to normal {:keys [stroke-width stroke] :as attrs}]
  (let [start-join (get-in (bond-junction document a) [:caps z])
        end-join (get-in (bond-junction document z) [:caps a])
        start (or start-join (shared-bond-cap document a normal))
        end (or (some-> end-join reverse) (shared-bond-cap document z normal))]
    (if (or start end)
      (let [edge (v/scale normal (/ stroke-width 2))
            cap (fn [p] [(v/displacement edge p) (v/translate p edge)])
            start (or start (cap from))
            end (or end (cap to))]
        (with-meta [:polygon {:fill stroke :points (points (concat (take 1 start) end (reverse (rest start))))
                              :data-joined-bond true}]
          {::junction-ends (cond-> [] start-join (conj a) end-join (conj z))}))
      (line from to attrs))))

(defn outside-bond-join [document id]
  (when-let [[[[ax ay :as a] wa color] [[bx by :as b] wb other-color]]
             (when-not (bond-junction document id)
               (let [{:keys [axes hidden-neighbour?]} (outside-join-axes document id)]
                 (when-not hidden-neighbour? axes)))]
    (when (= color other-color)
      (let [cross (- (* ax by) (* ay bx))
            cosine (v/inner-product a b)]
        (when (and (> (v/len a) 0) (> (v/len b) 0) (or (> (abs cross) 1e-8) (neg? cosine)))
          (let [p (get-in document [:nodes id :pos])
                side (if (neg? cross) 1 -1)
                na (v/scale [(- ay) ax] (* side wa))
                nb (v/scale [(- by) bx] (* (- side) wb))
                ;; The outer edges intersect behind the butt caps. Limit
                ;; acute miters and overlap the caps to avoid a raster seam.
                limit (* 2 (max wa wb))
                reach (if (> (abs cross) 1e-8) (/ (+ wb (* cosine wa)) (- (abs cross))) 0)
                corner (v/translate na (v/scale a (max (- limit) (min limit reach))))
                band (* 0.25 (min wa wb))
                outline (mapv #(v/translate p %) [(v/translate na (v/scale a band))
                                                  corner
                                                  (v/translate nb (v/scale b band))
                                                  [0 0]])]
            [:polygon {:fill color :points (points outline)}]))))))

(defn centred-double-inset [joins axis offset length]
  (let [normal (arrows/normal axis)
        ;; Reach the closest adjacent stroke on the same side of the axis.
        intersections (for [[edge] joins
                            :let [sine (v/inner-product normal edge)]
                            :when (> (* offset sine) 1e-8)]
                        (/ (* offset (v/inner-product axis edge)) sine))]
    (when (seq intersections)
      (max (* -0.45 length) (min 0 (apply max intersections))))))

(defn crossed-bond-end [origin from toward joins color]
  (let [axis (v/displacement from toward)
        delta (v/displacement from origin)
        ;; Extend the slanted stroke to a nearby adjacent stroke if they meet.
        intersections (for [[edge _ paint] joins
                            :let [divisor (crossings/cross axis edge)]
                            :when (and (= color paint) (> (abs divisor) 1e-8))
                            :let [t (/ (crossings/cross delta edge) divisor)
                                  u (/ (crossings/cross delta axis) divisor)]
                            :when (and (<= -0.45 t 0) (pos? u))]
                        t)]
    (if (seq intersections)
      (v/translate from (v/scale axis (apply max intersections)))
      from)))

(defn wedge-shoulder [joins axis normal side half-width slope limit]
  (let [edges (for [[edge width] joins
                    :let [sine (* side (v/inner-product normal edge))
                          cosine (v/inner-product axis edge)
                          angle (js/Math.atan2 sine cosine)]
                    :when (or (neg? cosine) (> (abs sine) 1e-8))]
                {:sine sine :cosine cosine :width width
                 :angle (if (neg? angle) (+ angle (* 2 js/Math.PI)) angle)})
        {:keys [sine cosine width]} (when (seq edges) (apply min-key :angle edges))
        divisor (when sine (- sine (* cosine slope)))]
    ;; Intersect the taper with the closest neighbour's outline. Limit miters
    ;; at nearly parallel bonds so a short bond still has a readable contour.
    (if (and divisor (> (abs divisor) 1e-8))
      (max (- limit) (min limit (/ (+ width (* cosine half-width)) divisor)))
      0)))

(defn- hash-setback [document end opposite axis half-width spacing line-width length]
  (let [neighbours (remove #((:nodes %) opposite) (painted-incident-bonds document end))]
    (if (and (seq neighbours) (empty? (atom-runs document end)))
      (let [clearance (for [{ray :axis :keys [width slope]} (keep (partial junction-profile document end) neighbours)
                            :let [sine (abs (crossings/cross ray axis))
                                  cosine (v/inner-product ray axis)]
                            :when (and (pos? cosine) (> sine 1e-8))]
                      ;; Project the near corner of a bar onto both axes of the
                      ;; neighbouring stroke. A wedge changes width along its axis.
                      (min (* 0.45 length)
                           (/ (+ width (* 0.2 line-width) (* half-width (+ cosine (* slope sine))))
                              (max 1e-8 (- sine (* slope cosine))))))]
        (reduce max spacing clearance))
      0)))

(declare bond-strokes bond-primitives)

(defn- hash-junction-ink [document end opposite padding]
  (for [bond (painted-incident-bonds document end)
        :let [display (:display bond :solid)]
        :when (and (not ((:nodes bond) opposite))
                   (or (hollow-wedges display)
                       (and (> (bond-draw-order bond) 1) (#{:solid :bold :dash} display))))
        primitive (bond-primitives (bond-strokes document nil bond))
        [paint outline] (crossings/ink primitive true)
        :let [[l t r b] (v/points-box outline)]
        :when (and paint (not= "none" paint) l)]
    {:outline outline :box (v/segment-box [[l t] [r b]] padding)}))

(defn- separate-hash-bars [document narrow wide width bars]
  (let [padding (* 0.1 width)
        obstacles (into (vec (hash-junction-ink document narrow wide padding))
                        (hash-junction-ink document wide narrow padding))]
    (if (empty? obstacles) bars
      (let [clear? (fn [bar]
                     (let [box (v/points-box bar)]
                       (not-any? (fn [{outline :outline bounds :box}]
                                   (and (v/boxes-intersect? box bounds)
                                        (polygon/padded-overlap? [outline] [bar] padding)))
                                 obstacles)))
            runs (partition-by first (map (juxt clear? identity) bars))
            ;; Use a continuous part of the taper so the visible bars keep their pitch.
            best (first (sort-by (comp - count) (filter ffirst runs)))]
        (if (seq best) (mapv second best) bars)))))

(defn stereo-outline [document display narrow wide p q s]
  (let [length (v/distance p q)
        [dx dy :as axis] (v/normalize (v/displacement p q) 1)
        normal [(- dy) dx]
        point (fn [x y] (v/translate p (v/translate (v/scale axis x) (v/scale normal y))))
        [inner outer] (wedge-widths s)]
    (when (> length 1e-8)
      (case display
        (:wedge :wedge-end :hollow :hollow-end)
        (let [slope (/ (- outer inner) length)
              limit (* 0.45 length)
              tip-joins (axial-joins document narrow wide)
              cap-joins (axial-joins document wide narrow)
              shoulder (fn [side]
                         (let [x (wedge-shoulder tip-joins axis normal side inner slope limit)]
                           (point x (* side (+ inner (* slope x))))))
              cap (fn [side]
                    (let [x (wedge-shoulder cap-joins (v/invert axis) normal side outer (- slope) limit)]
                      (point (- length x) (* side (- outer (* slope x))))))
              joint (when (filled-wedges display) (get-in (bond-junction document wide) [:caps narrow]))
              tip (when (filled-wedges display) (get-in (bond-junction document narrow) [:caps wide]))]
          [(into (if joint (vec (reverse joint))
                   (cond-> [(cap -1)] (> (count cap-joins) 1) (conj q) true (conj (cap 1))))
                 (if tip (reverse tip) [(shoulder 1) p (shoulder -1)]))])

        (:hash :hash-end)
        (let [spacing (if (pos? (:hash-spacing s)) (:hash-spacing s) (:hash-spacing m/reference-style))
              tip-gap (hash-setback document narrow wide axis inner spacing (:line-width s) length)
              cap-gap (hash-setback document wide narrow (v/invert axis) outer spacing (:line-width s) length)
              clearance (+ tip-gap cap-gap)
              ;; Fit a single bar if the junction gaps would hide the whole bond.
              fit (if (< clearance length) 1 (/ (max 0 (- length (:line-width s))) clearance))
              start (* fit tip-gap)
              end (- length (* fit cap-gap))
              span (- end start)
              thickness (min (:line-width s) span)
              room (- span thickness)
              ;; The first and last bars are flush with the available ends.
              intervals (js/Math.floor (+ 1e-9 (/ room (max spacing thickness))))
              pitch (if (pos? intervals) (/ room intervals) 0)
              ;; A lone bar follows the stored end of the directed bond.
              first-bar (if (and (zero? intervals) (= :hash display)) (- end thickness) start)
              half-width (fn [x] (+ inner (* (- outer inner) (/ (- x start) span))))]
          (when (pos? thickness)
            (let [bars (mapv (fn [i]
                               (let [a (+ first-bar (* i pitch))
                                     b (+ a thickness) w1 (half-width a) w2 (half-width b)]
                                 [(point a (- w1)) (point b (- w2)) (point b w2) (point a w1)]))
                             (range (inc intervals)))]
              (separate-hash-bars document narrow wide (:line-width s) bars))))))))

(defn- stereo-primitives [document bond p q s attrs]
  (let [[a b] (m/ends bond)
        display (:display bond)
        [narrow wide p q] (if (m/reversed-wedge? bond) [b a q p] [a b p q])
        ink (if (hollow-wedges display) attrs {:fill (:color s)})
        joins (when (filled-wedges display)
                (filterv (fn [[end other]] (get-in (bond-junction document end) [:caps other]))
                         [[a b] [b a]]))]
    (map-indexed (fn [i outline]
                   (with-meta [:polygon (assoc ink :points (points outline))]
                     {:key i ::junction-ends (mapv first joins)}))
                 (stereo-outline document display narrow wide p q s))))

(defn- overlaps-glyph? [vertices bounds {:keys [pos box scale] :as glyph}]
  (let [glyph-bounds (into [] (mapcat #(v/translate pos (v/scale % scale))) box)]
    (when (v/boxes-intersect? bounds glyph-bounds)
      (when-let [overlap (reduce (fn [polygon angle]
                                  (let [normal [(js/Math.cos angle) (js/Math.sin angle)]
                                        limit (typography/ink-support glyph angle)]
                                    (or (crossings/clip-half-plane polygon #(- limit (v/inner-product normal %)))
                                        (reduced nil))))
                                vertices typography/ink-plane-angles)]
        (> (abs (aromatic/signed-area-twice overlap)) 1e-8)))))

(defn- overlaps-label? [ink glyphs]
  (when (seq glyphs)
    (some (fn [vertices]
            (let [bounds (v/points-box vertices)]
              (some #(overlaps-glyph? vertices bounds %) glyphs)))
          ink)))

(defn- primitive-ink [primitives]
  (map second (mapcat #(crossings/ink % false) primitives)))

(defn- clear-shaped-label [document id other endpoint ink margin]
  ;; Preserve the axis trim unless the painted stroke reaches the label ink.
  (if (overlaps-label? ink (label-glyphs document id nil))
    (let [origin (get-in document [:nodes id :pos])
          toward (get-in document [:nodes other :pos])
          axis (v/normalize (v/displacement origin toward) 1)
          across (arrows/normal axis)
          vertices (mapcat identity ink)
          width (* 2 (reduce max 0 (map #(abs (crossings/projection origin across %)) vertices)))
          along #(crossings/projection origin axis %)
          extension (max 0 (- (along endpoint) (apply min (map along vertices))))
          trimmed (v/translate (clip-label document id toward width margin) (v/scale axis extension))]
      (if (> (along trimmed) (along endpoint)) trimmed endpoint))
    endpoint))

(defn- trim-shaped-bond [document bond [p q :as axis] primitives]
  (let [[a b] (m/ends bond)
        initial (primitives p q)]
    (if (or (seq (atom-runs document a)) (seq (atom-runs document b)))
      (let [ink (vec (primitive-ink initial))
            margin (get-in bond [:style :margin])
            start (clear-shaped-label document a b p ink margin)
            end (clear-shaped-label document b a q ink margin)]
        (cond
          (= [start end] axis) {:axis axis :primitives initial}
          (pos? (v/inner-product (v/displacement p q) (v/displacement start end)))
          {:axis [start end] :primitives (primitives start end)}
          :else {:axis [p p]}))
      {:axis axis :primitives initial})))

(defn- clear-painted-end [from to ink glyphs margin]
  (let [touching (filter #(overlaps-label? ink [%]) glyphs)]
    (if (seq touching)
      (let [[dx dy :as axis] (v/normalize (v/displacement from to) 1)
            angle (js/Math.atan2 dy dx)
            across (arrows/normal axis)
            offsets (map #(v/displacement from %) (mapcat identity ink))
            width (* 2 (apply max (map #(abs (v/inner-product across %)) offsets)))
            head (apply max (map #(typography/stroke-ink-clearance % from angle margin width) touching))
            tail (apply min (map #(v/inner-product axis %) offsets))]
        (v/translate from (v/scale axis (max 0 (- head tail)))))
      from)))

(defn- refit-bond-ink [axis draw [first-label last-label] margin]
  (loop [[from to :as axis] axis remaining 3]
    (let [primitives (draw from to)
          ink (vec (primitive-ink primitives))
          start (clear-painted-end from to ink first-label margin)
          end (clear-painted-end to from ink last-label margin)]
      (cond
        (and (seq ink) (= start from) (= end to)
             (not (overlaps-label? ink (concat first-label last-label))))
        {:axis axis :primitives primitives}
        (and (pos? remaining)
             (not= axis [start end])
             (pos? (v/inner-product (v/displacement from to) (v/displacement start end))))
        (recur [start end] (dec remaining))))))

(defn- narrower-widths [width minimum]
  (take-while #(> % minimum) (rest (iterate #(/ % (js/Math.sqrt 2)) width))))

(defn- stereo-bond [document bond [from :as axis] style attrs]
  (let [draw (fn [style] #(stereo-primitives document bond %1 %2 style attrs))
        normal (trim-shaped-bond document bond axis (draw style))
        labels (mapv #(label-glyphs document % nil) (m/ends bond))
        glyphs (mapcat identity labels)]
    (if (or (empty? glyphs)
            (and (seq (:primitives normal)) (not (overlaps-label? (primitive-ink (:primitives normal)) glyphs))))
      normal
      (let [refit #(refit-bond-ink axis (draw (assoc style :bold-width %)) labels (:margin style))
            width (:bold-width style)
            minimum (min width (:line-width style))]
        (or (refit width)
            (some refit (narrower-widths width minimum))
            (refit minimum)
            {:axis [from from]})))))

(defn- wave-primitives [style attrs p q]
  (let [wave (arrows/wavy-path [(curves/line q p)] style true)]
    (list (with-meta [:path (assoc attrs :d (curves/data wave))] {:key :wave ::crossings/curve wave}))))

(defn- wavy-bond [document bond axis style attrs]
  (let [glyphs (mapcat #(label-glyphs document % nil) (m/ends bond))
        fit (fn [width]
              (let [primitives (partial wave-primitives (assoc style :bold-width width) attrs)
                    shape (trim-shaped-bond document bond axis primitives)
                    ink (:primitives shape)]
                ;; A shortened span can change the phase or number of lobes near a label.
                (when (and (seq ink) (not (overlaps-label? (primitive-ink ink) glyphs))) shape)))
        fits? (fn [width shape]
                (and shape (or (= axis (:axis shape)) (>= (apply v/distance (:axis shape)) width))))
        width (:bold-width style)
        normal (fit width)]
    ;; Keep the wave legible when label clipping would compress a whole lobe.
    (if (fits? width normal)
      normal
      (let [minimum (min width (:line-width style))]
        (or (some (fn [width] (let [candidate (fit width)] (when (fits? width candidate) candidate)))
                  (narrower-widths width minimum))
            (fit minimum)
            normal
            {:axis [(first axis) (first axis)]})))))

(defn- coordinate-primitives [reversed? {:keys [stroke stroke-width] :as attrs} p q]
  (let [[from tip] (if reversed? [q p] [p q])
        heading (v/normalize (v/displacement from tip) 1)
        across (arrows/normal heading)
        ;; Reserve part of a short span for the shaft so the head never reads as a wedge.
        unit (min stroke-width (/ (v/distance from tip) 14))
        local (fn [along sideways]
                (v/translate tip (v/scale (v/translate (v/scale heading along)
                                                       (v/scale across sideways)) unit)))
        rear (local -8.75 0)]
    ;; The native coordinate head has a straight-sided notch.
    (list (with-meta (line from rear (assoc attrs :stroke-width unit)) {:key :shaft})
          ^{:key :head} [:polygon {:fill stroke
                                   :points (points [tip (local -10 2.5825) rear (local -10 -2.5825)])}])))

(defn- coordinate-bond [document bond axis style attrs]
  (let [reversed? (= :dative-end (:display bond))
        primitive (partial coordinate-primitives reversed?)
        labels (mapv #(label-glyphs document % nil) (m/ends bond))
        width (:stroke-width attrs)
        minimum (min width 0.35)
        fit (fn [width]
              (let [draw (partial primitive (assoc attrs :stroke-width width))]
                (refit-bond-ink axis draw labels (:margin style))))]
    (if (every? empty? labels)
      {:axis axis :primitives (apply primitive attrs axis)}
      (or (fit width)
          (some fit (narrower-widths width minimum))
          (fit minimum)
          {:axis [(first axis) (first axis)]}))))

(defn- bond-strokes [document id b]
  (let [[a z] (m/ends b)
        pa (get-in document [:nodes a :pos])
        pz (get-in document [:nodes z :pos])
        margin (get-in b [:style :margin])
        s (style document b) color (:color s) width (:line-width s)
        order (bond-draw-order b) display (:display b :solid)
        visible (visible-bond-axis document a z (bond-clearance-width b s) margin)
        attrs {:stroke color :stroke-width width :fill "none" :stroke-linecap "butt" :stroke-linejoin "miter"}
        shaped (when visible
                 (cond
                   (m/dative-bond? b) (coordinate-bond document b visible s attrs)
                   (or (filled-wedges display) (hashed-wedges display) (hollow-wedges display))
                   (stereo-bond document b visible s attrs)
                   (and (= 1 order) (= :wavy display))
                   (wavy-bond document b visible s attrs)))
        [start end :as visible-axis] (or (:axis shaped) visible [pa pa])
        direction (v/normalize (v/displacement start end) 1)
        [dx dy] direction normal [(- dy) dx]
        triple-gap (when (and (= order 3) visible (nil? shaped)) (bond-separation document b))
        [p q :as axis] (if triple-gap
                         (let [from (triple-label-end document a pa pz start normal triple-gap width margin)
                               to (triple-label-end document z pz pa end normal triple-gap width margin)]
                           (if (pos? (v/inner-product direction (v/displacement from to)))
                             [from to]
                             [from from]))
                         visible-axis)
        shift #(v/translate %1 (v/scale normal %2))]
    (with-meta
      [:g {:data-bond id}
       (when (not= p q)
        (cond
         shaped (:primitives shaped)
         (and (= 1 order) (#{:solid :bold} display))
         (axial-stroke document a z p q normal (assoc attrs :stroke-width (if (= :bold display) (:bold-width s) width)))
         (m/crossed-double? b)
         (let [offset (/ (bond-separation document b) 2)
               start-joins (axial-joins document a z)
               end-joins (axial-joins document z a)]
           (keep-indexed
            (fn [i offset]
              (let [start (shift p offset)
                    end (shift q (- offset))
                    from (crossed-bond-end p start end start-joins color)
                    to (crossed-bond-end q end start end-joins color)
                    from (clear-multiple-label document a start end from width margin false)
                    to (clear-multiple-label document z end start to width margin false)]
                (when (pos? (v/inner-product direction (v/displacement from to)))
                  (with-meta (line from to attrs) {:key i}))))
            [offset (- offset)]))
         :else
         (let [spacing (or triple-gap (bond-separation document b))
               side (if (#{1.5 2} order) (double-side document b) 0)
               offset-double? (and (= 2 order) (not (zero? side)))
               centred? (and (= order 2) (zero? side) (= display :solid))
               connectors #{:solid :bold :wedge :wedge-end}
               start-joins (when centred? (axial-joins document a z connectors))
               end-joins (when centred? (axial-joins document z a connectors))
               length (v/distance p q)
               offsets (cond (= order 3) [(- spacing) 0 spacing]
                             (= order 2) (if (zero? side) [(/ spacing -2) (/ spacing 2)] [0 (* side spacing)])
                             (= order 1.5) [0 (* (if (zero? side) 1 side) spacing)]
                             :else [0])]
           (keep-indexed
            (fn [i offset]
              (let [stroke (stroke-display b i)
                    stroke-width (if (= stroke :bold) (:bold-width s) width)
                    [start-inset end-inset] (cond
                                              (and centred? (= stroke :solid))
                                              [(or (centred-double-inset start-joins direction offset length) 0)
                                               (or (centred-double-inset end-joins (v/invert direction) (- offset) length) 0)]
                                              (and (not (zero? offset)) (not (zero? side)))
                                              (offset-bond-insets document b offset length)
                                              :else [0 0])
                    from (shift (v/translate p (v/scale direction start-inset)) offset)
                    to (shift (v/translate q (v/scale direction (- end-inset))) offset)
                    start (shift pa offset) end (shift pz offset)
                    from (if (#{1.5 2} order)
                           (clear-multiple-label document a start end from stroke-width margin (zero? offset))
                           from)
                    to (if (#{1.5 2} order)
                         (clear-multiple-label document z end start to stroke-width margin (zero? offset))
                         to)]
                (when (pos? (v/inner-product direction (v/displacement from to)))
                  (let [ink (cond-> (assoc attrs :stroke-width stroke-width)
                              (or (= stroke :dash) (and (= order 1.5) (pos? i)))
                              (assoc :stroke-dasharray (str width " " (* width 2))))
                        shape (if (and (or (#{1.5 3} order) offset-double?)
                                       (= i (if (= order 3) 1 0)) (#{:solid :bold} stroke))
                                (axial-stroke document a z from to normal ink)
                                (line from to ink))]
                    (vary-meta shape assoc :key i))))) offsets))))]
      {::axis axis})))

(defn bond [document id]
  (when-let [bond (get-in document [:bonds id])]
    (when-not (:hidden? bond)
      (bond-strokes document id bond))))

(defn bond-primitives [[_ _ children]]
  (if (keyword? (first children)) [children] children))

(defn plus-corners [{:keys [pos span]}]
  (let [half (v/scale span 0.5)] [(v/displacement half pos) (v/translate pos half)]))

(defn- repeat-label-owner [document bracket]
  (let [position (fn [peer]
                   (let [{:keys [from to]} (get-in document [:objects peer])]
                     (conj (v/translate from to) peer)))]
    (last (sort-by position (:bracket-peers bracket)))))

(defn bracket-runs [document id bracket style]
  (when-let [label (:repeat-label bracket)]
    (when (= id (repeat-label-owner document bracket))
      [{:text label :size (* 0.75 (:font-size style)) :face (if (re-matches #"[A-Za-z]" label) 2 0)}])))

(defn bracket-label [document id bracket style]
  (when-let [runs (bracket-runs document id bracket style)]
    (when-let [box (typography/bounds style bracket runs [0 0])]
      (let [[x y :as preferred] (brackets/label-position bracket)
            [lower-x] (last (sort-by (juxt second first) [(:from bracket) (:to bracket)]))
            bonds (keep (fn [[kind id]] (when (= kind :bonds) id)) (:bracket-members bracket))
            atoms (into #{} (mapcat #(get-in document [:bonds % :nodes])) bonds)
            labels (keep (fn [id] (let [{:keys [runs box]} (label-layout document id)] (when (seq runs) box))) atoms)
            polygons (for [id bonds primitive (bond-primitives (bond document id))
                           [paint points] (crossings/ink primitive false)
                           :when (and paint (not= "none" paint) (seq points))]
                       {:points points :extent (stereo-labels/ink-box points)})
            margin (:line-width style)
            clear? #(stereo-labels/clear? (typography/translate-box box %) margin labels polygons)
            left [(- lower-x margin (get-in box [1 0])) y]
            bottom (reduce max y (map #(get-in % [1 1]) (concat labels (map :extent polygons))))
            pos (or (first (filter clear? [preferred left])) [x (+ bottom margin (- (get-in box [0 1])))])]
        {:runs runs :pos pos :box (typography/translate-box box pos)}))))

(defn bracket-annotation [document {:keys [annotation-pos bracket-charge transition-state?] :as bracket}]
  (when (or bracket-charge transition-state?)
    (let [{:keys [font-size line-width] :as annotation-style} (style document bracket)
          text (brackets/annotation-text bracket)
          runs [{:text text :size (* 0.78 font-size)}]
          [[left _] [_ bottom] :as box] (typography/bounds annotation-style bracket runs [0 0])
          [anchor-x anchor-y] (brackets/annotation-end bracket)
          clearance (max (* 1.4 line-width) (* 0.14 font-size))
          [x :as preferred] [(+ anchor-x clearance (- left)) (- anchor-y (* 0.6 clearance) bottom)]
          label-box (when (and (nil? annotation-pos) (:repeat-label bracket))
                      (when-let [id (repeat-label-owner document bracket)]
                        (let [owner (get-in document [:objects id])]
                          (:box (bracket-label document id owner (style document owner))))))
          [[l t] [r b]] label-box
          pos (or annotation-pos
                  (when (and label-box
                             (v/boxes-intersect? (into [] cat (typography/translate-box box preferred))
                                                 [(- l clearance) (- t clearance) (+ r clearance) (+ b clearance)]))
                    [x (- t clearance bottom)])
                  preferred)]
      {:kind :text :text text :runs runs :pos pos :style (:style bracket)
       :box (typography/translate-box box pos)})))

(defn bracket-artwork [document id bracket style]
  (let [{:keys [polyline curves]} (brackets/geometry bracket)
        pen {:stroke (:color style) :stroke-width (:line-width style) :fill "none"
             :stroke-linecap "butt" :stroke-linejoin "miter"}]
    [:g {:data-repeat-bracket (name (:bracket-type bracket))}
     (if polyline [:polyline (assoc pen :points (points polyline))]
         [:path (assoc pen :d (curves/data curves))])
     (when-let [{:keys [runs pos]} (bracket-label document id bracket style)]
       (rich-text document bracket runs pos))
     (when-let [{:keys [runs pos]} (bracket-annotation document bracket)]
       [:g {:data-bracket-annotation true} (rich-text document bracket runs pos)])]))

(defn plus-artwork [{[x y] :pos :as object} style]
  (let [[[left top] [right bottom]] (plus-corners object)
        paint {:stroke (:color style) :stroke-width (:line-width style)}]
    [:g (line [left y] [right y] paint) (line [x top] [x bottom] paint)]))

(defn object [document id & [prefix]]
  (let [{:keys [kind pos runs text] :as obj} (get-in document [:objects id])
        s (style document obj)]
    (case kind
      :text (rich-text document obj (or runs [{:text text}]) pos)
      :plus (plus-artwork obj s)
      :arrow (arrows/render obj s)
      :bracket (bracket-artwork document id obj s)
      :shape (let [outline (assoc-in (shapes/artwork obj s) [1 :data-shape] id)]
               (case (when (shapes/filled? obj) (:fill-effect obj))
                 :shaded (shapes/shade obj s outline (str "curve-shade-" prefix "-" id))
                 :hatched (shapes/hatch obj s outline (str "curve-hatch-" prefix "-" id))
                 outline))
      :svg-artwork (assoc-in (svg-artwork/render obj (str "svg-artwork-" prefix "-" id "-")) [1 :data-svg-artwork] id)
      :raster-artwork (assoc-in (raster-artwork/render obj) [1 :data-raster-artwork] id)
      :math-formula (update (svg-artwork/render obj (str "math-" prefix "-" id "-")) 1
                            assoc :data-math-formula id :color (:color s) :role "img" :aria-label (:tex obj))
      nil)))

(defn- shape-layer [shape] (or (::layer (meta shape)) 0))
(defn- background-shape? [shape] (neg? (shape-layer shape)))

(defn- with-ring-fills [shapes fills]
  (if (seq fills)
    (let [[back artwork] (split-with background-shape? shapes)]
      (concat back fills artwork))
    shapes))

(defn grouped-shapes [groups shapes fills opacity]
  (let [positions (reduce (fn [positions [order [item shape]]]
                            (update positions item (fnil conj []) [order shape])) {} (map-indexed vector shapes))]
    (letfn [(shapes-for [items]
              (sort-by first (mapcat (fn [[kind id :as item]]
                                      (if (= kind :groups)
                                        (when-let [children (seq (shapes-for (groups id)))]
                                          (let [rear? (comp background-shape? second)
                                                chemistry? (and (rear? (first children))
                                                                (some #(#{:nodes :bonds} (first %)) (groups/leaves groups item)))
                                                [order anchor] (or (when chemistry? (first (drop-while rear? children)))
                                                                   (first children))
                                                content (with-ring-fills (map second children) (fills item))
                                                attrs (cond-> {:data-group-id id} (contains? opacity id) (assoc :opacity (opacity id)))]
                                            [[order (with-meta [:g attrs content]
                                                      {:key (str "g" id) ::layer (shape-layer anchor)})]]))
                                        (positions item))) items)))]
      (map second (shapes-for (groups/roots groups (keys positions)))))))

(defn aromatic-faces [document {:keys [boundary seams fused?]}]
  (if fused?
    (let [outer (set (aromatic/edges boundary))
          joins (into #{} (comp (map :nodes) (filter #(every? seams %))) (vals (:bonds document)))]
      (aromatic/enclosed-faces (into outer joins) #(get-in document [:nodes % :pos])))
    [boundary]))

(defn aromatic-face-bonds [document system]
  (let [edges (into {} (map (fn [id] [(get-in document [:bonds id :nodes]) id])) (:bonds system))]
    (mapv (fn [face] {:face face :bonds (into #{} (map edges) (aromatic/edges face))})
          (aromatic-faces document system))))

(defn aromatic-ring-width [document bonds]
  (apply max (map #(:line-width (style document (get-in document [:bonds %]))) bonds)))

(defn aromatic-circles [document {:keys [bonds fused? circle-style face-styles] :as system}]
  (let [faces (aromatic-face-bonds document system)
        boxes (keep (fn [id] (let [{:keys [runs box]} (label-layout document id)] (when (seq runs) box)))
                    (into #{} (mapcat :face) faces))
        ring-width (aromatic-ring-width document bonds)
        ring-colour (m/aromatic-colour document system)
        s (style document {})
        circles (mapv (fn [index {:keys [face] face-bonds :bonds}]
                        (let [circle-style (merge circle-style (get face-styles face-bonds))
                              width (or (:line-width circle-style) ring-width)
                              points (mapv #(get-in document [:nodes % :pos]) face)
                              edge-length (aromatic/mean-edge-length points)
                              inset (max (* 2 width) (or (:bond-spacing-abs s) (* (:bond-spacing s) edge-length)))
                              preferred (some-> (:radius-ratio circle-style) (* edge-length))
                              sides (count face)
                              pentagon? (= sides 5)
                              ;; Allow the circle to shrink around labels before falling back to bond lines.
                              proportions (case sides
                                            5 (if fused? [0.76 0.36] [0.82 0.49])
                                            6 [0.53 0.36]
                                            (if fused? [0.36 0.33] [0.48 0.45]))
                              bond-gap (if pentagon? (max (* 2 width) (* 0.85 inset)) (* 1.6 inset))
                              ;; Reserve a quarter stroke of clear space beside labels in tighter pentagons.
                              half-stroke (/ width 2)
                              label-gap (+ half-stroke (if pentagon? (min (/ width 4) (:margin s)) (:margin s)))]
                          (when-let [{[x y] :center radius :radius} (aromatic/circle points bond-gap label-gap boxes preferred proportions)]
                            {:face face :bonds face-bonds :edge-length edge-length :ring-width ring-width
                             :shape (with-meta
                                      [:circle {:stroke (:color circle-style ring-colour) :stroke-width width
                                                :fill "none" :stroke-linecap "round" :cx x :cy y :r radius}]
                                      {:key index})})))
                      (range) faces)]
    ;; Keep the bonds readable if any face is too crowded for its circle.
    (when (and (<= (if fused? 2 1) (count circles)) (every? some? circles))
      circles)))

(defn delocalized-shape [document {:keys [boundary fused?] :as system}]
  (when-let [circles (aromatic-circles document system)]
    (let [marker {:data-delocalized (first boundary)}]
      (if fused?
        (into [:g marker] (map :shape) circles)
        [:circle (merge (second (:shape (first circles))) marker)]))))

(defn bond-depth [id bond]
  [(or (:z-order bond) id) id])

(defn- bond-intersections [document shapes]
  (let [strokes (for [[id shape] shapes
                      :let [bond (get-in document [:bonds id])]]
                  {:id id :axis (-> shape meta ::axis) :nodes (:nodes bond) :depth (bond-depth id bond)})
        bands (m/paint-bands document)]
    (if (seq bands)
      ;; Independent layers overlap as artwork. Gaps belong to crossings within a layer.
      (into {} (mapcat crossings/intersections) (vals (group-by #(bands [:bonds (:id %)]) strokes)))
      (crossings/intersections strokes))))

(defn- crossing-bands [document shapes gaps]
  (let [axis #(-> (shapes %) meta ::axis)]
    (into {} (keep (fn [[id intersections]]
                    (let [margin (:margin (style document (get-in document [:bonds id])))
                          bands (into [] (keep (fn [[over point]]
                                                (crossings/band (bond-primitives (shapes over)) (axis over) point margin)))
                                      intersections)]
                      (when (seq bands) [id bands]))))
          gaps)))

(defn- paint-bonds [shapes bands]
  (reduce-kv
   (fn [artwork id cuts]
     (let [pieces (for [primitive (bond-primitives (shapes id))
                        [paint outline] (crossings/clipped-ink [primitive] cuts)]
                    (with-meta [:polygon {:points (points outline) :fill paint}] (meta primitive)))]
       (assoc artwork id [:g {:data-bond id} (map-indexed #(vary-meta %2 assoc :key %1) pieces)])))
   shapes bands))

(defn- uses-z-order? [document]
  (some #(and (= :shape (:kind %)) (some? (:z-order %))) (vals (:objects document))))

(defn- z-order [document [_ id :as item]]
  [(get-in document (conj item :z-order) id) id])

(defn- junction-pieces [bonds]
  (vec (for [[id shape] bonds
             [index [_ {:keys [fill points]} :as primitive]] (map-indexed vector (bond-primitives shape))
             :let [ends (::junction-ends (meta primitive))]
             :when (and (seq ends) (opaque-bond-colour? fill))]
         {:bond id :index index :fill fill :outline (crossings/coordinates points) :ends ends})))

(declare object-ink-boxes)

(defn- junction-blockers [document atoms]
  (let [layers (m/artwork-layers document)]
    (into (vec (for [id (keys (:objects document)) :when (zero? (layers id 0))]
                 [[:objects id] (vec (object-ink-boxes document id))]))
          (for [[id [_ label & marks]] atoms
                :when (or label (some some? marks))
                :let [{:keys [pos] :as node} (get-in document [:nodes id])
                      label-box (when label
                                  (if (m/attachment-point? node)
                                    (v/segment-box [pos pos] attachment-radius)
                                    (some-> (:box (label-layout document id)) v/points-box)))
                      boxes (mapv (comp v/points-box symbols/bounds) (atom-symbols document id))]]
            [[:nodes id] (cond-> boxes label-box (conj label-box))]))))

(defn- junction-owners [document atoms pieces]
  (when (seq pieces)
    (let [parents (groups/parent-index (:groups document))
          component (into {} (mapcat (fn [ids] (let [root (apply min ids)] (map #(vector % root) ids))))
                          (m/components document))
          owners (into {} (map (fn [{:keys [bond ends]}]
                                 [bond [(component (first ends)) (parents [:bonds bond])]])) pieces)]
      (if (uses-z-order? document)
        (let [blockers (junction-blockers document atoms)]
          (reduce-kv
           (fn [result owner entries]
             (let [ids (distinct (map :bond entries))
                   boxes (mapv (comp v/points-box :outline) entries)
                   ;; Only artwork near the strokes can change the result
                   ;; when their outlines move to a common paint depth.
                   barriers (for [[item extents] blockers
                                  :when (some (fn [box] (some #(v/boxes-intersect? box %) extents)) boxes)]
                              item)
                   order (sort-by (partial z-order document) (concat barriers (map #(vector :bonds %) ids)))]
               (second (reduce (fn [[run owners] [kind id]]
                                 (if (= kind :bonds)
                                   [run (assoc owners id (conj owner run))]
                                   [(inc run) owners]))
                               [0 result] order))))
           {} (group-by (comp owners :bond) pieces)))
        owners))))

(defn- merge-junction-ink [bonds pieces owners preview]
  ;; Remove interior edges from the painted outline. Use the individual
  ;; strokes for picking and join them only after cutting crossing gaps.
  (let [pieces (map (fn [{:keys [bond] :as piece}]
                      (assoc piece :owner (if (= bond preview) :preview (owners bond)))) pieces)
        at-end (reduce (fn [index {:keys [bond owner fill ends]}]
                         (reduce #(update-in %1 [[%2 fill] owner] (fnil conj #{}) bond) index ends))
                       {} pieces)
        ;; A wedge on a different layer (or faded during preview) must keep its
        ;; own paint position. The other bonds can still join within their layer.
        joined-owners (into #{} (for [[end stacks] at-end, [owner ids] stacks
                                     :when (and (not= owner :preview) (< 1 (count ids)))]
                                 [end owner]))
        joined (into #{} (for [[end stacks] at-end
                               :when (and (= 1 (count stacks)) (joined-owners [end (ffirst stacks)]))]
                           end))
        patches (group-by (juxt :owner :fill)
                          (filter (fn [{:keys [owner fill ends]}]
                                    (some #(joined-owners [[% fill] owner]) ends)) pieces))
        removed (reduce (fn [by-id {:keys [bond index]}] (update by-id bond (fnil conj #{}) index))
                        {} (mapcat val patches))
        paths (reduce-kv (fn [by-id [_ fill] parts]
                           (let [strokes (map (comp positive-outline :outline) parts)
                                 data (str/join " " (map outline-path (polygon/union strokes)))]
                             (assoc by-id (:bond (first parts))
                                    (with-meta [:path {:fill fill :d data
                                                       :data-stereo-junction (str/join " " (map :bond parts))}]
                                      {:key :junction}))))
                         {} patches)]
    {:joined joined
     :bonds (reduce-kv (fn [by-id id indices]
                         (let [shape (by-id id)
                               rest (keep-indexed #(when-not (indices %1) %2) (bond-primitives shape))]
                           (assoc by-id id (assoc shape 2 (cond->> rest (paths id) (cons (paths id)))))))
                       bonds removed)}))

(defn- bands-by-end [document bands]
  (reduce-kv (fn [index id cuts]
               (let [[a b] (m/ends (get-in document [:bonds id]))]
                 (-> index (assoc-in [a b] cuts) (assoc-in [b a] cuts))))
             {} bands))

(defn- painted-seam-patches [patches id joined cuts preview-neighbour]
  (into []
        (mapcat (fn [{[color same-colour?] :paint :keys [opposites outline] :as patch}]
                  (when-not (or (and same-colour? (contains? joined [id color]))
                                (some #{preview-neighbour} opposites))
                    ;; Only the strokes sharing this seam can cut it.
                    (map #(assoc patch :outline %)
                         (reduce (fn [pieces band]
                                   (mapcat #(crossings/subtract-band % band) pieces))
                                 [outline] (mapcat cuts opposites))))))
        patches))

(defn- painted-joins [document bond-ids join id joined cuts preview-neighbour]
  (if-let [patches (::seam-patches (meta join))]
    (let [visible (painted-seam-patches patches id joined cuts preview-neighbour)]
      (if bond-ids
        ;; Paint directly behind the lower stroke of each pair. The atom's
        ;; own depth can be on the other side of an unrelated object.
        (let [bonds (:bonds document)
              lower-bond (fn [{[a b] :opposites}]
                           (let [left (bond-ids #{id a}) right (bond-ids #{id b})]
                             (if (neg? (compare (bond-depth left (bonds left)) (bond-depth right (bonds right))))
                               left right)))]
          (for [[bond seams] (sort-by key (group-by lower-bond visible))]
            [[:bonds bond] (with-meta (seam-underlay seams) {:key (str "j" id "-" bond)})]))
        (when (seq visible)
          [[[:nodes id] (with-meta (if (= visible patches) join (seam-underlay visible)) {:key (str "j" id)})]])))
    [[[:nodes id] (with-meta join {:key (str "j" id)})]]))

(defonce ^:private bond-layouts (js/WeakMap.))

(defn- changed-entries [before after]
  (remove (fn [[id item]] (identical? item (get before id))) after))

(defn changed-components [document base]
  ;; An edited ring can change stroke placement on bonds away from the edited atom.
  (let [before (:bonds base) after (:bonds document)
        ;; Both ends of removed bonds matter when a component splits.
        edited-ends (when-not (identical? before after)
                      (mapcat (comp :nodes second) (concat (changed-entries before after)
                                                          (changed-entries after before))))
        edited-atoms (when-not (identical? (:nodes base) (:nodes document))
                       (map first (changed-entries (:nodes base) (:nodes document))))
        seeds (concat edited-atoms edited-ends)]
    (reduce (fn [changed id]
              (if (changed id) changed (into changed (m/component document id))))
            #{} seeds)))

(defn- atom-artwork [document previous changed]
  (into (sorted-map)
        (map (fn [id] [id (or (when-not (changed id) (previous id))
                              (into [(or (seam-underlay (:patches (bond-junction document id)))
                                         (outside-bond-join document id))
                                     (or (attachment-marker document id) (atom-label document id))]
                                    (map #(symbols/artwork % (style document %))) (atom-symbols document id)))]))
        (keys (:nodes document))))

(defn- bond-layout [document & [base]]
  (or (.get bond-layouts document)
      (let [previous (when (and base (every? #(identical? (document %) (base %)) [:style :aromatic]))
                       (.get bond-layouts base))
            changed (if previous (changed-components document base) #{})
            aromatic (keep (fn [system]
                             (when-let [shape (delocalized-shape document system)] [(:bonds system) shape]))
                           (mapcat :systems (m/current-aromatic document)))
            drawn (reduce #(assoc-in %1 [:bonds %2 ::draw-order] 1) document (mapcat first aromatic))
            shapes (into (sorted-map)
                         (keep (fn [[id edge]]
                                 (when-not (:hidden? edge)
                                   [id (or (when-not (some changed (:nodes edge)) (get-in previous [:shapes id]))
                                           (bond-strokes drawn id edge))])))
                         (:bonds drawn))
            atoms (atom-artwork drawn (get previous :atoms {}) changed)
            gaps (bond-intersections drawn shapes)
            bands (crossing-bands drawn shapes gaps)
            bonds (paint-bonds shapes bands)
            pieces (junction-pieces bonds)
            owners (junction-owners drawn atoms pieces)
            layout {:aromatic aromatic :shapes shapes :atoms atoms :gaps gaps :junction-owners owners
                    :junction-pieces pieces
                    :bands-by-end (bands-by-end drawn bands) :bonds bonds
                    :junction-ink (merge-junction-ink bonds pieces owners nil)}]
        (.set bond-layouts document layout)
        layout)))

(defn bond-artwork
  ([document] (bond-artwork document true))
  ([document crossing-gaps?]
   ((if crossing-gaps? :bonds :shapes) (bond-layout document))))

(defn bond-crossings [document]
  (vec (sort-by (juxt :under :over)
                (for [[under entries] (:gaps (bond-layout document)), [over at] entries]
                  {:under under :over over :at at}))))

(defn set-crossing-order [document over under]
  (if-let [levels (crossings/reorder (bond-crossings document) #(bond-depth % (get-in document [:bonds %])) over under)]
    (reduce-kv #(assoc-in %1 [:bonds %2 :z-order] %3) document levels)
    (throw (ex-info "This swap would reverse another crossing" {:over over :under under}))))

(defn- atom-label-boxes [document]
  (keep (fn [id] (let [{:keys [runs box]} (label-layout document id)] (when (seq runs) box)))
        (keys (:nodes document))))

(defn- bond-ink [document]
  (vec (for [id (keys (:bonds document))
             primitive (bond-primitives (bond document id))
             [_ points] (crossings/ink primitive false) :when (seq points)]
         {:points points :extent (stereo-labels/ink-box points)})))

(defn- place-stereo-labels [document]
  (let [nodes (:nodes document)
        visible (sort (keep (fn [[id node]]
                              (when (and (not (:stereo-label-hidden? node))
                                         (m/stereo-group-label (:stereo-group node))) id))
                            nodes))]
    (when (seq visible)
      (let [boxes (vec (atom-label-boxes document)) polygons (bond-ink document)]
        (second
         (reduce (fn [[boxes labels] id]
                   (let [node (nodes id)
                         neighbours (map #(get-in nodes [% :pos]) (m/neighbours document id))
                         s (update (style document node) :font-size * 0.75)
                         cached (:stereo-label node)
                         run (assoc (:run cached) :text (m/stereo-group-label (:stereo-group node)))
                         label (stereo-labels/place (:pos node) neighbours (assoc cached :style s :run run) boxes polygons)]
                     [(conj boxes (:box label)) (assoc labels id label)]))
                 [boxes (sorted-map)] visible))))))

(defonce ^:private stereo-label-cache (js/WeakMap.))

(defn stereo-label-layouts [document]
  (if (.has stereo-label-cache document)
    (.get stereo-label-cache document)
    (let [labels (place-stereo-labels document)]
      (.set stereo-label-cache document labels)
      labels)))

(defonce ^:private cip-layout-cache (js/WeakMap.))

(defn cip-label-layouts [document]
  (when-let [values (not-empty (cip/descriptors document))]
    (let [[cached layouts] (.get cip-layout-cache document)]
      (if (= values cached) layouts
        (let [polygons (bond-ink document)
              boxes (into (vec (atom-label-boxes document)) (map :box) (vals (stereo-label-layouts document)))
              labels (second
                      (reduce (fn [[boxes labels] [[kind id :as item] value]]
                                (let [entity (get-in document item)
                                      cached (:cip-label entity)
                                      style (update (style document entity) :font-size * 0.75)
                                      neighbours (if (= :nodes kind) (m/neighbours document id) (m/ends entity))
                                      points (map #(get-in document [:nodes % :pos]) neighbours)
                                      run (assoc (merge {:face 2} (:run cached)) :text (str "(" value ")"))
                                      label (stereo-labels/place (cip/origin document item) points
                                                                 (assoc cached :style style :run run) boxes polygons)]
                                  [(conj boxes (:box label)) (assoc labels item (assoc label :value value))]))
                              [boxes (sorted-map)] (sort-by key values)))]
          (.set cip-layout-cache document [values labels])
          labels)))))

(defonce ^:private bond-query-layout-cache (js/WeakMap.))

(def ^:private query-order-labels {:single-or-double "S/D" :single-or-aromatic "S/A"
                                  :double-or-aromatic "D/A" :any "Any"})
(def ^:private topology-labels {:ring "Rng" :chain "Chn" :ring-or-chain "R/C"})

(defn- visible-reacting-centre? [bond]
  (and (m/marked-reacting-centres (:reaction-center bond)) (not (:reaction-center-hidden? bond))))

(defn- place-bond-query-labels [document]
  (let [queries (for [[id bond] (:bonds document)
                      :let [reacting? (visible-reacting-centre? bond)]
                      :when (and (not (:hidden? bond)) (or (:query-order bond) (:topology bond) reacting?))
                      :let [text (str/join " " (keep identity [(query-order-labels (:query-order bond))
                                                               (topology-labels (:topology bond))
                                                               (when reacting? "Rxn")]))]
                      :when (seq text)]
                  [id bond text reacting?])]
    (when (seq queries)
      (let [polygons (bond-ink document)
            occupied (concat (atom-label-boxes document)
                             (map :box (vals (stereo-label-layouts document)))
                             (map :box (vals (cip-label-layouts document))))]
        (second
         (reduce (fn [[boxes layouts] [id bond query-text reacting?]]
                   (let [ends (mapv #(get-in document [:nodes % :pos]) (m/ends bond))
                         [a b] (or (apply visible-bond-axis document (m/ends bond)) ends)
                         origin (v/scale (v/translate a b) 0.5)
                         s (update (style document bond) :font-size * 0.75)
                         marker (cond-> {:style s :run {:text query-text}}
                                  reacting? (assoc :preferred-direction [0 -1]))
                         label (stereo-labels/place origin ends marker boxes polygons)]
                     [(conj boxes (:box label)) (assoc layouts id label)]))
                 [(vec occupied) (sorted-map)] (sort-by first queries)))))))

(defn bond-query-layouts [document]
  (if (.has bond-query-layout-cache document)
    (.get bond-query-layout-cache document)
    (let [labels (place-bond-query-labels document)]
      (.set bond-query-layout-cache document labels)
      labels)))

(defonce ^:private atom-note-layout-cache (js/WeakMap.))

(defn- place-atom-notes [document]
  (let [nodes (:nodes document)
        numbers (for [[id node] nodes
                      :when (and (seq (:atom-number node)) (not (:atom-number-hidden? node)))]
                  [:number id (:atom-number node)])
        queries (for [[id node] nodes
                      :let [markers (keep identity [(get-in atom-query/ring-bond-counts [(:ring-bond-count node) :marker])
                                                    (get-in atom-query/unsaturation-modes [(:unsaturation node) :marker])
                                                    (when-let [query (:substitution-count node)]
                                                      (str "s" (atom-query/substitution-text query)))
                                                    (when-let [n (:hydrogen-query node)]
                                                      (str "H" n (when (pos? n) "+")))])]
                      :when (seq markers)]
                  [:query id (str/join " " markers)])
        notes (sort-by (juxt first second) (concat numbers queries))]
    (when (seq notes)
      (let [polygons (bond-ink document)
            occupied (concat (atom-label-boxes document)
                             (map :box (vals (stereo-label-layouts document)))
                             (map :box (vals (cip-label-layouts document)))
                             (map :box (vals (bond-query-layouts document)))
                             (mapcat #(map symbols/bounds (atom-symbols document %)) (keys nodes)))]
        (second
         (reduce (fn [[boxes layouts] [kind id text]]
                   (let [node (nodes id)
                         points (map #(get-in nodes [% :pos]) (m/neighbours document id))
                         s (update (style document node) :font-size * 0.75)
                         label (stereo-labels/place (:pos node) points
                                                    {:style s :run {:text text}} boxes polygons)]
                     [(conj boxes (:box label)) (assoc-in layouts [kind id] label)]))
                 [(vec occupied) {:number (sorted-map) :query (sorted-map)}] notes))))))

(defn- atom-note-layouts [document]
  (if (.has atom-note-layout-cache document)
    (.get atom-note-layout-cache document)
    (let [labels (place-atom-notes document)]
      (.set atom-note-layout-cache document labels)
      labels)))

(defn atom-number-layouts [document] (:number (atom-note-layouts document)))
(defn atom-query-layouts [document] (:query (atom-note-layouts document)))

(defn- run-ink-colours [runs colour]
  (keep (fn [run] (when-not (str/blank? (:text run)) (or (:color run) colour))) runs))

(defn selection-ink-colours [document items]
  (let [bonds (into #{} (keep (fn [[kind id]] (when (= kind :bonds) id))) items)
        stereo (delay (stereo-label-layouts document))
        notes (delay (atom-note-layouts document))
        colours (mapcat (fn [[kind id :as item]]
                          (let [entity (get-in document item)
                                colour (:color (style document entity))]
                            (case kind
                              :nodes (concat (run-ink-colours (atom-runs document id) colour)
                                             (run-ink-colours (get-in @stereo [id :runs]) colour)
                                             (when (or (get-in @notes [:number id]) (get-in @notes [:query id]))
                                               [colour]))
                              :bonds (when-not (:hidden? entity) [colour])
                              :objects (if (= :text (:kind entity))
                                         (run-ink-colours (captions/runs entity) colour)
                                         [colour])
                              nil))) items)
        ;; Colour changes a delocalisation circle only with the whole system.
        circles (when (seq bonds)
                  (for [[ring [tag attrs & children]] (:aromatic (bond-layout document))
                        :when (every? bonds ring)
                        stroke (if (= tag :circle) [(:stroke attrs)] (map #(get-in % [1 :stroke]) children))]
                    stroke))]
    (into #{} (map str/upper-case) (concat colours circles))))

(defn- paint-position [layers bands [kind id :as item]]
  (if (= :ring-fills kind) [0 (or id js/Infinity) 0]
    (m/paint-position layers bands item)))

(defn- painted-shapes [document base prefix layers bands fills
                       & [{:keys [index-items? editing-label omit-label omit-caption preview-bond thumbnail? arrow-highlights]}]]
  (let [annotations (stereo-label-layouts document)
        {:keys [aromatic atoms bonds bands-by-end junction-ink junction-owners junction-pieces]} (bond-layout document base)
        {joined :joined painted-bonds :bonds} (if preview-bond
                                               (merge-junction-ink bonds junction-pieces junction-owners preview-bond)
                                               junction-ink)
        [preview-a preview-b] (m/ends (get-in document [:bonds preview-bond]))
        {:keys [number query]} (atom-note-layouts document)
        ordered? (uses-z-order? document)
        bond-ids (when ordered? (into {} (map (fn [[id bond]] [(:nodes bond) id])) (:bonds document)))
        shapes (concat
                (for [[id [join]] atoms :when join
                      :let [preview-neighbour (cond (= id preview-a) preview-b (= id preview-b) preview-a)]
                      entry (painted-joins document bond-ids join id joined (bands-by-end id {}) preview-neighbour)]
                  entry)
                (for [[id shape] (or painted-bonds bonds)
                      :let [shape (cond-> shape
                                    (= id preview-bond) (update 1 assoc :opacity 0.55 :data-bond-hover-preview true)
                                    thumbnail? (update 1 dissoc :data-bond))]]
                  [[:bonds id] (with-meta shape {:key (str "b" id)})])
                (for [[bonds shape] aromatic :let [id (apply min bonds)]]
                  [[:bonds id] (with-meta shape {:key (str "aromatic" id)})])
                (for [[id [_ label]] atoms :when (and label (not= id omit-label))]
                  [[:nodes id] (with-meta (cond-> label (= id editing-label) (update 1 assoc :opacity 0 :aria-hidden true))
                                 {:key (str "n" id)})])
                (for [[id [_ _ & marks]] atoms
                      [index mark] (map-indexed vector marks)]
                  [[:nodes id] (with-meta mark {:key (str "symbol" id "-" index)})])
                (for [[id {:keys [style runs pos]}] annotations]
                  [[:nodes id] (with-meta (assoc-in (typography/text style {} runs pos) [1 :data-stereo-label] id)
                                 {:key (str "stereo" id)})])
                (for [[[kind id :as item] {:keys [style runs pos]}] (cip-label-layouts document)]
                  [item (with-meta (assoc-in (typography/text style {} runs pos) [1 :data-cip-label] (str (name kind) "-" id))
                          {:key (str "cip" (name kind) id)})])
                (for [[id {:keys [style runs pos]}] (bond-query-layouts document)
                      :let [bond (get-in document [:bonds id])
                            data (cond-> {} (:query-order bond) (assoc :data-bond-query-order id)
                                            (:topology bond) (assoc :data-bond-topology id)
                                            (visible-reacting-centre? bond) (assoc :data-reaction-center id))]]
                  [[:bonds id] (with-meta (update (typography/text style {} runs pos) 1 merge data)
                                 {:key (str "bond-query" id)})])
                (for [[id {:keys [style runs pos]}] number]
                  [[:nodes id] (with-meta (assoc-in (typography/text style {} runs pos) [1 :data-atom-number] id)
                                 {:key (str "number" id)})])
                (for [[id {:keys [style runs pos]}] query
                      :let [node (get-in document [:nodes id])
                            attrs (cond-> {} (:ring-bond-count node) (assoc :data-atom-ring-query id)
                                             (:unsaturation node) (assoc :data-atom-unsaturation id)
                                             (:substitution-count node) (assoc :data-atom-substitution id)
                                             (:hydrogen-query node) (assoc :data-atom-hydrogen-query id))]]
                  [[:nodes id] (with-meta (update (typography/text style {} runs pos) 1 merge attrs)
                                 {:key (str "atom-query" id)})])
                (for [[id obj] (sort-by key (:objects document))
                      :when (not= id omit-caption)
                      :let [shape (if-let [colour (get arrow-highlights id)]
                                    (let [[_ paths] (arrows/render obj (assoc (style document obj) :color colour))]
                                      [:g {:data-highlight-arrow id} paths])
                                    (object document id prefix))]
                      :when shape]
                  [[:objects id] (with-meta shape {:key (str "o" id) ::layer (get layers id 0)})]))
        shapes (if ordered? (sort-by #(z-order document (first %)) shapes) shapes)
        loose-fills (for [[item shapes] fills :when (= :ring-fills (first item)) shape shapes] [item shape])
        shapes (concat loose-fills shapes)
        shapes (if (or (seq layers) (seq bands))
                 (sort-by #(paint-position layers bands (first %)) shapes) shapes)
        shapes (if index-items?
                 (map (fn [[item shape]] [item (vary-meta shape assoc ::item item)]) shapes) shapes)]
    (if-let [groups (not-empty (:groups document))]
      (grouped-shapes groups shapes fills (:group-opacity document))
      (map second shapes))))

(defonce ^:private paint-order-cache (js/WeakMap.))

(defn- ring-fill-owner [document layers]
  (when (and (seq (:groups document)) (or (some neg? (vals layers)) (seq (:group-opacity document))))
    (let [parents (groups/parent-index (:groups document))
          with-backdrops (into #{} (mapcat (fn [[id layer]]
                                             (when (neg? layer) (groups/parent-chain parents [:objects id])))) layers)
          owners (into with-backdrops (map #(vector :groups %)) (keys (:group-opacity document)))]
      (when (seq owners)
        (fn [face]
          (when-let [group (groups/common-parent parents (map #(vector :nodes %) face))]
            (when (some owners (cons group (groups/parent-chain parents group))) group)))))))

(defn- painted-items [document layers bands fill-owner]
  ;; A group takes the depth of its first visible member and paints its children together.
  (letfn [(items [shape]
            (if-let [item (::item (meta shape))]
              [item]
              (when (get-in shape [1 :data-group-id])
                (mapcat items (nth shape 2)))))
          (fill-marker [item]
            (let [target (if (= :groups (first item)) [:ring-fills item] item)]
              [item [(with-meta [:g] {::item target})]]))]
    ;; Index where a fill would be painted even when the face has no colour yet.
    (let [fill-items (concat (map #(vector :ring-fills %) (conj (set (vals bands)) nil))
                             (when fill-owner (map #(vector :groups %) (keys (:groups document)))))
          fills (into {} (map fill-marker) fill-items)]
      (vec (mapcat items (painted-shapes document nil nil layers bands fills {:index-items? true}))))))

(defn- paint-order [document]
  (or (.get paint-order-cache document)
      (let [layers (m/artwork-layers document)
            bands (m/paint-bands document)
            fill-owner (ring-fill-owner document layers)
            items (when (or (seq bands) (seq (:groups document)) (uses-z-order? document))
                    (painted-items document layers bands fill-owner))
            depths (when items (zipmap items (range)))
            junctions (when depths
                        (reduce-kv (fn [rank id {:keys [nodes]}]
                                     (if-let [depth (depths [:bonds id])]
                                       (reduce #(update %1 %2 (fnil max -1) depth) rank nodes) rank))
                                   {} (:bonds document)))
            ids (if items
                  (keep (fn [[kind id]] (when (= kind :objects) id)) items)
                  (sort-by #(vector (get layers % 0) %) (keys (:objects document))))
            order {:objects (vec ids) :depths depths :junctions junctions :layers layers :bands bands :fill-owner fill-owner}]
        (.set paint-order-cache document order)
        order)))

(defn object-paint-order [document]
  (:objects (paint-order document)))

(defn- fill-position [bands owner face]
  (or (when owner (owner face)) [:ring-fills (bands [:nodes (first face)])]))

(defn ring-fill-item [document face]
  (let [{:keys [bands fill-owner]} (paint-order document)
        item (fill-position bands fill-owner face)]
    (if (= :groups (first item)) [:ring-fills item] item)))

(defn object-above? [document id [kind other :as item]]
  (let [{:keys [depths junctions layers bands]} (paint-order document)]
    (if depths
      (let [depth (get depths item (when (= kind :nodes) (junctions other)))]
        (if (and (nil? depth) (seq bands))
          (pos? (compare (paint-position layers bands [:objects id]) (paint-position layers bands item)))
          (> (get depths [:objects id] -1) (or depth -1))))
      (let [layer (get layers id 0)]
        (if (= kind :objects)
          (pos? (compare [layer id] [(get layers other 0) other]))
          (not (neg? layer)))))))

(defn- ring-fill-shapes [document layers bands]
  (let [owner (ring-fill-owner document layers)]
    (reduce (fn [by-group {:keys [face colour] polygon :points}]
              (update by-group (fill-position bands owner face) (fnil conj [])
                      (with-meta [:polygon {:points (points polygon) :fill colour :data-ring-fill true}]
                        {:key (str "fill" face)})))
            {} (ring-fills/layers document))))

(defn structure [document & [base prefix options]]
  (let [layers (m/artwork-layers document)
        bands (m/paint-bands document)
        fills (ring-fill-shapes document layers bands)]
    [:g {:shape-rendering "geometricPrecision"}
     (painted-shapes document base prefix layers bands fills options)
     (for [{:keys [query-bonds]} (:alternative-definitions document)
           [id order] (sort-by key query-bonds)]
       ^{:key id} [:g (query-rank-marks document id order)])
     (for [definition (:alternative-definitions document)
           :let [frame (alternative-frame document definition nil)] :when frame]
       (with-meta frame {:key (:title definition)}))]))

(defn bounds
  ([document] (bounds document (keys (:nodes document)) (keys (:objects document))))
  ([document atom-ids object-ids]
   (bounds document atom-ids object-ids shapes/corners))
  ([document atom-ids object-ids embedded-points]
   (let [annotations (when (seq atom-ids) (stereo-label-layouts document))
         {:keys [number query]} (when (seq atom-ids) (atom-note-layouts document))
         descriptors (when (seq atom-ids) (cip-label-layouts document))
         bond-queries (when (seq atom-ids) (bond-query-layouts document))
         included-atoms (when (or (seq descriptors) (seq bond-queries)) (set atom-ids))
         query-ranks (when (seq atom-ids)
                       (let [ids (set atom-ids)]
                         (for [{:keys [query-bonds]} (:alternative-definitions document)
                               [id order] query-bonds :when (ids id)
                               rank (query-rank-layout document id order)]
                           rank)))
         definitions (when (and (seq atom-ids) (seq (:alternative-definitions document)))
                       (let [captions (set (map #(vector :objects %) object-ids))]
                         (filter #(captions (:title %)) (:alternative-definitions document))))
         ps (concat (mapcat (fn [id]
                              (let [{:keys [pos] :as node} (get-in document [:nodes id])]
                                (cond
                                  (m/attachment-point? node)
                                  (let [d attachment-radius] [(v/translate pos [(- d) (- d)]) (v/translate pos [d d])])
                                  (seq (atom-runs document id)) (:box (label-layout document id))
                                  :else [pos]))) atom-ids)
                    (for [definition definitions box (m/alternative-frames document definition)
                          :let [pad (/ (:line-width (style document definition)) 2)]
                          point (v/box-corners (mapv + box [(- pad) (- pad) pad pad]))] point)
                    (mapcat :box query-ranks)
                    (mapcat #(mapcat symbols/bounds (atom-symbols document %)) atom-ids)
                    (mapcat #(:box (annotations %)) (when annotations atom-ids))
                    (mapcat #(:box (number %)) (when number atom-ids))
                    (mapcat #(:box (query %)) (when query atom-ids))
                    (mapcat (fn [[[kind id] {:keys [box]}]]
                              (when (if (= :nodes kind) (included-atoms id)
                                      (every? included-atoms (get-in document [:bonds id :nodes])))
                                box)) descriptors)
                    (mapcat (fn [[id {:keys [box]}]]
                              (when (every? included-atoms (get-in document [:bonds id :nodes])) box))
                            bond-queries)
                    (mapcat (fn [id]
                              (let [object (get-in document [:objects id])
                                    s (style document object)]
                                (case (:kind object)
                                  :text (caption-corners document object)
                                  :plus (plus-corners object)
                                  :arrow (arrows/bounds-points object s)
                                  :bracket (concat (brackets/outline (brackets/geometry object))
                                                   (:box (bracket-label document id object s))
                                                   (:box (bracket-annotation document object)))
                                  :shape (shapes/bounds-points object s)
                                  (:svg-artwork :raster-artwork :math-formula) (embedded-points object)
                                  []))) object-ids))]
     (if (seq ps)
       (let [xs (map first ps) ys (map second ps)] [(apply min xs) (apply min ys) (apply max xs) (apply max ys)])
       [0 0 100 100]))))

(defn- path-ink-boxes [segments half-width]
  (for [segment segments i (range 8)
        :let [points (curves/bounds-points [(curves/section segment (/ i 8) (/ (inc i) 8))])
              [l t r b] (v/points-box points)]]
    [(- l half-width) (- t half-width) (+ r half-width) (+ b half-width)]))

(defn- arrow-ink-boxes [object style]
  (let [{:keys [shafts heads decoration]} (arrows/layout object style)
        stroke (/ (if (= :bold (:line-type object)) (:bold-width style) (:line-width style)) 2)]
    (path-ink-boxes (mapcat identity (concat (map :path shafts) (map :contour heads) decoration)) stroke)))

(defn- frame-ink-boxes [object]
  (let [corners (shapes/corners object)
        [l _ r _ :as box] (v/points-box corners)]
    (if (every? (set (v/box-corners box)) corners)
      [box]
      ;; Use narrow strips of a turned frame so its empty corners stay clear.
      (let [cuts (sort (into (set (map first corners))
                            (map #(+ l (* (- r l) (/ % 8)))) (range 1 8)))]
        (keep (fn [[a b]]
                (some-> corners
                        (crossings/clip-half-plane #(- (first %) a))
                        (crossings/clip-half-plane #(- b (first %)))
                        v/points-box))
              (partition 2 1 cuts))))))

(defn object-ink-boxes [document id]
  (let [{:keys [kind] :as object} (get-in document [:objects id])
        s (style document object)]
    (cond
      (= :arrow kind) (arrow-ink-boxes object s)
      (artwork/embedded? object) (frame-ink-boxes object)
      (and (= :shape kind) (not (shapes/filled? object)))
      (mapcat #(path-ink-boxes % (/ (shapes/stroke-width object s) 2)) (shapes/contours object s))
      (#{:shape :text :plus :bracket} kind) [(bounds document [] [id])])))

(defn- paint-region [points]
  (let [edges (v/polygon-edges points)]
    {:box (v/points-box points) :contours [points] :edges edges
     :boundary (mapv #(vector % (v/segment-box % 0)) edges)}))

(defonce ^:private arrow-ink-cache (js/WeakMap.))

(defn arrow-paint-regions [document arrow]
  (let [s (style document arrow)
        cached (.get arrow-ink-cache arrow)]
    (if (= s (:style cached))
      (:regions cached)
      (let [regions (for [part (arrows/sampled-ink-paths arrow s)
                          points (stroke/paint-polygons part)]
                      (paint-region points))]
        (.set arrow-ink-cache arrow {:style s :regions regions})
        regions))))

(defn arrow-overlaps-label? [document arrow atom]
  (overlaps-label? (mapcat :contours (arrow-paint-regions document arrow))
                   (label-glyphs document atom nil)))

(defonce ^:private shape-ink-cache (js/WeakMap.))

(defn shape-paint-regions [document shape]
  (let [s (style document shape)
        cached (.get shape-ink-cache shape)]
    (if (= s (:style cached))
      (:regions cached)
      (let [[_ attrs] (shapes/artwork shape s)
            outlines (shapes/contours shape s)
            paint {:closed? true :attrs attrs :dash-length (when (:stroke-dasharray attrs) (:hash-spacing s))}
            parts (cond-> (mapv #(vector % paint) outlines)
                    (and (:doubled? shape) (shapes/filled? shape))
                    (conj [(shapes/fill-path shape outlines) {:closed? true :attrs {:fill (:color s)}}]))
            regions (into []
                          (comp (mapcat (fn [[path paint]]
                                          (let [points (if (and (= :rectangle (:shape shape)) (empty? (:beziers shape))
                                                                (not (pos? (:corner-radius shape 0))))
                                                         (mapv first path)
                                                         (vec (dedupe (butlast (curves/samples path)))))]
                                            (stroke/paint-polygons (assoc paint :points points)))))
                                (map paint-region))
                          parts)]
        (.set shape-ink-cache shape {:style s :regions regions})
        regions))))

(defn painted-artwork-outline [{:keys [kind] :as object}]
  (case kind
    :svg-artwork (or (raster-ink/painted-outline object) (svg-artwork/painted-outline object))
    :math-formula (svg-artwork/painted-outline object)
    :raster-artwork (raster-ink/painted-outline object)
    nil))

(defn object-ink-regions [document id]
  (let [{:keys [kind] :as object} (get-in document [:objects id])]
    (case kind
      :shape (shape-paint-regions document object)
      :text (mapv paint-region (caption-line-corners document object))
      :bracket (let [{:keys [polyline curves]} (brackets/geometry object)
                     ink (style document object)
                     path (or polyline (curves/samples curves))
                     labels (keep :box [(bracket-label document id object ink) (bracket-annotation document object)])
                     body (when (next path) (crossings/stroke-outline path (:line-width ink)))]
                 (into (if (seq body) [(paint-region body)] [])
                       (map #(hash-map :box (into [] cat %))) labels))
      (if-some [{:keys [box rectangles] :as outline} (painted-artwork-outline object)]
        (cond
          (seq rectangles) (mapv #(hash-map :box %) rectangles)
          box [outline])
        (mapv #(hash-map :box %) (object-ink-boxes document id))))))

(defn plus-paint-regions [document mark]
  (for [line (rest (plus-artwork mark (style document mark)))
        [_ points] (crossings/ink line true)]
    (paint-region points)))

(defn bond-shape-regions [shape]
  (for [primitive (bond-primitives shape)
        [paint points] (crossings/ink primitive true)
        :when (and paint (not= paint "none") (seq points))]
    (paint-region points)))

(defn bond-paint-regions
  ([document id] (bond-shape-regions (bond document id)))
  ([document id base] (bond-shape-regions (get-in (bond-layout document base) [:shapes id]))))

(defn- axes-contact? [[a b :as axis] [c d :as other] reach]
  (or (crossings/crossing-point [axis other])
      (< (min (v/distance-line-section a b c) (v/distance-line-section a b d)
              (v/distance-line-section c d a) (v/distance-line-section c d b))
         reach)))

(defn- outline-contact? [{:keys [axis radius box]} {:keys [edges boundary]}]
  (let [points (or axis [(subvec box 0 2)])]
    (or (some #(v/inside-polygon? edges %) points)
        (some (fn [[[a b :as edge] extent]]
                (and (v/boxes-intersect? box extent)
                     (if axis
                       (axes-contact? axis edge (max radius 1e-8))
                       (v/segment-intersects-box? a b box))))
              boundary))))

(defn- outlines-contact? [{:keys [box boundary contours] :as region} other]
  (let [other-box (:box other)
        nearby (filterv #(v/boxes-intersect? box (second %)) (:boundary other))
        contains-contour? (fn [{:keys [box edges]} contours]
                            (some (fn [[[x y :as point]]]
                                    (and (v/boxes-intersect? box [x y x y])
                                         (v/inside-polygon? edges point)))
                                  contours))]
    (or (some (fn [[edge extent]]
                (and (v/boxes-intersect? extent other-box)
                     (some (fn [[other-edge other-extent]]
                             (and (v/boxes-intersect? extent other-extent)
                                  (axes-contact? edge other-edge 1e-8)))
                           nearby)))
              boundary)
        ;; Without a boundary crossing, one point from each contour suffices.
        (contains-contour? other contours)
        (contains-contour? region (:contours other)))))

(defn ink-contact?
  "Test for contact between strokes, boxes or filled outlines."
  [{:keys [axis radius box edges] :as ink}
   {other-axis :axis other-radius :radius other-box :box :as obstacle}]
  (and box other-box (v/boxes-intersect? box other-box)
       (cond
         (and edges (:edges obstacle)) (outlines-contact? ink obstacle)
         (:edges obstacle) (outline-contact? ink obstacle)
         edges (outline-contact? obstacle ink)
         (and axis other-axis) (axes-contact? axis other-axis (+ radius other-radius))
         axis (v/stroke-intersects-box? axis radius other-box)
         other-axis (v/stroke-intersects-box? other-axis other-radius box)
         :else true)))

(defn painted-obstacle [regions]
  (let [ink (vec regions)]
    (when (seq ink)
      {:ink ink :bounds (v/points-box (mapcat (comp v/box-corners :box) ink))})))

(defn ink-overlap?
  "Check the shared area of two filled outlines or boxes. Their edges may touch."
  [{[left top right bottom :as box] :box contours :contours :as first-region}
   {[other-left other-top other-right other-bottom :as other-box] :box other-contours :contours :as second-region}]
  (and (> (- (min right other-right) (max left other-left)) 1e-8)
       (> (- (min bottom other-bottom) (max top other-top)) 1e-8)
       (or (not (or contours other-contours))
           (and (ink-contact? first-region second-region)
                (polygon/areas-overlap? (or contours [(v/box-corners box)])
                                        (or other-contours [(v/box-corners other-box)]))))))

(defn arrow-obstacle [document arrow]
  (painted-obstacle (arrow-paint-regions document arrow)))

(defonce ^:private arrow-obstacle-cache (js/WeakMap.))

(defn arrow-obstacles [document]
  (or (.get arrow-obstacle-cache document)
      (let [obstacles (into {}
                            (for [[id arrow] (:objects document)
                                  :when (= :arrow (:kind arrow))
                                  :let [obstacle (arrow-obstacle document arrow)]
                                  :when obstacle]
                              [id obstacle]))]
        (.set arrow-obstacle-cache document obstacles)
        obstacles)))

(defn paint-contacts
  ([paint obstacles] (paint-contacts paint obstacles ink-contact?))
  ([paint obstacles contact?]
   (into #{} (keep (fn [[id {:keys [ink bounds]}]]
                     (when (some (fn [part]
                                   (and (v/boxes-intersect? (:box part) bounds)
                                        (some #(contact? part %) ink))) paint)
                       id))) obstacles)))

(defn arrow-participant-atoms [document anchors]
  (into #{} (mapcat #(m/component document %))
        (m/selection-nodes document (map :item (vals anchors)))))

(defn mechanism-arrow-contact [document marks attached]
  (into #{}
        (keep (fn [[id {:keys [anchors] :as arrow}]]
                ;; A placement preview can omit the moving end of an arrow.
                (when (and anchors
                           (every? (fn [end]
                                     (when-let [item (get-in anchors [end :item])]
                                       (get-in document item)))
                                   [:from :to])
                           (let [regions (arrow-paint-regions document arrow)]
                             (some (fn [mark] (some #(ink-contact? mark %) regions)) marks))
                           ;; An arrow may intentionally cross its own molecule.
                           (not (and (seq attached) (some (arrow-participant-atoms document anchors) attached))))
                  id)))
        (:objects document)))

(defonce ^:private foreground-ink-cache (js/WeakMap.))

(defn- foreground-ink [document]
  (let [revision (raster-ink/revision)
        cached (.get foreground-ink-cache document)]
    (if (= revision (:revision cached))
      (:ink cached)
      (let [ink (into {}
                      (for [[id object] (:objects document)
                            :when (and (m/layerable-artwork? object) (not (m/background-artwork? document id)))]
                        [id (object-ink-regions document id)]))]
        (.set foreground-ink-cache document {:revision revision :ink ink})
        ink))))

(defn foreground-artwork-contact
  ([document marks] (foreground-artwork-contact document marks (constantly true)))
  ([document marks include?]
   (when-let [ink (not-empty (foreground-ink document))]
     (into #{}
           (keep (fn [[id regions]]
                   (when (and (include? (get-in document [:objects id]))
                              (some (fn [mark] (some #(ink-contact? mark %) regions)) marks))
                     id)))
           ink))))

(defn- stroke-region [[axis radius]]
  {:axis axis :radius radius :box (v/segment-box axis radius)})

(defn mechanism-arrows-across [document strokes attached]
  (mechanism-arrow-contact document (map stroke-region strokes) attached))

(defn- label-contact-box [document id]
  (when (seq (atom-runs document id))
    (let [[a b] (:box (label-layout document id))]
      (into a b))))

(defonce ^:private label-contact-indexes (js/WeakMap.))

(defn- label-contact-index [document]
  (or (.get label-contact-indexes document)
      (let [index (pick-bounds/index second
                     (for [id (keys (:nodes document))
                           :let [box (label-contact-box document id)] :when box]
                       [id box]))]
        (.set label-contact-indexes document index)
        index)))

(defn atom-label-contact
  ([document marks attached]
   (let [index (label-contact-index document)]
     (into #{}
           (for [{:keys [box] :as mark} marks :when box
                 [id bounds] (pick-bounds/overlapping index box)
                 :when (and (not (attached id)) (ink-contact? mark {:box bounds}))]
             id))))
  ([document marks attached ids]
   (into #{}
         (for [id ids
               :when (not (attached id))
               :let [box (label-contact-box document id)]
               :when (and box (some #(ink-contact? % {:box box}) marks))]
           id))))

(defn atom-labels-across [document strokes attached]
  (atom-label-contact document (mapv stroke-region strokes) attached))

(defn foreground-artwork-across
  ([document axes radius]
   (foreground-artwork-across document (map #(vector % radius) axes)))
  ([document strokes]
   (foreground-artwork-contact document (map stroke-region strokes))))

(defonce ^:private bond-ink-boxes (js/WeakMap.))

(defn bond-ink-box [shape]
  (when shape
    (if (.has bond-ink-boxes shape)
      (.get bond-ink-boxes shape)
      (let [primitives (if (= :g (first shape)) (bond-primitives shape) [shape])
            points (for [primitive primitives
                         [paint points] (crossings/ink primitive true)
                         :when (and paint (not= "none" paint))
                         point points]
                     point)
            box (when (seq points) (v/points-box points))]
        (.set bond-ink-boxes shape box)
        box))))

(defn bond-ink-contact
  ([document marks excluded-atoms] (bond-ink-contact document marks excluded-atoms (keys (:bonds document)) nil))
  ([document marks excluded-atoms ids base]
   (bond-ink-contact document marks excluded-atoms ids base nil))
  ([document marks excluded-atoms ids base {:keys [ignore-gaps?]}]
   (let [shapes (delay ((if ignore-gaps? :shapes :bonds) (bond-layout document base)))]
     (into #{}
           (for [id ids
                 :when (not-any? excluded-atoms (get-in document [:bonds id :nodes]))
                 :let [shape (get @shapes id) box (bond-ink-box shape)]
                 :when box
                 :let [nearby (filter #(v/boxes-intersect? box (:box %)) marks)]
                 :when (and (seq nearby)
                            (some (fn [stroke] (some #(ink-contact? stroke %) nearby))
                                  (bond-shape-regions shape)))]
             id)))))

(defn- painted-artwork-points [object]
  (or (some-> (painted-artwork-outline object) :box v/box-corners)
      (shapes/corners object)))

(defn bounds-with-bond-ink
  "Arrangement bounds for complete molecules and drawing objects, including painted joins and artwork."
  [document atom-ids object-ids bond-ids base & [{:keys [crossing-gaps?] :or {crossing-gaps? true}}]]
  (let [box (bounds document atom-ids object-ids painted-artwork-points)]
    (if (seq bond-ids)
      (let [{:keys [atoms bonds shapes]} (bond-layout document base)
            ink (if crossing-gaps? bonds shapes)
            strokes (keep #(bond-ink-box (ink %)) bond-ids)
            joins (keep #(bond-ink-box (first (atoms %))) atom-ids)]
        (v/points-box (mapcat v/box-corners (cons box (concat strokes joins)))))
      box)))

(defn export-frame [document]
  (let [[left top right bottom] (bounds document)
        padding (max 4 (* 3 (get-in document [:style :line-width] 1)))]
    {:left (- left padding) :top (- top padding)
     :width (+ (- right left) (* 2 padding))
     :height (+ (- bottom top) (* 2 padding))}))

(defn embedded-artwork-items [document]
  (into #{} (keep (fn [[id object]] (when (artwork/embedded? object) [:objects id]))) (:objects document)))

(defn embedded-artwork-omission [document]
  (when (seq (embedded-artwork-items document))
    ["This format omits embedded artwork. Save SVG for the complete drawing."]))

(defn with-artwork-placeholders [document]
  (if (seq (embedded-artwork-items document))
    (update document :objects update-vals
            (fn [object]
              (if (artwork/embedded? object)
                (assoc (select-keys object [:center :major :minor :z-order :layer])
                       :kind :shape :shape :rectangle :dashed? true
                       :style {:color "#7A8586" :line-width 0.65})
                object)))
    document))

(defn artwork-placeholder-notice [document]
  (when (seq (embedded-artwork-items document))
    ["ChemDraw shows embedded artwork as dashed frames. Save SVG for the complete drawing."]))

(defn chemdraw-opacity-notice [document]
  (when (seq (:group-opacity document))
    ["ChemDraw shows translucent groups at full opacity. Save SVG to preserve their appearance."]))

(defn artwork-warnings [document]
  (let [depictions (keep :bracket-members (vals (:objects document)))]
    (cond-> []
      (some (fn [{:keys [feature items unrendered-brackets?]}]
              (and (= :bracketed-group feature)
                   (or unrendered-brackets? (not-any? #(every? % items) depictions)))) (:warnings document))
      (conj "The vector artwork omits some repeat brackets. CDX and CDXML retain complete repeat units.")
      (some #(= :unsupported-graphic (:kind %)) (:warnings document))
      (conj "The vector artwork omits unsupported graphics retained in the ChemDraw source.")
      (some #(and (shapes/filled? %) (= :hatched (:fill-effect %))) (vals (:objects document)))
      (conj "Vector artwork approximates hatched ChemDraw fills. CDX and CDXML preserve the hatch setting.")
      (some :doubled? (vals (:objects document)))
      (conj "Doubled curves use a transparent gap in vector artwork. CDX and CDXML retain the curve settings.")
      (some #(= :unsupported-curve-style (:kind %)) (:warnings document))
      (conj "The vector artwork approximates some native closed-curve styles. CDX and CDXML retain the source styling."))))
