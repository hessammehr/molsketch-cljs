(ns molsketch-cljs.caption-input
  "A canvas-anchored text field. The document owns runs and the browser owns the caret."
  (:require ["react" :as react]
            [clojure.string :as str]
            [molsketch-cljs.caption-clipboard :as clipboard]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.typography :as typography]))

(def ^:private empty-line "\u200b")

(defn- without-empty-line [text] (str/replace text empty-line ""))

(defn- offset [input node index]
  (let [range (.createRange (.-ownerDocument input))]
    (.selectNodeContents range input)
    (.setEnd range node index)
    (count (without-empty-line (.toString range)))))

(defn- offset-at [input x y]
  (let [^js document (.-ownerDocument input)
        position (when (.-caretPositionFromPoint document) (.caretPositionFromPoint document x y))
        range (when (and (nil? position) (.-caretRangeFromPoint document)) (.caretRangeFromPoint document x y))
        [node index] (if position [(.-offsetNode position) (.-offset position)]
                         (when range [(.-startContainer range) (.-startOffset range)]))]
    (when (and node (.contains input node))
      (offset input node index))))

(defn selection [input]
  (when input
    (let [selection (.getSelection (.-ownerDocument input))
          anchor (.-anchorNode selection)
          focus (.-focusNode selection)]
      (when (and (.contains input anchor) (.contains input focus))
        [(offset input anchor (.-anchorOffset selection)) (offset input focus (.-focusOffset selection))]))))

(defn- text-point [input offset]
  (let [walker (.createTreeWalker (.-ownerDocument input) input 4)]
    (loop [offset offset, last-node input, last-index 0]
      (if-let [node (.nextNode walker)]
        (let [length (.-length node)]
          (if (< offset length) [node offset] (recur (- offset length) node length)))
        [last-node last-index]))))

(defn select! [input [anchor focus]]
  (let [[anchor-node anchor-index] (text-point input anchor)
        [focus-node focus-index] (text-point input focus)]
    (.setBaseAndExtent (.getSelection (.-ownerDocument input)) anchor-node anchor-index focus-node focus-index)))

(defn- span [document style zoom run]
  (let [span (.createElement document "span")
        {:keys [family bold? italic?]} (typography/font style run)
        [{:keys [y size]}] (:runs (typography/layout style [(assoc run :text "H")]))
        declaration (.-style span)]
    (set! (.-fontFamily declaration) (str family ", Arial, sans-serif"))
    (set! (.-fontSize declaration) (str (* zoom size) "px"))
    (set! (.-fontWeight declaration) (if bold? "bold" "normal"))
    (set! (.-fontStyle declaration) (if italic? "italic" "normal"))
    (set! (.-lineHeight declaration) "0")
    (set! (.-verticalAlign declaration) (str (* (- zoom) y) "px"))
    (when-let [color (or (:color run) (:color style))]
      (set! (.-color declaration) color))
    (when (pos? (bit-and 4 (:face run 0)))
      (set! (.-textDecoration declaration) "underline"))
    (.setAttribute span "data-text-face" (str (:face run 0)))
    (set! (.-textContent span) (:text (captions/chemical-charge-glyph run)))
    span))

(defn- paint! [input runs style zoom range]
  (let [document (.-ownerDocument input)
        content (.createDocumentFragment document)
        variable? (= :variable (:line-spacing style))]
    (if variable?
      (let [{:keys [baselines line-height]} (typography/layout style runs)
            ;; Keep native editable text and its line breaks. Move each row's ink
            ;; and caret together by the difference from its uniform CSS baseline.
            append! (fn [run line]
                      (let [node (span document style zoom run)
                            offset (* zoom (- (baselines line) (* line line-height)))]
                        (when-not (zero? offset)
                          (set! (.. node -style -position) "relative")
                          (set! (.. node -style -top) (str offset "px")))
                        (.appendChild content node)))]
        (reduce (fn [line run]
                  (if (typography/line-break? run)
                    (do (.appendChild content (.createTextNode document (:text run))) (inc line))
                    (do (append! run line) line)))
                0 (typography/split-lines runs))
        (when (.endsWith (captions/text runs) "\n")
          (append! {:text empty-line} (dec (count baselines)))))
      (doseq [run runs] (.appendChild content (span document style zoom run))))
    ;; A caret at the start of a trailing blank line needs an in-flow glyph.
    (when (and (not variable?) (.endsWith (captions/text runs) "\n"))
      (.appendChild content (.createTextNode document empty-line)))
    (.replaceChildren input content)
    (when range (select! input range))))

(defn field [^js props]
  (let [element (.-element props)
        runs (.-runs props)
        style (.-textStyle props)
        zoom (.-zoom props)
        on-change (.-onChange props)
        on-replace (.-onReplace props)
        on-move-text (.-onMoveText props)
        on-range-drag (.-onRangeDrag props)
        on-selection (.-onSelection props)
        on-navigate (.-onNavigate props)
        restore-range (.-restoreRange props)
        restored (react/useRef nil)
        before (react/useRef nil)
        pending (react/useRef nil)
        painted (react/useRef nil)
        composing (react/useRef false)
        dragged (react/useRef nil)
        ref! (react/useCallback #(reset! element %) #js [element])
        read-input! (fn [input]
                      (let [previous (.-current before)
                            next (selection input)]
                        (set! (.-current before) nil)
                        (set! (.-current painted) nil)
                        (set! (.-current pending) next)
                        (on-change (without-empty-line (.-innerText input)) {:before previous :after next})))
        copy! (fn [event cut?]
                (let [input (.-currentTarget event)]
                  (when-let [range (selection input)]
                    (when-let [selected (seq (captions/selected-runs runs range))]
                      (clipboard/write! (.-ownerDocument input) (.-clipboardData event) style selected)
                      (.preventDefault event)
                      (when cut? (on-replace range []))))))
        insert! (fn [input text]
                  (let [value (without-empty-line (.-innerText input))
                        [anchor focus :as range] (or (selection input) [(count value) (count value)])
                        start (min anchor focus)
                        end (max anchor focus)
                        text (clipboard/plain-text text)
                        caret (+ start (count text))
                        value (str (subs value 0 start) text (subs value end))]
                    (paint! input [{:text value}] style zoom [caret caret])
                    (set! (.-current painted) nil)
                    (set! (.-current pending) [caret caret])
                    (on-change value {:before range :after [caret caret]})))]
    (react/useLayoutEffect
     (fn []
       (let [input @element
             capture #(set! (.-current before) (selection input))]
         (.focus input #js {:preventScroll true})
         (.addEventListener input "beforeinput" capture)
         #(.removeEventListener input "beforeinput" capture)))
     #js [element])
    (react/useLayoutEffect
     (fn []
       (when-let [input @element]
         (let [signature [runs style zoom]
               restore (when-not (identical? restore-range (.-current restored)) (:range restore-range))]
           (when (and (not (.-current composing)) (or restore (not= signature (.-current painted))))
             (let [range (or restore (.-current pending) (selection input))]
               (set! (.-current pending) nil)
               (set! (.-current restored) restore-range)
               (set! (.-current painted) signature)
               (paint! input runs style zoom range)))))
       js/undefined)
     #js [runs style zoom element restore-range])
    (react/createElement
     "div"
     #js {:className "inline-entry caption-input" :ref ref! :role "textbox" :aria-multiline true
          :aria-label (.-label props) :style (.-entryStyle props)
          :contentEditable "plaintext-only" :spellCheck false :autoCapitalize "off"
          :onSelect #(when-let [range (selection (.-currentTarget %))] (on-selection range))
          :onPointerDown on-navigate
          :onCompositionStart #(set! (.-current composing) true)
          :onCompositionEnd #(do (set! (.-current composing) false) (read-input! (.-currentTarget %)))
          :onInput #(when-not (.-current composing) (read-input! (.-currentTarget %)))
          :onDragStart (fn [event]
                         (let [input (.-currentTarget event)
                               data (.-dataTransfer event)]
                           (when-let [range (selection input)]
                             (when-let [selected (seq (captions/selected-runs runs range))]
                               (set! (.-current dragged) {:range range :runs runs})
                               (set! (.-effectAllowed data) "copyMove")
                               (clipboard/write! (.-ownerDocument input) data style selected)
                               (on-range-drag range)))))
          :onDrop (fn [event]
                    (when-let [{:keys [range] start-runs :runs} (.-current dragged)]
                      ;; Move the styled runs in one edit instead of accepting separate native edits.
                      (.preventDefault event)
                      (.stopPropagation event)
                      (set! (.-current dragged) nil)
                      (when (= start-runs runs)
                        (when-let [target (offset-at (.-currentTarget event) (.-clientX event) (.-clientY event))]
                          (on-move-text range target (= "copy" (.. event -dataTransfer -dropEffect)))))))
          :onDragEnd (fn [_]
                       (set! (.-current dragged) nil)
                       (on-range-drag nil))
          :onCopy #(copy! % false)
          :onCut #(copy! % true)
          :onPaste (fn [event]
                     (let [input (.-currentTarget event)
                           data (.-clipboardData event)
                           text (not-empty (.getData data "text/plain"))
                           html (.getData data "text/html")
                           styled (clipboard/read-runs (.-ownerDocument input) html (some-> text clipboard/plain-text))
                           range (or (selection input) (let [end (count (captions/text runs))] [end end]))]
                       (cond
                         styled (do (.preventDefault event) (on-replace range styled))
                         text (do (.preventDefault event) (insert! input text)))))
          :onKeyDown (fn [^js event]
                       (when-not (.-isComposing (.-nativeEvent event))
                         (let [key (.-key event)]
                           (when (#{"ArrowLeft" "ArrowRight" "ArrowUp" "ArrowDown" "Home" "End" "PageUp" "PageDown"} key)
                             (on-navigate event))
                           (when (and (= "Enter" key) (not (or (.-ctrlKey event) (.-metaKey event)))
                                      (or (.-shiftKey event) (not ((.-submitOnEnter props)))))
                             (.preventDefault event)
                             (.stopPropagation event)
                             (insert! (.-currentTarget event) "\n")))))})))
