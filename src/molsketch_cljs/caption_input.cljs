(ns molsketch-cljs.caption-input
  "A canvas-anchored text field. The document owns runs and the browser owns the caret."
  (:require ["react" :as react]
            [clojure.string :as str]
            [molsketch-cljs.caption-clipboard :as clipboard]
            [molsketch-cljs.captions :as captions]
            [molsketch-cljs.typography :as typography]))

(def ^:private empty-line "\u200b")

(defn- without-empty-line [text] (str/replace text empty-line ""))

(defn- field-text [input & [deleting?]]
  (let [value (.-innerText input)
        literal (.-textContent input)]
    ;; The browser may add a caret-only break after deleting a line's last glyph.
    (without-empty-line (if (and (or deleting? (empty? literal)) (= value (str literal "\n")))
                          literal value))))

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

(defn- reveal-caret! [input]
  (let [document (.-ownerDocument input)
        height (.-clientHeight input)]
    (when (and (identical? input (.-activeElement document))
               (< height (.-scrollHeight input))
               (str/blank? (.. input -style -transform)))
      (let [selection (.getSelection document)]
        (when (and (.-isCollapsed selection) (.contains input (.-focusNode selection)))
          (let [caret (.getBoundingClientRect (.getRangeAt selection 0))
                top (+ (.-top (.getBoundingClientRect input)) (.-clientTop input))
                bottom (+ top height)
                distance (cond
                           (< (.-top caret) top) (- (.-top caret) top)
                           (> (.-bottom caret) bottom) (- (.-bottom caret) bottom))]
            (when (and distance (pos? (.-height caret)))
              (set! (.-scrollTop input) (+ (.-scrollTop input) distance)))))))))

(defn- span [document style zoom run]
  (let [span (.createElement document "span")
        {:keys [family bold? italic?]} (typography/font style run)
        [{:keys [y size]}] (:runs (typography/layout style [(assoc run :text "H")]))
        declaration (.-style span)]
    (set! (.-fontFamily declaration) (typography/css-family family))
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

(defn- append-runs! [document parent runs append! protect-temperatures?]
  (let [temperatures (when protect-temperatures? (captions/temperature-ranges (captions/text runs)))]
    (loop [runs runs offset 0 ranges (seq temperatures)]
      (if-let [[start end] (first ranges)]
        (let [[prefix rest] (captions/split-runs runs (- start offset))
              [quantity remaining] (captions/split-runs rest (- end start))
              group (.createElement document "span")]
          ;; Keep the original spaces in the caret and clipboard text.
          (set! (.. group -style -whiteSpace) "pre")
          (run! #(append! parent %) prefix)
          (run! #(append! group %) quantity)
          (.appendChild parent group)
          (recur remaining end (next ranges)))
        (run! #(append! parent %) runs)))))

(defn- paint! [input runs style zoom range protect-temperatures?]
  (let [document (.-ownerDocument input)
        content (.createDocumentFragment document)
        variable? (= :variable (:line-spacing style))]
    (if variable?
      (let [{:keys [baselines line-height]} (typography/layout style runs)
            ;; Keep native editable text and its line breaks. Move each row's ink
            ;; and caret together by the difference from its uniform CSS baseline.
            append! (fn [line parent run]
                      (let [node (span document style zoom run)
                            offset (* zoom (- (baselines line) (* line line-height)))]
                        (when-not (zero? offset)
                          (set! (.. node -style -position) "relative")
                          (set! (.. node -style -top) (str offset "px")))
                        (.appendChild parent node)))]
        (reduce (fn [line group]
                  (if (typography/line-break? (first group))
                    (do (run! #(.appendChild content (.createTextNode document (:text %))) group)
                        (+ line (count group)))
                    (do (append-runs! document content group (partial append! line) protect-temperatures?)
                        line)))
                0 (partition-by typography/line-break? (typography/split-lines runs)))
        (when (.endsWith (captions/text runs) "\n")
          (append! (dec (count baselines)) content {:text empty-line})))
      (append-runs! document content runs #(.appendChild %1 (span document style zoom %2)) protect-temperatures?))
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
        protect-temperatures? (.-protectTemperatures props)
        restored (react/useRef nil)
        before (react/useRef nil)
        pending (react/useRef nil)
        painted (react/useRef nil)
        composing (react/useRef false)
        dragged (react/useRef nil)
        ref! (react/useCallback #(reset! element %) #js [element])
        read-input! (fn [^js event]
                      (let [input (.-currentTarget event)
                            deleting? (some-> (.. event -nativeEvent -inputType) (.startsWith "delete"))
                            previous (.-current before)
                            next (selection input)]
                        (set! (.-current before) nil)
                        (set! (.-current painted) nil)
                        (set! (.-current pending) next)
                        (on-change (field-text input deleting?) {:before previous :after next})))
        copy! (fn [event cut?]
                (let [input (.-currentTarget event)]
                  (when-let [range (selection input)]
                    (when-let [selected (seq (captions/selected-runs runs range))]
                      (clipboard/write! (.-ownerDocument input) (.-clipboardData event) style selected)
                      (.preventDefault event)
                      (when cut? (on-replace range []))))))
        insert! (fn [input text]
                  (let [value (field-text input)
                        [anchor focus :as range] (or (selection input) [(count value) (count value)])
                        start (min anchor focus)
                        end (max anchor focus)
                        text (clipboard/plain-text text)
                        caret (+ start (count text))
                        value (str (subs value 0 start) text (subs value end))]
                    (paint! input [{:text value}] style zoom [caret caret] protect-temperatures?)
                    (set! (.-current painted) nil)
                    (set! (.-current pending) [caret caret])
                    (on-change value {:before range :after [caret caret]})))]
    (react/useLayoutEffect
     (fn []
       (let [input @element
             document (.-ownerDocument input)
             capture #(when-not (.-current composing)
                        (set! (.-current before) (selection input)))
             report-selection #(when (and (identical? input (.-activeElement document))
                                          (not (.-current composing)))
                                  (when-let [range (selection input)] (on-selection range)))]
         (.focus input #js {:preventScroll true})
         (.addEventListener input "beforeinput" capture)
         ;; React 18's onSelect skips contentEditable="plaintext-only".
         (.addEventListener document "selectionchange" report-selection)
         (fn []
           (.removeEventListener input "beforeinput" capture)
           (.removeEventListener document "selectionchange" report-selection))))
     #js [element])
    (react/useLayoutEffect
     (fn []
       (when-let [input @element]
         (let [signature [runs style zoom protect-temperatures?]
               restore (when-not (identical? restore-range (.-current restored)) (:range restore-range))]
           (when (and (not (.-current composing)) (or restore (not= signature (.-current painted))))
             ;; Selection can change after input and before Reagent paints the runs.
             (let [range (or restore (selection input) (.-current pending))]
               (set! (.-current pending) nil)
               (set! (.-current restored) restore-range)
               (set! (.-current painted) signature)
               (paint! input runs style zoom range protect-temperatures?)
               (reveal-caret! input)))))
       js/undefined)
     #js [runs style zoom element restore-range protect-temperatures?])
    (react/createElement
     "div"
     #js {:className "inline-entry caption-input" :ref ref! :role "textbox" :aria-multiline true
          :aria-label (.-label props) :style (.-entryStyle props)
          :contentEditable "plaintext-only" :spellCheck false :autoCapitalize "off"
          :onPointerDown on-navigate
          :onCompositionStart (fn [event]
                                ;; The IME updates its own range as it replaces provisional text.
                                (set! (.-current before) (selection (.-currentTarget event)))
                                (set! (.-current composing) true))
          :onCompositionEnd #(do (set! (.-current composing) false) (read-input! %))
          :onInput #(when-not (.-current composing) (read-input! %))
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
                       (if (or (.-current composing) (.-isComposing (.-nativeEvent event)))
                         (.stopPropagation event)
                         (let [key (.-key event)
                               ^js input (.-currentTarget event)
                               command? (or (.-ctrlKey event) (.-metaKey event))]
                           (when (#{"ArrowLeft" "ArrowRight" "ArrowUp" "ArrowDown" "Home" "End" "PageUp" "PageDown"} key)
                             (on-navigate event))
                           (cond
                             (and (#{"Home" "End"} key) (not (or command? (.-altKey event))))
                             (let [^js range (.getSelection (.-ownerDocument input))]
                               ;; Some engines scroll the page on Home and End in editable text.
                               (when (some-> range .-modify)
                                 (.preventDefault event)
                                 (.modify range (if (.-shiftKey event) "extend" "move")
                                          (if (= "Home" key) "backward" "forward") "lineboundary")))

                             (and (= "Enter" key) (not command?)
                                  (or (.-shiftKey event) (not ((.-submitOnEnter props)))))
                             (do (.preventDefault event)
                                 (.stopPropagation event)
                                 (insert! input "\n"))))))})))
