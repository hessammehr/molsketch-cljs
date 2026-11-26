(ns molsketch-cljs.shortcuts
  (:require [clojure.string :as str]))

(def ^:private primary-atom-keys
  {"b" :Br "B" :B "c" :C "C" :Cl "d" :D "f" :F "h" :H "i" :I "k" :K
   "n" :N "N" :Na "o" :O "p" :P "s" :S "S" :Si})

(def ^:private atom-keys (merge primary-atom-keys {"l" :Cl "w" :N "q" :O}))

(def atom-key-labels
  (into {} (map (fn [[key element]]
                  [element (if (= key (str/upper-case key)) (str "Shift+" key) (str/upper-case key))]))
        primary-atom-keys))

(defn atom-element [key shift?]
  (atom-keys (if shift? (str/upper-case key) (str/lower-case key))))

(defn drawing-key [key code alt?]
  ;; Option can replace a number's key value with a character on macOS.
  (or (when alt? (second (re-matches #"(?:Digit|Numpad)([0-39])" (or code ""))))
      key))

(defn bond-properties [key shift?]
  (case (str/lower-case key)
    ("1" "2" "3") {:order (js/parseInt key) :display :solid}
    "w" {:order 1 :display (if shift? :wedge-end :wedge)}
    "h" {:order 1 :display (if shift? :hash-end :hash)}
    nil))

(defn double-side [key]
  ({"l" -1 "r" 1 "c" 0} (str/lower-case key)))

(defn charge-delta [key]
  (case key ("+" "=") 1 ("-" "−") -1 nil))

(def ^:private groups
  [["Draw"
    [["Bond, double, triple" "B / 2 / 3"]
     ["Wedge / hashed wedge" "W / H"]
     ["Chain" "J"]
     ["Rings of 4–8 atoms" "4 / 5 / 6 / 7 / 8"]
     ["Alternating ring" "Shift + 4 / Shift + 5 / Shift + 6 / Shift + 7 / Shift + 8"]
     ["Template library" "Shift + T"]
     ["Connect two atoms through a bridge" "Shift + B"]
     ["Choose element while drawing a bridge" "C / N / O / S"]
     ["Straight / equilibrium arrow" "A / Shift + A"]
     ["Curved arrow / fishhook" "Q / Shift + Q"]
     ["Draw an arrow without 15° angle snapping" "Alt or ⌘/Ctrl + drag"]
     ["Bypass arrow bend snap while dragging" "⌘/Ctrl"]
     ["Place or edit a math formula" "Alt + T"]]]
   ["Point at an atom"
    [["Carbon, nitrogen, oxygen, phosphorus, sulfur" "C / N / O / P / S"]
     ["Bromine, fluorine, iodine, chlorine" "B / F / I / Shift + C"]
     ["Hydrogen, deuterium, potassium" "H / D / K"]
     ["Boron, sodium, silicon" "Shift + B / Shift + N / Shift + S"]
     ["Chlorine, nitrogen, oxygen aliases" "L / W / Q"]
     ["Add a single bond" "0 / 1"]
     ["Sprout two bonds to make a branch" "9"]
     ["Adjust formal charge" "+ / −"]
     ["Cycle radical state" "."]
     ["Invert a stereocentre" "Shift + I"]]]
   ["Point at a bond or ring"
    [["Single, double, triple bond" "1 / 2 / 3"]
     ["Wedge / hashed wedge at the other end" "Shift + W / Shift + H"]
     ["Double bond left / right / centre" "L / R / C"]
     ["Fuse a six-membered ring to a bond" "9"]
     ["Edit an individual ring’s fill with Select" "Enter over the ring"]
     ["Edit a delocalisation circle with Select" "Shift + Enter over the ring"]
     ["Pick a colour with Ring fill" "Option/Alt + click"]
     ["Switch aromatic ring depiction" "M"]]]
   ["Selection and view"
    [["Select / lasso" "V / U"]
     ["Add or remove items with rectangle or lasso" "Shift / Option/Alt + drag from blank space"]
     ["Select molecule" "Double-click / Space"]
     ["Preview inversion of selected stereocentres" "Shift + I"]
     ["Edit stereo groups" "Option/Alt + S"]
     ["Options for an atom, bond, ring or object" "Right-click / Shift + F10 / Touch and hold"]
     ["Edit item under pointer" "Enter"]
     ["Edit selected bonds" "Enter over a selected bond / Edit menu"]
     ["Move between bond toolbar icons" "Left arrow / Right arrow"]
     ["Open the bond toolbar’s stroke or placement options" "Down arrow"]
     ["Toggle Bold in the bond editor" "B"]
     ["Place selected double strokes left / right / centre" "L / R / C"]
     ["Find structure" "⌘/Ctrl + F"]
     ["Delete selected or pointed item / eraser" "Delete / Shift + Delete"]
     ["Reshape an atom / duplicate a selection" "Option/Alt + drag"]
     ["Allow overlap when pivoting a bond or branch" "⌘/Ctrl + drag"]
     ["Group / ungroup" "⌘/Ctrl + G / ⌘/Ctrl + Shift + G"]
     ["Nudge selection, lone pair, charge or radical dot" "Arrow keys / Shift + Arrow keys for larger steps"]
     ["Exact position, rotation and scale" "Shift + D / Double-click rotate or scale handle"]
     ["Clean molecular geometry" "L"]
     ["Undo / redo" "⌘/Ctrl + Z / ⌘/Ctrl + Shift + Z"]
     ["Pan canvas before or during a drag" "Hold Space"]
     ["Fit drawing away from an atom / fit selection" "F / Shift + F"]
     ["Cancel or return to Select" "Esc"]]]
   ["Text and brackets"
    [["Edit text at the pointer" "T"]
     ["Place a caption at an atom with Text" "Alt + click"]
     ["Bold / italic in a caption" "⌘/Ctrl + B / ⌘/Ctrl + I"]
     ["Underline caption text" "⌘/Ctrl + U"]
     ["Subscript" "⌘/Ctrl + ="]
     ["Superscript" "⌘/Ctrl + Shift + ="]
     ["Apply caption" "⌘/Ctrl + Enter"]
     ["Edit atom label or type an atom list" "T"]
     ["Condense selection / expand abbreviation" "Shift + E / E"]
     ["Create or edit a structural repeat unit" "Shift + P"]
     ["Adjust overall charge on a bracket" "+ / −"]
     ["Toggle the transition-state mark on a bracket" "Shift + G"]]]
   ["Reactions"
    [["Select step / route over an arrow" "Space / Shift + Space"]
     ["Move a molecule without snapping its reaction arrow to 15°" "⌘/Ctrl + drag"]
     ["Edit reaction steps at an arrow" "R"]
     ["Link reactions from the layout" "Shift + R"]
     ["Extend reaction toward a product or precursor" "Alt + R"]
     ["Suggest roles in the step editor" "G"]
     ["Suggest atom maps in the step editor" "M / Shift + M"]
     ["Fit the active step in the reaction editor" "Shift + F"]
     ["Preview layout for a selected reaction" "Shift + L"]
     ["Arrange route in the step editor" "L"]]]
   ["Files and commands"
    [["Copy vector artwork" "⌘/Ctrl + C"]
     ["Copy as SMILES" "⌘/Ctrl + Shift + C"]
     ["Copy for ChemDraw" "⌘/Ctrl + Alt + C"]
     ["Paste and place" "⌘/Ctrl + Shift + V"]
     ["Match or restore the drawing style during placement" "Shift + M"]
     ["Insert SMILES or MOL" "⌘/Ctrl + K"]
     ["Preview a dropped molecule on an atom or bond" "Shift + drop"]
     ["Preview a dropped molecule or salt as a reaction reagent" "Shift + drop beside an arrow"]
     ["Reverse a template on the same fusion bond and side" "X"]
     ["Place freely during a join preview" "Alt"]
     ["Open drawing commands" "⌘/Ctrl + Shift + K"]
     ["Save drawing file" "⌘/Ctrl + S"]]]])

(def ^:private aliases
  {"⌘" "command" "cmd" "command" "ctrl" "command" "control" "command"
   "⌥" "alt" "option" "alt" "esc" "escape"})

(defn- terms [text]
  (map #(get aliases % %) (re-seq #"[a-z0-9]+|[⌘⌥‡+=−.<>\[\]]" (str/lower-case text))))

(def ^:private modifiers #{"command" "alt" "shift"})

(defn- key-terms [text]
  (let [tokens (terms (if (= "-" (str/trim text)) "−" text))]
    (if (next tokens) (remove #{"+"} tokens) tokens)))

(defn- matching-keys? [tokens keys]
  (let [combo (set tokens)]
    (some #(= combo (set (key-terms %))) (str/split keys #" / "))))

(defn- matching-words? [tokens text]
  (let [words (set (terms text))]
    (every? (fn [token]
              (if (= (count token) 1)
                (contains? words token)
                (some #(str/starts-with? % token) words)))
            tokens)))

(defn matching-groups [query]
  (let [tokens (key-terms query)
        key-query? (if (next tokens)
                     (and (every? modifiers (butlast tokens)) (not (modifiers (last tokens))))
                     (= 1 (count (first tokens))))]
    (if (str/blank? query)
      groups
      (for [[heading rows] groups
            :let [matches (filter (fn [[action keys]]
                                    (if key-query?
                                      (matching-keys? tokens keys)
                                      (and (seq tokens) (matching-words? tokens (str heading " " action " " keys)))))
                                  rows)]
            :when (seq matches)]
        [heading matches]))))
