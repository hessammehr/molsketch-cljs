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
  [[:draw "Draw"
    [["Bond, double, triple" "B / 2 / 3"]
     ["Wedge / hashed wedge" "W / H"]
     ["Chain" "J"]
     ["Rings of 4–8 atoms" "4 / 5 / 6 / 7 / 8"]
     ["Alternating ring" "Shift + 4 / Shift + 5 / Shift + 6 / Shift + 7 / Shift + 8"]
     ["Template library" "Shift + T"]
     ["Connect two atoms through a bridge" "Shift + B"]
     ["Set the element of the active bridge atom or all atoms" "C / N / O / S"]
     ["Straight / equilibrium arrow" "A / Shift + A"]
     ["Curved arrow / fishhook" "Q / Shift + Q"]
     ["Draw an arrow without 15° angle snapping" "Alt or ⌘/Ctrl + drag"]
     ["Bypass arrow bend snap while dragging" "⌘/Ctrl"]
     ["Place or edit a math formula" "Alt + T"]]]
   [:atom "Point at an atom"
    [["Carbon, nitrogen, oxygen, phosphorus, sulfur" "C / N / O / P / S"]
     ["Bromine, fluorine, iodine, chlorine" "B / F / I / Shift + C"]
     ["Hydrogen, deuterium, potassium" "H / D / K"]
     ["Boron, sodium, silicon" "Shift + B / Shift + N / Shift + S"]
     ["Chlorine, nitrogen, oxygen aliases" "L / W / Q"]
     ["Edit atom label or type an atom list" "T"]
     ["Add a single bond" "0 / 1"]
     ["Sprout two bonds to make a branch" "9"]
     ["Allow new bonds to overlap artwork" "Option/Alt + 0–3 or 9"
      ["Alt + 0" "Alt + 1" "Alt + 2" "Alt + 3" "Alt + 9"]]
     ["Adjust formal charge" "+ / −"]
     ["Cycle radical state" "."]
     ["Invert a stereocentre" "Shift + I"]
     ["Edit the stereo group at an unselected centre" "Option/Alt + S"]]]
   [:bond "Point at a bond or ring"
    [["Single, double, triple bond" "1 / 2 / 3"]
     ["Wedge / hashed wedge from the pointed end" "W / H"]
     ["Wedge / hashed wedge at the other end" "Shift + W / Shift + H"]
     ["Invert the centre at the wedge’s narrow end" "Shift + I"]
     ["Edit the stereo group at an unselected wedge’s narrow end" "Option/Alt + S"]
     ["Double bond left / right / centre" "L / R / C"]
     ["Fuse a six-membered ring to a bond" "9"]
     ["Fuse a ring on the other side" "Option/Alt + 9"]
     ["Edit an individual ring’s fill with Select" "Enter over the ring"]
     ["Edit a delocalisation circle with Select" "Shift + Enter over the ring"]
     ["Pick a colour with Ring fill" "Option/Alt + click"]
     ["Switch aromatic ring depiction" "M"]]]
   [:selection "Selection and view"
    [["Select / lasso" "V / U"]
     ["Add or remove items with rectangle or lasso" "Shift / Option/Alt + drag from blank space"]
     ["Select molecule" "Double-click / Space"]
     ["Join a fragment at a branch tip" "Bond click · Select (V) · Drag atom onto tip"]
     ["Invert selection" "⌘/Ctrl + Shift + I"]
     ["Preview inversion of selected stereocentres" "Shift + I"]
     ["Edit selected stereo groups from blank space" "Option/Alt + S"]
     ["Options for an atom, bond, ring or object" "Right-click / Shift + F10 / Touch and hold"]
     ["Edit item under pointer" "Enter"]
     ["Edit selected bonds" "Enter over a selected bond / Edit menu"]
     ["Set selected bond orders over a selected bond or blank canvas" "1 / 2 / 3"]
     ["Move between bond toolbar icons" "Left arrow / Right arrow"]
     ["Open the bond toolbar’s stroke or placement options" "Down arrow"]
     ["Toggle Bold in the bond editor" "B"]
     ["Place selected double strokes left / right / centre" "L / R / C"]
     ["Find structure" "⌘/Ctrl + F"]
     ["Clear a hovered atom label, then delete the atom" "Delete / Backspace"]
     ["Delete the selection or highlighted item" "Delete / Backspace"]
     ["Switch to Eraser" "Shift + Delete"]
     ["Duplicate selection in clear space" "⌘/Ctrl + D"]
     ["Reshape an atom / duplicate a selection" "Option/Alt + drag"]
     ["Allow overlap when pivoting a bond or branch" "⌘/Ctrl + drag"]
     ["Group / ungroup" "⌘/Ctrl + G / ⌘/Ctrl + Shift + G"]
     ["Nudge selection, lone pair, charge or radical dot" "Arrow keys / Shift + Arrow keys for larger steps"]
     ["Exact position, rotation and scale" "Shift + D / Double-click rotate or scale handle"]
     ["Scale selection in steps" "< / >"]
     ["Clean molecular geometry" "L"]
     ["Undo / redo" "⌘/Ctrl + Z / ⌘/Ctrl + Shift + Z"]
     ["Pan canvas" "Scroll / hold Space and drag / middle-button drag"]
     ["Pan canvas during a drag" "Hold Space"]
     ["Fit drawing" "⌘/Ctrl + 0 / F when no atom is targeted" ["⌘/Ctrl + 0" "F"]]
     ["Fit selection or import preview" "Shift + F"]
     ["Zoom around the pointer" "Pinch / ⌘/Ctrl + scroll / ⌘/Ctrl + + or −"
      ["⌘/Ctrl + +" "⌘/Ctrl + =" "⌘/Ctrl + −"]]
     ["Cancel or return to Select" "Esc"]]]
   [:text "Text and brackets"
    [["Edit text at the pointer" "T"]
     ["Format selected captions" "Enter over a selected caption / Edit menu"]
     ["Place a caption at an atom with Text" "Alt + click"]
     ["Bold / italic in a caption" "⌘/Ctrl + B / ⌘/Ctrl + I"]
     ["Underline caption text" "⌘/Ctrl + U"]
     ["Subscript" "⌘/Ctrl + ="]
     ["Superscript" "⌘/Ctrl + Shift + ="]
     ["Apply caption" "⌘/Ctrl + Enter"]
     ["Condense selection / expand abbreviation" "Shift + E / E"]
     ["Create or edit a structural repeat unit" "Shift + P"]
     ["Adjust overall charge on a bracket" "+ / −"]
     ["Toggle the transition-state mark on a bracket" "Shift + G"]]]
   [:arrow "Reactions"
    [["Select a step over its arrow, condition or attached mechanism" "Space"]
     ["Select a route over its arrow, molecule, condition or attached mechanism" "Shift + Space"]
     ["Format selected arrows" "Enter over a selected arrow / Edit menu"]
     ["Move a molecule without snapping its reaction arrow to 15°" "⌘/Ctrl + drag"]
     ["Edit a reaction from its arrow, molecule or condition" "R"]
     ["Link reactions from the layout" "Shift + R"]
     ["Extend reaction toward a product or precursor" "Alt + R"]
     ["Preview layout for a selected reaction" "Shift + L"]]]
   [:reaction-draft "In the reaction step editor"
    [["Pick reactants / products" "1 / 2"]
     ["Pick conditions above / below the arrow" "3 / 4"]
     ["Pick plus signs / arrows" "5 / 6"]
     ["Pick atom pairs for mapping" "7"]
     ["Group / separate participant fragments" "Shift + G / Shift + U"]
     ["Suggest roles" "G"]
     ["Suggest atom maps for one step / the whole route" "M / Shift + M"]
     ["Add or edit a condition" "T"]
     ["Fit the active step" "Shift + F"]
     ["Fit the drawing while editing steps" "⌘/Ctrl + 0 / F"]
     ["Move between steps on the canvas" "Left arrow / Right arrow"]
     ["Undo / redo a scheme draft edit" "⌘/Ctrl + Z / ⌘/Ctrl + Shift + Z"]
     ["Apply the reaction scheme" "Enter"]
     ["Cancel the pending pick or the scheme" "Esc"]
     ["Arrange route" "L"]]]
   [:files "Files and commands"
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
  (let [text (str/trim text)
        key ({"+" "+" "-" "−"} (last text))
        tokens (remove #{"+"} (terms text))]
    (if key (concat tokens [key]) tokens)))

(defn- matching-keys? [tokens alternatives]
  (let [combo (set tokens)]
    (some #(= combo (set (key-terms %))) alternatives)))

(defn- matching-words? [tokens text]
  (let [words (set (terms text))]
    (every? (fn [token]
              (if (= (count token) 1)
                (contains? words token)
                (some #(str/starts-with? % token) words)))
            tokens)))

(defn matching-groups [query context]
  (let [tokens (key-terms query)
        all? (str/blank? query)
        key-query? (if (next tokens)
                     (and (every? modifiers (butlast tokens)) (not (modifiers (last tokens))))
                     (= 1 (count (first tokens))))]
    (for [[group heading rows] groups
          :when (or (nil? context) (= group context))
          :let [matches (if all? rows
                          (filter (fn [[action keys alternatives]]
                                    (if key-query?
                                      (matching-keys? tokens (or alternatives (str/split keys #" / ")))
                                      (and (seq tokens) (matching-words? tokens (str heading " " action " " keys)))))
                                  rows))]
          :when (seq matches)]
      [heading matches])))
