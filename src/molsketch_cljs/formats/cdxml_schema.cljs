(ns molsketch-cljs.formats.cdxml-schema
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [molsketch-cljs.atom-query :as atom-query]
            [molsketch-cljs.atoms :as atoms]
            [molsketch-cljs.formats.cdx :as cdx]
            [molsketch-cljs.formats.cdx-stereo :as stereo]
            [molsketch-cljs.formats.cdx-text :as text]))

(def object-tags
  {"CDXML" 0x8000 "page" 0x8001 "group" 0x8002 "fragment" 0x8003 "n" 0x8004 "b" 0x8005
   "t" 0x8006 "graphic" 0x8007 "curve" 0x8008 "embeddedobject" 0x8009 "altgroup" 0x800a
   "templategrid" 0x800b "regnum" 0x800c "scheme" 0x800d "step" 0x800e "objectdefinition" 0x800f
   "spectrum" 0x8010 "objecttag" 0x8011 "bracketedgroup" 0x8017 "bracketattachment" 0x8018
   "crossingbond" 0x8019 "border" 0x8020 "geometry" 0x8021 "constraint" 0x8022
   "chemicalproperty" 0x8026 "arrow" 0x8027})

(def style-attributes #{"LabelFont" "LabelFace" "LabelSize" "CaptionFont" "CaptionFace" "CaptionSize"})

(def special-attributes
  {"s" #{"font" "face" "size" "color"} "fonttable" #{} "font" #{"id" "name" "charset"}
   "colortable" #{} "color" #{"r" "g" "b"}})

(def justification {-1 "Right" 0 "Left" 1 "Center" 2 "Full" 3 "Above" 4 "Below" 5 "Auto" 6 "BestInitial"})
(def alignment {0 "Auto" 1 "Left" 2 "Center" 3 "Right" 4 "Above" 5 "Below" 6 "BestInitial"})
(def heads {0 "Unspecified" 1 "None" 2 "Full" 3 "HalfLeft" 4 "HalfRight"})
(def lines {0 "Solid" 1 "Dashed" 2 "Bold" 4 "Wavy"})
(def bond-displays {0 "Solid" 1 "Dash" 2 "Hash" 3 "WedgedHashBegin" 4 "WedgedHashEnd" 5 "Bold"
                    6 "WedgeBegin" 7 "WedgeEnd" 8 "Wavy" 9 "HollowWedgeBegin" 10 "HollowWedgeEnd"
                    11 "WavyWedgeBegin" 12 "WavyWedgeEnd" 13 "Dot" 14 "DashDot"})
(def bracket-uses
  {0 "Unspecified" 1 "Unused1" 2 "Unused2" 3 "SRU" 4 "Monomer" 5 "Mer" 6 "Copolymer"
   7 "CopolymerAlternating" 8 "CopolymerRandom" 9 "CopolymerBlock" 10 "Crosslink" 11 "Graft"
   12 "Modification" 13 "Component" 14 "MixtureUnordered" 15 "MixtureOrdered" 16 "MultipleGroup"
   17 "Generic" 18 "Anypolymer"})

(def ^:private source-settings
  [[0x448 "NeedsClean" :implied] [0x44a "ShowResidueID" :bool]
   [0x828 "AminoAcidTermini" :flags8 {0 "" 1 "HOH" 2 "NH2COOH"}]
   [0x829 "ShowSequenceTermini" :bool] [0x82a "ShowSequenceBonds" :bool] [0x82b "ResidueWrapCount" :u8]
   [0x82c "ResidueBlockCount" :u8] [0x82d "ResidueZigZag" :bool] [0x82e "NumberResidueBlocks" :bool]
   [0x832 "ShowSequenceUnlinkedBranches" :bool]
   [0x901 "WindowPosition" :point] [0x902 "WindowSize" :point]
   [0xc09 "RxnAutonumberStyle" :flags8 {0 "Roman" 1 "Arabic" 2 "Alpha"}]
   [0xc0a "RxnAutonumberConditions" :bool] [0xc0b "RxnAutonumberStart" :u16] [0xc0c "RxnAutonumberFormat" :string]])

;; The binary tag, XML attribute, representation, and optional enumeration.
(def properties
  (into
   [[0x3 "CreationProgram" :string] [0x6 "ModificationProgram" :string] [0x8 "Name" :string] [0x9 "Comment" :string]
   [0xa "Z" :i16] [0xf "IgnoreWarnings" :implied] [0x10 "Warning" :string] [0x11 "Visible" :bool]
   [0x12 "SupersededBy" :u32] [0x13 "SupersededBy" :u32]
   [0x200 "p" :point] [0x201 "xyz" :point3] [0x202 "extent" :point] [0x204 "BoundingBox" :rectangle]
   [0x205 "RotationAngle" :i32] [0x207 "Head3D" :point3] [0x208 "Tail3D" :point3]
   [0x20d "Center3D" :point3] [0x20e "MajorAxisEnd3D" :point3] [0x20f "MinorAxisEnd3D" :point3]
   [0x301 "color" :u16] [0x302 "bgcolor" :u16]
   [0x400 "NodeType" :enum {0 "Unspecified" 1 "Element" 2 "ElementList" 3 "ElementListNickname" 4 "Nickname"
                                5 "Fragment" 6 "Formula" 7 "GenericNickname" 8 "AnonymousAlternativeGroup"
                                9 "NamedAlternativeGroup" 10 "MultiAttachment" 11 "VariableAttachment"
                                12 "ExternalConnectionPoint" 13 "LinkNode"}]
   [0x401 "LabelDisplay" :enum8 alignment] [0x402 "Element" :u16] [0x403 "ElementList" :element-list]
   [0x420 "Isotope" :u16]
   [0x421 "Charge" :i8] [0x422 "Radical" :enum8 {0 "None" 1 "Singlet" 2 "Doublet" 3 "Triplet"}]
   [0x424 "ImplicitHydrogens" :implied] [0x425 "RingBondCount" :enum8 atom-query/cdx-xml-count]
   [0x426 "UnsaturatedBonds" :enum8 atom-query/cdx-xml-unsaturation]
   [0x429 "AbnormalValence" :implied] [0x42b "NumHydrogens" :u16] [0x42e "HDot" :implied] [0x42f "HDash" :implied]
   [0x430 "Geometry" :enum8 {0 "Unknown" 1 "1Ligand" 2 "Linear" 3 "Bent" 4 "TrigonalPlanar" 5 "TrigonalPyramidal"
                                6 "SquarePlanar" 7 "Tetrahedral" 8 "TrigonalBipyramidal" 9 "SquarePyramidal" 10 "5Ligand" 11 "Octahedral" 12 "6Ligand"}]
   [0x431 "BondOrdering" :ids] [0x432 "Attachments" :counted-ids] [0x433 "GenericNickname" :string]
   [0x434 "AltGroupID" :u32]
   [0x435 "SubstituentsUpTo" :u8] [0x436 "SubstituentsExactly" :u8]
   [0x437 "AS" :enum8 stereo/atom-descriptors]
   [0x439 "AtomNumber" :string] [0x43a "ShowAtomQuery" :bool] [0x43b "ShowAtomStereo" :bool] [0x43c "ShowAtomNumber" :bool]
   [0x441 "GenericList" :generic-list]
   [0x442 "ShowTerminalCarbonLabels" :implied] [0x443 "ShowNonTerminalCarbonLabels" :implied]
   [0x444 "HideImplicitHydrogens" :implied] [0x445 "ShowAtomEnhancedStereo" :bool]
   [0x446 "EnhancedStereoType" :enum8 stereo/xml-names] [0x447 "EnhancedStereoGroupNum" :u16]
   [0x44b "ExternalConnectionNum" :u8]
   [0x500 "Racemic" :bool] [0x501 "Absolute" :bool] [0x502 "Relative" :bool] [0x505 "ConnectionOrder" :ids]
   [0x600 "Order" :bond-order (sorted-map 1 "1" 2 "2" 4 "3" 8 "4" 16 "5" 32 "6" 64 "0.5" 128 "1.5"
                                          256 "2.5" 512 "3.5" 1024 "4.5" 2048 "5.5" 4096 "dative"
                                          8192 "ionic" 16384 "hydrogen" 32768 "threecenter" 65535 "any")]
   [0x601 "Display" :enum bond-displays] [0x602 "Display2" :enum bond-displays]
   [0x603 "DoublePosition" :enum {0 "Center" 1 "Right" 2 "Left" 256 "Center" 257 "Right" 258 "Left"}]
   [0x604 "B" :u32] [0x605 "E" :u32]
   [0x606 "Topology" :enum8 {0 "Unspecified" 1 "Ring" 2 "Chain" 3 "RingOrChain"}]
   [0x607 "RxnParticipation" :enum8 {0 "Unspecified" 1 "ReactionCenter" 2 "MakeOrBreak" 3 "ChangeType"
                                     4 "MakeAndChange" 5 "NotReactionCenter" 6 "NoChange" 7 "Unmapped"}]
   [0x608 "BeginAttach" :u8] [0x609 "EndAttach" :u8]
   [0x60a "BS" :enum8 stereo/bond-descriptors] [0x60b "BondCircularOrdering" :ids]
   [0x60c "ShowBondQuery" :bool] [0x60d "ShowBondStereo" :bool] [0x60e "CrossingBonds" :ids] [0x60f "ShowBondRxn" :bool]
   [0x701 "Justification" :enum8 justification] [0x702 "LineHeight" :line-height]
   [0x703 "WordWrapWidth" :u16] [0x704 "LineStarts" :counted16] [0x705 "LabelAlignment" :enum8 alignment]
   [0x706 "LabelLineHeight" :line-height] [0x707 "CaptionLineHeight" :line-height] [0x708 "InterpretChemically" :implied]
   [0x800 "MacPrintInfo" :hex] [0x801 "WinPrintInfo" :hex] [0x802 "PrintMargins" :rectangle] [0x803 "ChainAngle" :angle]
   [0x804 "BondSpacing" :spacing] [0x805 "BondLength" :coordinate] [0x806 "BoldWidth" :coordinate]
   [0x807 "LineWidth" :coordinate] [0x808 "MarginWidth" :coordinate] [0x809 "HashSpacing" :coordinate]
   [0x80c "CaptionJustification" :enum8 justification] [0x80d "FractionalWidths" :implied] [0x80e "Magnification" :u16]
   [0x80f "WidthPages" :u16] [0x810 "HeightPages" :u16]
   [0x811 "DrawingSpace" :enum8 {0 "pages" 1 "poster"}] [0x812 "Width" :coordinate] [0x813 "Height" :coordinate]
   [0x814 "PageOverlap" :coordinate] [0x816 "HeaderPosition" :coordinate] [0x818 "FooterPosition" :coordinate]
   [0x819 "PrintTrimMarks" :implied] [0x822 "BondSpacingAbs" :coordinate] [0x823 "LabelJustification" :enum8 justification]
   [0xa00 "GraphicType" :enum {0 "Undefined" 1 "Line" 2 "Arc" 3 "Rectangle" 4 "Oval" 5 "Orbital" 6 "Bracket" 7 "Symbol"}]
   [0xa01 "LineType" :enum lines] [0xa02 "ArrowType" :enum {0 "NoHead" 1 "HalfHead" 2 "FullHead" 4 "Resonance" 8 "Equilibrium" 16 "Hollow" 32 "RetroSynthetic"}]
   [0xa03 "RectangleType" :flags {0 "Plain" 1 "RoundEdge" 2 "Shadow" 4 "Shaded" 8 "Filled" 16 "Dashed" 32 "Bold"}]
   [0xa04 "OvalType" :flags {0 "Plain" 1 "Circle" 2 "Shaded" 4 "Filled" 8 "Dashed" 16 "Bold" 32 "Shadowed"}]
   [0xa06 "BracketType" :enum {0 "RoundPair" 1 "SquarePair" 2 "CurlyPair" 3 "Square" 4 "Curly" 5 "Round"}]
   [0xa07 "SymbolType" :enum {0 "LonePair" 1 "Electron" 2 "RadicalCation" 3 "RadicalAnion"
                              4 "CirclePlus" 5 "CircleMinus" 6 "Dagger" 7 "DoubleDagger"
                              8 "Plus" 9 "Minus" 10 "Racemic" 11 "Absolute" 12 "Relative"}]
   [0xa08 "CurveType" :u16] [0xa20 "HeadSize" :head-size] [0xa21 "AngularSize" :decidegrees]
   [0xa22 "LipSize" :i16] [0xa23 "CurvePoints" :curve-points]
   [0xa24 "BracketUsage" :enum8 bracket-uses]
   [0xa25 "PolymerRepeatPattern" :enum8 {0 "HeadToTail" 1 "HeadToHead" 2 "EitherUnknown"}]
   [0xa26 "PolymerFlipType" :enum8 {0 "Unspecified" 1 "NoFlip" 2 "Flip"}]
   [0xa27 "BracketedObjectIDs" :ids] [0xa28 "RepeatCount" :f64] [0xa29 "ComponentOrder" :i16]
   [0xa2a "SRULabel" :string]
   [0xa2b "GraphicID" :u32] [0xa2c "BondID" :u32] [0xa2d "InnerAtomID" :u32]
   [0xa2f "ArrowheadType" :enum {0 "Unspecified" 1 "Solid" 2 "Hollow" 3 "Angle"}]
   [0xa30 "ArrowheadCenterSize" :u16] [0xa31 "ArrowheadWidth" :u16] [0xa33 "ArrowShaftSpacing" :u16]
   [0xa34 "ArrowEquilibriumRatio" :u16] [0xa35 "ArrowheadHead" :enum heads] [0xa36 "ArrowheadTail" :enum heads]
   [0xa37 "FillType" :enum {0 "Unspecified" 1 "None" 2 "Solid" 3 "Shaded" 4 "Hatched"}]
   [0xa38 "CurveSpacing" :u16] [0xa38 "Closed" :bool]
   [0xa3b "NoGo" :enum8 {0 "Unspecified" 1 "None" 2 "Cross" 3 "Hash"}]
   [0xa3c "CornerRadius" :i16]
   [0xb00 "TextFrame" :rectangle] [0xb01 "GroupFrame" :rectangle] [0xb02 "Valence" :i16]
   [0xb80 "GeometricFeature" :enum8 {0 "Undefined" 1 "PointFromPointPointDistance" 2 "PointFromPointPointPercentage"
                                    3 "PointFromPointNormalDistance" 4 "LineFromPoints" 5 "PlaneFromPoints"
                                    6 "PlaneFromPointLine" 7 "CentroidFromPoints" 8 "NormalFromPointPlane"}]
   [0xb81 "RelationValue" :f64] [0xb82 "BasisObjects" :ids]
   [0xb83 "ConstraintType" :enum8 {0 "Undefined" 1 "Distance" 2 "Angle" 3 "ExclusionSphere"}]
   [0xb84 "ConstraintMin" :f64] [0xb85 "ConstraintMax" :f64]
   [0xb86 "IgnoreUnconnectedAtoms" :implied] [0xb87 "DihedralIsChiral" :implied] [0xb88 "PointIsDirected" :implied]
   [0xbb0 "ChemicalPropertyType" :chemical-property-types]
   [0xbb1 "ChemicalPropertyDisplayID" :u32] [0xbb2 "ChemicalPropertyIsActive" :implied]
   [0xbb4 "ChemPropName" :string] [0xbb5 "ChemPropFormula" :string] [0xbb6 "ChemPropExactMass" :string]
   [0xbb7 "ChemPropMolWt" :string] [0xbb8 "ChemPropMOverZ" :string] [0xbb9 "ChemPropAnalysis" :string]
   [0xbba "ChemPropBoilingPt" :string] [0xbbb "ChemPropMeltingPt" :string] [0xbbc "ChemPropCritTemp" :string]
   [0xbbd "ChemPropCritPres" :string] [0xbbe "ChemPropCritVol" :string] [0xbbf "ChemPropGibbs" :string]
   [0xbc0 "ChemPropLogP" :string] [0xbc1 "ChemPropMR" :string] [0xbc2 "ChemPropHenry" :string]
   [0xbc3 "ChemPropEForm" :string] [0xbc4 "ChemProptPSA" :string]
   [0xbc9 "ChemPropID" :string] [0xbca "ChemPropFragmentLabel" :string]
   [0xc00 "ReactionStepAtomMap" :ids]
   [0xc01 "ReactionStepReactants" :ids] [0xc02 "ReactionStepProducts" :ids] [0xc03 "ReactionStepPlusses" :ids]
   [0xc04 "ReactionStepArrows" :ids] [0xc05 "ReactionStepObjectsAboveArrow" :ids] [0xc06 "ReactionStepObjectsBelowArrow" :ids]
   [0xc07 "ReactionStepAtomMapManual" :ids] [0xc08 "ReactionStepAtomMapAuto" :ids]
   [0xd00 "TagType" :enum {0 "Unknown" 1 "Double" 2 "Long" 3 "String"}]
   [0xd03 "Tracking" :bool] [0xd04 "Persistent" :bool]
   [0xd06 "PositioningType" :enum8 {0 "auto" 1 "angle" 2 "offset" 3 "absolute"}]
   [0xd07 "PositioningAngle" :angle] [0xd08 "PositioningOffset" :point]
   [0x1100 "Integral" :bool]]
   source-settings))

(def by-tag (into {} (map (juxt first identity) properties)))
(def by-name (into {} (map (juxt second identity) properties)))
(defn number [value]
  (let [n (js/Number value)]
    (when-not (and (some? value) (not (str/blank? (str value))) (js/Number.isFinite n))
      (throw (ex-info "Invalid numeric CDXML property" {:value value}))) n))
(defn numbers [value] (mapv number (remove str/blank? (str/split value #"\s+"))))
(defn integers [data width] (mapv #(cdx/integer (vec %) false) (partition width data)))

(defn integer [value size signed?]
  (let [n (number value) limit (js/Math.pow 2 (* 8 size))
        low (if signed? (/ limit -2) 0) high (if signed? (/ limit 2) limit)]
    (when-not (and (js/Number.isInteger n) (<= low n) (< n high))
      (throw (ex-info "CDXML integer is outside its allowed range" {:value value :size size :signed? signed?})))
    n))

(defn coordinate [value]
  (let [n (number value)]
    (integer (js/Math.round (* n 65536)) 4 true)
    (cdx/coordinate n)))

(defn tuple [value count name]
  (let [values (numbers value)]
    (when-not (= count (cljs.core/count values))
      (throw (ex-info (str "CDXML " name " requires " count " coordinates") {:value value})))
    values))

(defn boolean-value [value]
  (case value ("yes" "true" "1" "1.0") true ("no" "false" "0" "0.0") false
        (throw (ex-info "Invalid CDXML boolean" {:value value}))))

(defn encode [[tag name kind values] value]
  (let [size (cond (#{:enum8 :flags8 :u8 :i8 :bool :implied} kind) 1
                   (#{:enum32 :u32 :i32} kind) 4
                   :else 2)]
    (case kind
      (:enum :enum8 :enum32) (let [value (if (= tag 0x811) (str/lower-case value) value)
                                 n (or (get (set/map-invert values) value)
                                (when (re-matches #"-?\d+(?:\.0+)?" value) (number value))
                                (throw (ex-info "Unsupported CDXML property value" {:kind :unsupported-cdxml-value :property name :value value})))]
                      (cdx/bytes (integer n size (neg? n)) size))
      (:flags :flags8 :bond-order)
      (let [flags (set/map-invert values)
            n (or (when (= kind :bond-order)
                    (or (flags value)
                        (when (re-matches #"-?\d+(?:\.0+)?" value) (number value))))
                  (when (re-matches #"\d+" value) (number value))
                  (reduce (fn [mask flag]
                            (if-let [n (flags flag)]
                              (bit-or mask n)
                              (throw (ex-info "Unsupported CDXML property value"
                                              {:kind :unsupported-cdxml-value :property name :value value}))))
                          0 (remove str/blank? (str/split value #"\s+"))))]
        (cdx/bytes (integer n size (and (= kind :bond-order) (neg? n))) size))
      (:u8 :u16 :u32 :i8 :i16 :i32) (cdx/bytes (integer value size (#{:i8 :i16 :i32} kind)) size)
      :head-size (let [n (number value)]
                   ;; Older Molsketch CDX conversions printed the signed bits as unsigned.
                   (cdx/bytes (integer n 2 (neg? n)) 2))
      :f64 (let [buffer (js/ArrayBuffer. 8)]
             (.setFloat64 (js/DataView. buffer) 0 (number value) true)
             (vec (js/Uint8Array. buffer)))
      :bool [(if (boolean-value value) 1 0)]
      :implied (if (boolean-value value) [] (when (#{0x708 0xbb2} tag) [0]))
      (:coordinate :angle) (coordinate value)
      :spacing (let [scaled (js/Math.round (* 10 (number value)))]
                 ;; Native CDXML sometimes prints the signed field as unsigned.
                 (cdx/bytes (integer scaled 2 (neg? scaled)) 2))
      :decidegrees (cdx/bytes (integer (js/Math.round (* 10 (number value))) 2 true) 2)
      :point (let [[x y] (tuple value 2 name)] (vec (concat (coordinate y) (coordinate x))))
      :point3 (vec (mapcat coordinate (tuple value 3 name)))
      :rectangle (vec (mapcat #(encode [nil name :point] (str/join " " %)) (partition 2 (tuple value 4 name))))
      :ids (vec (mapcat #(cdx/bytes (integer % 4 false) 4) (numbers value)))
      :chemical-property-types
      (let [types (str/split (str/trim value) #"\s+")]
        (into [] (mapcat (fn [type]
                          (let [code (or ({"Unspecified" 0 "ChemicalName" 1} type)
                                         (when (re-matches #"\d+" type) (number type)))]
                            (when (nil? code)
                              (throw (ex-info "Unsupported CDXML property value"
                                              {:kind :unsupported-cdxml-value :property name :value value})))
                            (cdx/bytes (integer code 4 false) 4)))) types))
      :counted-ids (let [n (numbers value)] (vec (concat (cdx/bytes (integer (count n) 2 false) 2)
                                                        (mapcat #(cdx/bytes (integer % 4 false) 4) n))))
      :counted16 (let [n (numbers value)] (vec (concat (cdx/bytes (integer (count n) 2 false) 2)
                                                      (mapcat #(cdx/bytes (integer % 2 false) 2) n))))
      :element-list (let [[first-token & rest-tokens :as tokens] (str/split (str/trim value) #"\s+")
                          exclude? (= "NOT" first-token)
                          numbers (if exclude? rest-tokens tokens)]
                      (when-not (and (<= 1 (count numbers) 32767)
                                     (every? #(and (re-matches #"\d+" %) (<= 1 (js/Number %) 65535)) numbers))
                        (throw (ex-info "Invalid CDXML element list"
                                        {:kind :unsupported-cdxml-value :property name :value value})))
                      (cdx/element-list {:numbers (mapv js/Number numbers) :exclude? exclude?}))
      :generic-list (let [[first-token & rest-tokens :as tokens] (str/split (str/trim value) #"\s+")
                          exclude? (= "NOT" first-token)
                          names (if exclude? rest-tokens tokens)]
                      (when-not (and (<= 1 (count names) 32767) (every? atoms/generic-list-name? names))
                        (throw (ex-info "Invalid CDXML generic atom list"
                                        {:kind :unsupported-cdxml-value :property name :value value})))
                      (text/generic-list {:names names :exclude? exclude?}))
      :curve-points (let [n (numbers value)]
                      (when (odd? (count n)) (throw (ex-info "CDXML CurvePoints requires coordinate pairs" {:value value})))
                      (vec (concat (cdx/bytes (integer (/ (count n) 2) 2 false) 2)
                                   (mapcat #(encode [nil name :point] (str/join " " %)) (partition 2 n)))))
      :line-height (cdx/bytes (or (get {"auto" 1 "variable" 0} value)
                                 (integer (js/Math.round (* 20 (number value))) 2 false)) 2)
      :hex (let [value (str/replace value #"\s" "")]
             (when-not (re-matches #"(?:[a-fA-F0-9]{2})*" value) (throw (ex-info "Invalid hexadecimal CDXML property" {:value value})))
             (mapv #(js/parseInt % 16) (re-seq #".." value)))
      :string (into [0 0] (text/utf8 value)))))

(defn decode [[_ _ kind values] data charset]
  (case kind
    (:enum :enum8 :enum32) (or (get values (cdx/integer data false)) (get values (cdx/integer data true)) (str (cdx/integer data false)))
    :bond-order (let [n (cdx/integer data false)]
                  (or (values n)
                      (when (pos? n)
                        (str/join " " (keep (fn [[mask flag]] (when (pos? (bit-and n mask)) flag))
                                            (dissoc values 65535))))
                      (str n)))
    (:flags :flags8) (let [n (cdx/integer data false)]
             (cond
               (zero? n) (values 0)
               (pos? (bit-and n (bit-not (reduce bit-or (keys values))))) (str n)
               :else (str/join " " (keep #(when (pos? (bit-and n %)) (values %)) (sort (keys values))))))
    (:u8 :u16 :u32) (str (cdx/integer data false))
    (:i8 :i16 :i32 :head-size) (str (cdx/integer data true))
    :f64 (str (cdx/read-double data))
    (:bool :implied) (if (or (empty? data) (pos? (cdx/integer data false))) "yes" "no")
    (:coordinate :angle) (str (cdx/read-coordinate data))
    :spacing (str (/ (cdx/integer data false) 10))
    :decidegrees (str (/ (cdx/integer data true) 10))
    :point (str/join " " (cdx/read-point data))
    :point3 (str/join " " (map #(cdx/read-coordinate (vec %)) (partition 4 data)))
    :rectangle (str/join " " (mapcat #(cdx/read-point (vec %)) (partition 8 data)))
    :ids (str/join " " (integers data 4))
    :chemical-property-types (str/join " " (integers data 4))
    :counted-ids (str/join " " (integers (subvec data 2) 4))
    :counted16 (str/join " " (rest (integers data 2)))
    :element-list (if-let [{:keys [numbers exclude?]} (cdx/read-element-list data)]
                    (str (when exclude? "NOT ") (str/join " " numbers))
                    (throw (ex-info "Invalid CDX element list" {:bytes data})))
    :generic-list (if-let [{:keys [names exclude?]} (text/read-generic-list data)]
                    (str (when exclude? "NOT ") (str/join " " names))
                    (throw (ex-info "Invalid CDX generic atom list" {:bytes data})))
    :curve-points (str/join " " (mapcat #(cdx/read-point (vec %)) (partition 8 (subvec data 2))))
    :line-height (let [n (cdx/integer data false)] (get {0 "variable" 1 "auto"} n (str (/ n 20))))
    :hex (apply str (map #(.padStart (.toString % 16) 2 "0") data))
    :string (text/decode (subvec data 2) charset)))

(defn encode-tag-value [properties value]
  (try
    (case (cdx/integer (get properties 0xd00 [0]) false)
      1 (encode [0xd05 "Value" :f64] value)
      2 (encode [0xd05 "Value" :i32] value)
      3 (text/utf8 value)
      nil)
    (catch :default _ nil)))

(defn decode-tag-value [properties charset]
  (when-some [data (get properties 0xd05)]
    (try
      (case (cdx/integer (get properties 0xd00 [0]) false)
        1 (when (= 8 (count data))
            (let [value (cdx/read-double data)]
              (when (js/Number.isFinite value) (str value))))
        2 (when (= 4 (count data)) (str (cdx/integer data true)))
        3 (let [value (text/decode-object-tag-string data charset)]
            (when-not (re-find #"[\x00-\x08\x0b\x0c\x0e-\x1f\ufffe\uffff]" value) value))
        nil)
      (catch :default _ nil))))

(def ^:private source-settings-by-name (into {} (map (juxt second identity)) source-settings))

(defn restore-source-settings
  "Recover binary fields from older editable drawings that kept settings only in XML."
  [{:keys [xml children] :as object}]
  (let [object
        (reduce-kv (fn [object name value]
                     (if-let [[tag :as entry] (source-settings-by-name name)]
                       (if (or (contains? (:properties xml) tag) (contains? (:properties object) tag))
                         object
                         (if-some [data (try (encode entry value) (catch :default _ nil))]
                           (assoc-in object [:properties tag] data)
                           object))
                       object))
                   object (:attrs xml {}))]
    (cond-> object (seq children) (update :children #(mapv restore-source-settings %)))))

(defn- xml-field-loss [element fields]
  (when (seq fields) {:element element :fields fields}))

(defn- raw-xml-losses [{:keys [name attrs children]}]
  (when name
    (if-let [supported (or (get special-attributes name)
                           (when (and (= name "represent") (get by-name (get attrs "attribute")))
                             #{"attribute" "object"}))]
      (cons (xml-field-loss name (remove supported (keys attrs))) (mapcat raw-xml-losses (filter map? children)))
      [{:element name :object? true}])))

(defn- unmapped-xml-attribute? [name properties original [attribute value]]
  (cond
    (or (= "id" attribute) (style-attributes attribute)) false
    (and (= "objecttag" name) (= "Value" attribute))
    (and (not (contains? original 0xd05)) (not (contains? properties 0xd05))
         (= (get original 0xd00) (get properties 0xd00)))
    :else
    (if-let [[tag :as entry] (by-name attribute)]
      ;; Source fields without a binary value can be legal omitted defaults,
      ;; rejected values, or a later property edit that already supplies the value.
      (when-not (or (contains? original tag) (contains? properties tag))
        (try (encode entry value) false
             (catch :default _ true)))
      true)))

(defn xml-losses
  "Names of CDXML entries that remain in the retained source templates only."
  [tree]
  (remove nil?
          (concat
           (mapcat (fn [{:keys [xml properties]}]
                     (when-let [{:keys [name attrs children]} xml]
                       (cons (xml-field-loss name (map first (filter #(unmapped-xml-attribute? name properties (:properties xml) %) attrs)))
                             (mapcat raw-xml-losses (filter map? children)))))
                   (tree-seq #(seq (:children %)) :children tree))
           (mapcat raw-xml-losses (vals (:copied-xml-colors tree))))))
