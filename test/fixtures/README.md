# Drawing regression corpus

cases.json describes the permanent synthetic corpus. Every case has a checked-in SVG in expected/. The tests compare the complete rendered artwork, check finite geometry, and exercise editable SVG and CDX structure-count round trips. SMILES cases also check stereochemical identity. These run under **npm test**, including CI, without installed fonts or a browser.

The styled atom nickname controls are ChemDraw 18 re-saves. The CDX sheet covers zero through four attachments and checks the original elements, isotopes, charges, hydrogen counts and coordinates. The CDXML comes from the standalone label edit in the gallery. It checks all three styled text runs, the native text offset and the bonded nitrogen.

The joined aromatic circle controls are ChemDraw 18 re-saves of the standalone copy-and-join walkthrough. Both check one connection table for cyclohexylbenzene, with six native aromatic orders and the original radius and line width of the benzene circle.

The partial aromatic fusion control uses the atom and bond records of a ChemDraw 18 re-save that changed one peripheral bond to single. Its two ovals have distinct colour, radius and line width. The standalone repair checks both profiles through preview, Undo and Redo, editable SVG, CDX and CDXML, and the standard ChemDraw 18 CDX re-save. The grouped native CDXML re-save has the same vector contours and a shifted palette. Its hidden reference curves let Molsketch restore both original colours while preserving a one-channel edit to a visible curve. The targeted repair control selects the intact face and leaves a detached aromatic ring alone.

Coverage includes twelve label directions; OH/NH2/Cl attachment; isotope, charge, radical and explicit-H labels; Helvetica/Arial typography; styled and multiline captions; bond orders and stereo displays; E/Z isomers; aromatic, fused, spiro and bridged rings; crowded polyols and a steroid framework; disconnected ions; compact and large styles; and several arrow families.

The tight isotope nitrile comes from a standalone drawing with a 0.3 pt label margin. Its expected SVG records three equal terminal strokes that clear the isotope. The ChemDraw 18 SVG from the browser CDX gives an independent terminal trim comparison.

The alkene edit matrix starts with fifteen acyclic single bonds and zero to four substituents. Each target was changed with the pointer and 2 in ChemDraw 18, then saved as CDXML and SVG. The standalone walkthrough makes the same edits with the Double bond tool. The fully substituted examples check the continuous axial stroke and inset against the native SVG. The straight chains preserve the continuous backbone in Molsketch.

The cyclohexanone oxime fixture starts with one previewed bond on blank canvas. The walkthrough attaches the ring, copies the whole molecule twice, edits the products and links the arrows. Its expected render records the shared ketone and the two condition sides. The browser checks the 22 bonds and both reaction SMILES after editable SVG, CDX and CDXML reopens.

The condition-only fixture comes from the narrow exact transform walkthrough. Both ChemDraw 18 re-saves assign the separate indane as a reactant and cyclohexane as a reagent. The imported drawing recovers the step with only its Heat caption and retains all 15 atoms, all 16 bonds, and the native arrow artwork. Focused controls preserve on-axis assignments, moved molecules, and atom maps.

The independent-edited-schemes control combines that drawing with the fused-intermediate-caption route. It replays the inferred roles from ChemDraw 18's condition-only CDXML save, translates the second route's product by 6 pt right and 18 pt down, and adds one manual atom pair. The authoring tags predate the translation and map. The regression also joins both schemes in the native table to check that recovery treats the now-related drawings together.

The touchscreen ring insertion comes from a 360 px standalone walkthrough. A held touch opens the bond menu and inserts oxygen into a fused ring. The ChemDraw 18 re-saves retain all 10 atoms, 11 bonds and the shared edge. The binary positions are identical and the XML coordinates agree within 0.005 pt.

The carbene sheet pairs a singlet colon with two separately positioned dots on carbon-13. Both ChemDraw 18 re-saves retain the isotope and both attachments, while recording a singlet for each atom. Molsketch recovers the authored triplet and keeps the two dot centres within 0.008 pt. Negative tests remove a dot, change the isotope, and remove the saved marker.

The SVG vertex-marker sheet combines clipped arrowheads, tangent ticks and fixed-angle diamonds on cubic curves, an elliptical arc, a polyline and two closed subpaths. The standalone walkthrough reopens the SVG beside editable benzene and checks the EMF contains vector paint records. Inkscape and WordCraft render the marks from that EMF.

The masked carbonyl fixture comes from a standalone bond edit through a luminance-mask opening. Its expected render also records the small restored island and the separate alpha-mask diamond. The browser checks the original artwork and editable carbonyl after SVG reopen, and both Inkscape and WordCraft render the transparent openings from EMF.

The PDF placement fixture starts with a clipped curve and spaced text, a rotated page and a blank page. The standalone test places all three beside editable benzene, and the headless test reads the source PDF directly. Both check original dimensions and vector SVG output.

The carbonyl addition fixture comes from the standalone pointer walkthrough. ChemDraw 18 re-saved its CDX and CDXML, renumbering both arrows and adding legacy graphics. The reimport tests check all four attachments, the bond contact fraction, and motion of the attacking arrow when the methoxide moves.

The neighbouring-label fixture keeps a pointer-drawn mechanism curve clear of a separate H₂O label. Its expected render records the chosen bend and the circled methoxide charge. The walkthrough checks both attachments after reopening CDX, CDXML and editable SVG in Molsketch.

The branch pivot fixture places a separate H₂O label beside a drawn ethylcyclohexane. The expected render records the clear angle. The live walkthrough checks both ways of pivoting the ethyl group and confirms that bond lengths, the ring and the label stay fixed.

The terminal pivot fixture captures methylcyclohexane after rotating the methyl bond by its end. The standalone test aims over a separate H₂O label, then moves to a clear angle while retaining the bond length. It reopens editable SVG, CDX and CDXML and checks the ring, label and chemical identity.

The ring-bond query fixture captures the four-or-more marker beside pointer-drawn ethane, cyclohexane, decalin and a spiro compound. The standalone search test changes the atom query and checks matching counts through five editable file formats.

The ring-drop indane fixture comes from the narrow standalone walkthrough. Dropping a pentagon on benzene fuses its edge. Dropping a triangle on an aromatic carbon adds the cyclopropyl group through a single bond. The ChemDraw 18 binary re-save keeps all 12 atom positions and 14 bond orders.

The pyrrole fusion fixtures come from two filled rings drawn separately in the browser and fused along single carbon edges. They record the four-double-bond isoindole and its two-circle depiction. The circular export retains the same measured circle centres, radii and fill colours after an Inkscape SVG re-export.

The aromatic heterocycle sheet renders all eleven named ring templates through the shared command. The Ring drawer fixture captures benzothiophene and a separate pyrimidine drawn in the active green, with editable SVG, CDX and CDXML reopens. Inkscape preserves its 23 vector lines and three labelled text runs on SVG re-export.

The exact bond length fixture comes from a blank-canvas walkthrough. Extending the alkene to 27 pt moves its fluorinated branch and refits the linked arrow. The checks compare the hand and command edits, keep the E/Z and tetrahedral configuration through both ChemDraw 18 re-saves, and measure the double-stroke gap in the native SVG.

The selected bond weights fixture comes from a standalone ring drawn from blank. One bold edit changes a single and a double bond next to a wedge. The original chemical identity and all three displays survive both ChemDraw 18 re-saves. The independent SVG captures the native join between the bold double bond and the wedge. The test compares the primary and secondary stroke widths and their centre-to-centre gap within 0.001 pt.

The hidden-branch double sheet compares automatic and explicit placement with a visible, hidden, or absent branch. ChemDraw 18's SVG supplies the cap and inset stroke contours. The hidden-bond naphthalene comparison measures all six visible bond outlines, including the three-way joins at both ends of its hidden shared bond.

The floating arrow route fixture comes from a standalone two-step drawing with a shared intermediate. Its first curved shaft is changed to a retrosynthesis arrow in the on-canvas editor. Both reaction identities and arrow types survive the ChemDraw 18 re-saves. The independent SVG is the binary re-save's artwork.

The explicit-hydrogen fixture comes from a blank-canvas chiral alcohol with nearby deuterated methane. Both ChemDraw 18 re-saves retain the bonded hydrogen and absolute configuration. The test collapses the hydrogen after each native save and checks that the deuterium and original configuration survive.

The aryl ether fixture comes from a blank-canvas walkthrough of three independently drawn benzene rings. The two oxygen links follow the ether pattern in the vancomycin reference. The browser verifies both preview sides, cancellation, Undo and Redo, and editable reopens. The native SVG comes from ChemDraw 18. Both native saves retain the molecular graph and the relative atom positions.

The edited crossing fixture comes from a standalone walkthrough with two overlaid bonds and a caption. The context menu previews each target in full. The walkthrough edits the lower bond order and the caption separately, checks one-step Undo and Redo, then reopens CDX, CDXML and editable SVG. The ChemDraw 18 re-saves retain the two separate molecules and the changed caption.

The linked Bézier equilibrium fixture comes from a standalone cyclohexanone–enol drawing with two shaped handles, a manual oxygen map and an EtOH condition. The two ChemDraw 18 re-saves retain the same reaction and the two painted shafts. The native SVG provides the independent shaft and barb contours, and the tests check that Molsketch restores one editable arrow.

The moved-condition fixture compares the standalone CDXML export with a ChemDraw 18 re-save of the same drawing in CDX. The expected render captures two separate rows under the destination arrow. Reopen checks verify the caption order, positions and both reaction steps.

The curved-toolbar reaction is a ChemDraw 18 CDXML re-save of two arcs drawn from blank. The walkthrough adds Heat to the second step from the Arrow controls, then draws another curve with the same preset. The saved route retains both curves, the shared intermediate and the ordered reaction SMILES.

The free-curve toolbar route is a ChemDraw 18 CDXML re-save from the walkthrough that joins two schemes. It keeps Wash inside the middle curve and the independent mechanism arrow on its original bond. The walkthrough also checks keeping the schemes separate, Undo and the link control at 320 px.

The authored R-group fixture comes from a blank-canvas pointer walkthrough. A phenyl query links to fluoro and methoxy alternatives, with a numbered attachment site on each. The walkthrough checks live preview, cancellation, history, and CDX, CDXML and editable SVG reopens.

The ranked R-group fixture pairs a two-bond query with two detached alternatives. The query ranks reverse bond creation order, and the second alternative reverses its own end order. The browser walkthrough checks the previews, an incomplete choice, cancellation, Undo and Redo, and both native formats plus editable SVG. Both ChemDraw re-saves preserve the ordered bonds, both pairs of external connection points, and their reference links. The native expanded control contains `CCN` and `COCN`, matching the products ChemDraw generates from either file.

The terminal functional group fixtures pair the condensed and expanded drawings from the standalone label walkthrough. They check left-facing nitro subscripts, clearance around a linear azide, and chemical identity after replacing a nitrile and expanding the three editable formats.

The branched formula fixtures pair the standalone aryl-label drawing with ChemDraw 18 SVGs in both orientations. Compare the text order, 7.5 pt subscripts, and their offsets on the alkyl, acetal and phosphoryl labels. The browser walkthrough expands all three labels after SVG, CDX and CDXML reopens.

The centred linker fixtures are ChemDraw 18 re-saves of a reflected counted formula and a lettered chiral linker. ChemDraw stacks or offsets the text. The expected Molsketch renders restore the authored centring, with two scripts in the formula and the original attachment order in each structure.

The linked SMILES route fixture comes from a multiline paste. The two records share one ethanol and have independent reagents over their arrows. The expected render captures the gap on either side of the co-reactant separator. The walkthrough checks drag following, atom pairs and three editable file reopens.

The styled clipboard route was copied from the production editor in Chrome and pasted into ChemDraw 18 with **Paste Special → MOL/CDXML Text**. The native XML and SVG record the five linked steps, three captions, mapped atom pair and individually coloured 1.70 pt stroke among 1.45 pt bonds. The clipboard return path preserves the route in Molsketch.

The transformed-route fixture captures a standalone reaction at 45% of its original scale, after a half-turn. Its three upright captions clear their shafts. The ChemDraw 18 CDX re-save retains the caption positions, new sides and both reaction steps.

The precursor fixture records a step added upstream of two pointer-drawn arrows. ChemDraw 18 re-saves all three steps and their coordinates, with the product IDs first in the six atom pairs of the new step. Reopen tests check pair orientation, reaction SMILES and the expected render.

The spacing fixture captures three pointer-drawn molecules with unequal widths. The standalone export and the ChemDraw 18 CDX re-save have identical coordinates and equal 24 pt gaps between the drawing bounds.

The delocalisation sheet captures benzene and pyrrole, three fused aromatic systems, a saturated ring fused to benzene, an alternating nonaromatic ring and caffeine. It checks that switching depiction preserves chemical identity. Each aromatic face has a separate circle with clearance from its bonds and labels. At the reference scale, the circle radius is 6.61pt in benzene, 7.00pt in pyrrole and 7.53pt in the five-membered ring in azulene.

The drawing-colours sheet exercises the eight palette colours at reference-scale stroke widths, including stereochemical wedges, atom labels, captions and reaction arrows. It captures the joined axial aldehyde stroke and its shorter interior partner. The optional native-reference check compares endpoints from 30 aldehyde strokes.

The branched repeat-unit sheet checks native-scale square and round marks crossing three and four bonds. The tests reopen each bracket’s crossing-bond list from CDX and CDXML, preserve it through copies, and check that removing a crossing invalidates the group.

The arrows-in-gaps control draws both steps in the clear spaces between three molecules. The ChemDraw 18 CDXML re-save retains the shared intermediate and the caption on the second step. Its SVG provides an independent render of the same composition.

The arrows-in-wide-gaps control places both shafts farther from their participants. The independently re-saved ChemDraw 18 CDX keeps the exact endpoints, shared intermediate and EtOH assignment on the second step.

The linked-fused-ring-route fixture starts with a directly linked arrow and an Alt-drawn free arrow. The editor adds the free arrow to the route and assigns its caption below the shaft. The render records the filled fused intermediate and the independently reversed, reshaped mechanism arrow.

The suggested-open-step fixture completes a one-sided arrow through the scheme editor after drawing the missing product. Both shafts and the EtOH condition retain their original positions. The artwork before and after the role assignment matches byte for byte in a headless SVG comparison.

The reversed-single-step control turns the mapped arrow of a three-step fork. Both ChemDraw 18 re-saves regroup the scheme. On reopening, Molsketch restores the three authored steps and preserves both captions and all 23 bonds.

The duplicated-mol-data files come from copying and pasting two annotated molecules in ChemDraw 18. The pasted artwork is offset by 10 pt in each direction and retains the original persistent tag names. Both sets of three captions recover their own atom and bond members.

The direct-curved-reaction control comes from two drags between ring interiors and a move of the final product. Both ChemDraw 18 re-saves retain the visible curves and introduce an extra step record. Molsketch opens the two authored steps with their shared intermediate. The independent ChemDraw SVG records both shafts and their two filled heads.

The acyclic-curved-route control links ethanol, acetaldehyde and acetic acid in two drags across the gaps. Both arrows follow the shared intermediate. The render records the circular and Bézier shafts and their clearance around the oxygen labels after undoing the move.

The clear-linked-bend control comes from bending the first arrow of a two-step route away from a nearby ring. The standalone walkthrough exercises the blocked bend and modifier override before committing the clear curve. The second arrow and all four molecules retain their positions in the independent ChemDraw SVG.

The wide-wavy-isotope control comes from a short bond edited in the standalone bond inspector. The wave fits between HO and the nitrogen-15 label. Both ChemDraw 18 re-saves retain the bond display and its local dimensions. The native SVG shows ChemDraw's single lobe. Inkscape retains the vector wave and both editable text labels. WordCraft renders the EMF and keeps its bytes intact in DOCX.

The compact coordinate control draws an ammonia-to-copper(I) bond with an isotope at the donor. The Molsketch render checks that the shaft stays visible and clears both labels. The independent ChemDraw 18 SVGs compare the 2.4 pt original shaft and the fitted 0.59 pt shaft at the same endpoints. The CDX and CDXML re-saves preserve the donor and acceptor positions and retain the original width for Molsketch.

The condition-first control draws a reaction arrow after placing EtOH, ammonia, Heat, and a distant note. ChemDraw 18 re-saves the three intended conditions and also adds Notebook above the arrow. The tagged CDX and CDXML native copies preserve the original positions and let Molsketch restore Notebook as standalone text. The earlier untagged re-save records the native assignment, and the SVG records the visible layout.

The RXN control comes from a two-step route drawn in the standalone browser. The downloaded step carries cyclohexanone, ammonia, the enol, and the shared oxygen map. The ChemDraw CDXML and SVG record its independent readback and placement at the native scale. Two further RXN files come directly from ChemDraw V2000 and V3000 saves of the exact-bond-length control. Both retain the E alkene, tetrahedral configuration, and elongated bond. [CTfile Formats](https://www.wincept.eu/toxlab/pdf/ctfile.pdf)

The CTfile repeat sheet starts from independently assembled V2000 and V3000 records. It checks the imported bracket silhouettes, a head-to-head repeat, and a ladder repeat with explicit pairs and non-sequential source bond IDs. RDKit independently reads the resulting SDF groups. [BIOVIA CTfile Formats](https://www.wincept.eu/toxlab/pdf/ctfile.pdf)

The pastel ring-fill sheet records all six approved swatches on benzene, a coloured 18-membered crown ether, and individually filled faces of quinoline. It captures layering under bond strokes, atom labels, and delocalisation circles. Focused tests cover face selection in spiro systems, history, motion, topology changes, and EMF paths. The synthetic closed-curve CDXML control checks a straight-sided fill with implicit closing and identifies its owner when two pages share atom coordinates.

The floating ring-fill fixture records a custom colour on one indane face and the original pastel on its neighbour. The ChemDraw 18 SVG shows both curves behind the shared bond. ChemDraw's native files retain both exact colours, and its SVG renderer differs by at most one level per RGB channel.

The nested ring-fill fixture shows two separately painted indane faces inside a pale-straw macrocycle. ChemDraw 18 renders the three exact colours in the same order beneath the bonds. Both native re-saves retain all three editable fills, all 34 bonds, and the two molecular identities.

The aldehyde sheet checks two orientations of lactaldehyde alongside propanal and benzaldehyde. The specimen uses an upright formyl carbonyl and an angled backbone. All four preserve the outer carbonyl join and their chemical identities.

The branched alkene sheet checks automatic stroke placement and explicit centring across E/Z geometries. The alkyl-chain fixture compares its continuous zigzag backbone and inset stroke against an independent ChemDraw SVG. The acyclic geometry sheet covers zero to four substituents. The angle matrix also checks axial continuity, separation, reflection, and endpoint reversal across 1,369 layouts. The private native SVG supplies 15 independent offset examples and 36 centred carbonyl controls.

The automatic-butene files are ChemDraw 18 re-saves of the standalone editor's CDX and CDXML downloads. Both carry the resolved offset and an invisible bond tag. The tests verify the recovered Automatic setting, the E configuration and agreement with the native SVG. Separate controls change the stored offset or move a neighbouring atom to check that the imported position is preserved in those cases.

The reflected fused artwork comes from a standalone indane and fishhook. An independent ChemDraw Flip Horizontal gives the same explicit double-stroke side, barb and angular sweep. The format tests compare its atom and arrow endpoint positions with the browser result after aligning their origins. The native SVG puts the shared inner stroke endpoints within 0.003 pt of the browser render.

The fused ring with an exocyclic double bond comes from the standalone drawing with live brush switching. The ChemDraw 18 CDX re-save retains all ten atom positions and the 11 bond orders. The expected render records the single shared edge and the two exocyclic strokes.

The terminal stereo sample preserves both the alkene configuration and the wedge while the halogens pivot. Its ChemDraw CDXML re-save retains the same stereochemical SMILES and wedge direction, with atom coordinates within 0.003 pt of the browser export.

The flipped alkene sample reflects the branch with the stereocentre across the double-bond axis. The hash preserves the stereocentre. ChemDraw opens the browser's CDX and re-saves the double bond as **Z** and the neighbouring centre as **R**. Its CDXML and SVG are independent round-trip controls.

The stereochemical descriptor sample follows a canvas alkene flip and a stereocentre inversion. Both ChemDraw 18 re-saves retain **(S)** and **(Z)** and the same stereochemical SMILES. Their text positions can differ from Molsketch's placement. The separate native control checks both configurations of lactic acid and both alkene geometries, including the original italic type and label positions.

The authored stereo-group sample uses two relative centres and a separate mixture centre. The native binary re-save establishes the actual enhanced-stereo bytes and marker tag names. Both native saves retain all three markers and the original CXSMILES. The older browser CDX is retained to check migration of the shifted codes and prefixed marker names.

The oxonium and pyridinium sample comes from a standalone drawing. A five-membered ring shares the oxygen of a written alcohol, and a methyl sprout alkylates a pyridine nitrogen. The visual baseline captures both superscript charges and their surrounding bonds. The ChemDraw binary re-save verifies the charges, hydrogen counts and canonical identities.

The N-Boc-glycine sheet checks the specimen's regular 120° backbone. The same attachment rule used during editing gives the Boc label room along its existing axis.

The compact label clearance sheet checks two 9pt bonds and a 12pt N–O link. It captures both atom-label gaps and the remaining visible shafts at the reference font size.

The anchored reaction sheet checks caption alignment to the visible positions of complete molecules and an equilibrium arrow. It retains the artwork's chemistry and the editable link from the reaction conditions to their arrow.

The rich reaction caption sheet checks centred multiline conditions with formula subscripts and italic text. A command edits the time in place while retaining the caption's styling and its reaction link.

The `caption-leading` sheets pair controlled CDXML input with SVGs exported by ChemDraw 18. Baseline comparisons cover 79 Helvetica and Arial captions with mixed sizes, weights, accents, scripts and blank rows. The sheets also retain Times New Roman samples for future font measurements.

`ring-around-spectator.cdxml` is the standalone result after aiming a five-membered ring away from an isolated water label. Its regression render keeps the 60° attachment, both regular rings and the original label position.

`template-label-clear.cdxml` records an oxane chair attached by dragging away from a larger water label. The render shows the original ethyl bond, 18 pt lettering with a 13.5 pt subscript and clear space under the template's bold edges.

`bond-sprout-past-label.cdxml` and `chain-beside-label.cdxml` record two blank-canvas sketches where the proposed path crosses the lettering of an isolated water label. The terminal ether branch takes the clear 120° direction and the four-bond extension keeps its first bond while switching the rest of the zigzag.

The tilted arrow sheet checks upright conditions above and below a reshaped shaft, with clearance that accounts for the horizontal text widths.

The formatted atom label sheet lays out pasted isotopes, hydrogen counts, charges and a condensed acid with the same scripts as typed formulas. Its SMILES check covers the two charged atoms and the expanded acid.

The joined spiro sheet checks a whole-ring translation and shared-carbon join. The two rings retain their authored geometry and the resulting connection table matches [PubChem CID 135982](https://pubchem.ncbi.nlm.nih.gov/compound/135982).

The natural-product panel captures 20-hydroxyecdysone and Kanamycin A at the reference scale. It checks stereochemical identity and composed label clearance, including the explicit placement of a hydroxyl next to a glycosidic oxygen. The structures use public connection tables. [20-Hydroxyecdysone](https://pubchem.ncbi.nlm.nih.gov/compound/5459840) · [Kanamycin A](https://pubchem.ncbi.nlm.nih.gov/compound/6032)

The equilibrium sheet captures straight and curved arrows with equal and unequal shafts. The native arrow sheet and optional private reference supply independent shaft and head contours for the straight cases.

The Bézier equilibrium pair records a blank-canvas drawing with both controls dragged and a 60% shaft ratio. Both native re-saves move the group. Independent ChemDraw SVG exports measure the shafts and barbs after each native save.

The shallow-head sheet compares full heads, fishhooks and balanced equilibrium arrows at straight and four shallow angles. The independent ChemDraw SVG checks the sixteen bent head profiles before the single-barb join is aligned. The native CDX re-save checks the editable shaft and head settings. This catches collapsed and oversized heads as a bend passes through straight.

The tight-equilibrium-full-heads fixture is drawn in Molsketch with a 12 pt span, 8 pt shaft separation, and 3 pt shafts. Its expected render captures the join to each filled head. The format test checks the four editable curves in CDX and CDXML and recovery of the arrow as a single object.

The long-shallow-equilibrium case comes from a standalone 400 pt arrow bent by one screen pixel with the snap override. The native SVG keeps both shafts near 396 pt. The paired CDX and ordinary-arrow CDXML re-saves restore the original bend in Molsketch. The ChemDraw equilibrium image shows a rise of 0.70 pt for the original 0.40 pt rise.

The crossing control compares ten cut stroke and wedge outlines against the native ChemDraw SVG. It covers explicit drawing order, skewed intersections, a bold bond over a double bond, and a split stereowedge.

The custom-abbreviation sheet pairs drawn Cbz and lactoyl groups with their condensed forms. Focused tests check attachment and internal geometry, hidden bond style, and chemical identity after reflection and file reopens.

The linker sheet pairs condensed and expanded carbamates with different connections at each end. Its companion tests also cover three attachments, restoration of the original coordinates, ordered native fields, and partial copies with a vacant position.

The CTfile abbreviation sheet uses an SDF with an N-Boc-L-alanine V2000 record and a dimethyl ether of ethylene glycol V3000 record. Coordinates were generated with RDKit, and the two superatom groups use standard membership and crossing-bond fields. The tests check the two labels, the linker ports, and both record properties. [CTfile Formats](https://www.wincept.eu/toxlab/pdf/ctfile.pdf)

The linked-reaction sheet captures a two-step oxidation with a shared intermediate, linked captions and atom maps. The neutralisation sheet adds two plus signs, four participants and manual atom maps. Format tests check the scheme links, copy/removal behaviour, native group references after ungrouping, and all six schemes and nine steps in a local reference copy.

The suggested sequence sheet links a methylation and bromination from their geometry, with the second arrow drawn first. It checks that the shared intermediate, methyl iodide co-reactant, separator, and captions reach the arrangement step with their roles intact. Focused tests cover vertical arrows, nearby competing participants, and existing atom maps.

The branched layout sheet shows two routes to methyl 4-ethylbenzoate. The routes share the starting acid and final ester, with independent arrow endpoints, upright captions, and room for the diagonal shafts. Focused tests check the native reaction references, stable layout, later co-reactants, and cycle handling.

The mapped oxidation sheet retains a ¹³C label as an alcohol becomes a ketone. The command plan pairs a terminal methyl manually and suggests the remaining pairs. Focused tests check explicit isotope matching, symmetry with manual anchors, untouched artwork, and native reaction map fields.

The reaction SMILES esterification sheet imports two reactants, a proton as the agent, and two products, with editable plus signs and a linked arrow. Reaction transfer tests cover wide map numbers, one-sided maps, equivalence classes, isotope and stereochemistry, and independent records for multistep schemes.

The extended reaction sheet starts with one phenol. Extending from the molecule and then from the first linked arrow makes two editable copies. The plan modifies each copy into the next product and keeps the intermediate shared. Focused tests cover preview cancellation, branch placement, undo, and removal of obsolete automatic pairs after a product atom changes.

The ecdysteroid edit starts from the 20-hydroxyecdysone used in the specimen. It copies the scaffold into a reaction and changes one secondary alcohol to a ketone. The comparison uses an independently specified product SMILES. Tests cover explicit hydrogen counts, an adjacent stereocentre, and stale stereo flags in imported CDXML.

The cleanup sheet shows the same esterification before and after cleaning one atom in each participant. It checks the positions of both molecules, the retained linked arrows and conditions, and the identity of both stereocentres.

The stereo and generic attachment control uses a reversed internal bond order to check that a condensed NHCH3 and its host agree about the hashed wedge. It also checks that OR keeps a generic R when expanded and round-tripped in CDX and CDXML.

The fused-template sheet checks an upright three-ring framework and a fused pair of chairs. The accompanying source tests cover single connection tables for native imports, retained bond styles and stereochemistry when a template needs reflection.

The transform sheet uses native hydroxyl labels to compare a source molecule, a half-turn and a larger copy. It checks outward labels, fixed type sizes and retained chemistry.

The import-style sheet compares an imported CDXML fragment at its source size and with the drawing’s bond dimensions and typography. It checks both chemical identities and preserves the imported caption’s colours, emphasis and relative text sizes.

The custom-label doublet sheet compares the standalone CDXML download with a ChemDraw 18 SVG export. It covers a short label, longer labels with literal middle dots, a coloured and bold run, and an already positioned electron. Both ChemDraw re-saves retain the four attached electrons. The tests measure dot radii in the native artwork and reopen the saves for editing.

The attached-template sheet checks a chair joined through a labelled oxygen and a decalin attached to an ethyl chain. It checks both identities, the bond-to-label gap, bold chair edges and the upright shared bond of the fused ring.

The rotated reaction template shows two vertical shafts with upright conditions. The independent ChemDraw SVG records the artwork. The separate grouped-route ChemDraw re-save exercises recovery after ChemDraw assigns all three molecules in an artwork group as one reaction participant.

The three-chair attachment sheet comes from the standalone walkthrough. It captures the automatic template angle beside two fixed rings and a second attachment aimed by dragging. The tests replay the first join headlessly and compare both ChemDraw 18 re-saves against the authored coordinates, bond displays, and chemical identity.

The Kanamycin A drawing comes from three chair templates placed on a blank canvas and joined at two shared oxygens. The tests compare the command-plan geometry, check 15 assigned centres against ChEBI, and re-open both ChemDraw re-saves. The expected SVG retains the bold chair edges, all drawn stereo marks and the clearance of the left-facing hydroxyl beside the glycosidic oxygen. [ChEBI:17630](https://www.ebi.ac.uk/chebi/CHEBI:17630)

The ordered-stereocentres control takes two assignments from a ChemDraw 18 save and removes their visible wedge and hash strokes. The expected SVG has plain bond lines. Tests check the two absolute configurations through SMILES, MOL/SDF, editable SVG and native formats. ChemDraw's own editing and re-save step clears both assignments in the control. [ChemDraw bond ordering](https://chemapps.stolaf.edu/iupac/cdx/sdk/properties/Atom_BondOrdering.htm)

The ordered-chemdraw control is the browser’s opt-in CDXML export of the same structures. The expected SVG shows one wedge at the centre with implicit hydrogen and a wedge and hash at the four-ligand centre. Each native fixture comes from centring one of the actual browser downloads on the page in ChemDraw 18 and saving it. Both assignments and all relative atom positions survive.

The bridge sheet fits shallow carbon, oxygen and nitrogen bridges to fixed six- and seven-membered rings. It checks one- and two-atom paths, printed label clearance and the chemical identity of all four molecules.

The mixed bridge control joins benzene and cyclohexane through O–CH₂–NH using the standalone preview. ChemDraw 18 re-saved both editable files. The browser walkthrough reopens them and verifies the bridge sequence and molecular identity.

The bridged reaction control attaches a spare ring to the shared intermediate in a two-step route. ChemDraw 18 re-saved both formats. Molsketch reopens the two steps, their conditions, and both attachments on the separate curved arrow.

The two-sheet control extends the mixed bridge document by drawing benzene below its first sheet. Both ChemDraw 18 re-saves retain the original print settings, two printable sheets and all 22 bonds. The browser walkthrough checks the page grid and chemistry after reopening.

The upper-left extension draws the second structure above and left of the imported sheet. Both native re-saves retain the displayed structures and all 22 bonds on the expanded 2 × 2 grid. The browser walkthrough also verifies the original canvas geometry through editable SVG.

The template sheet captures cyclohexane and oxane chairs, a symmetric norbornane bridge inside a regular hexagon, and decalin with an upright shared edge. It checks reusable placement and all four molecular identities. The generated-bicyclics sheet checks the regular outer rings and symmetric bridges for norbornane, 7-oxanorbornane, bicyclo[2.2.2]octane and nortropane from SMILES.

The Ouabain assembly comes from a blank-canvas template workflow. Hovering over the steroid’s hydroxyl previews a shared oxygen and loss of its hydrogen. The browser verifies both join modes, cancellation, history, and four editable reopens. Both ChemDraw 18 saves retain the same wedges and connectivity. The independent SVG was exported from the moved and re-saved CDX.

The stereochemical template sheet checks a 5α-androstane scaffold, both D-glucose anomers, and a β-cellobiose assembled from two β-D-glucose units. The expected identities come from [PubChem CID 94144](https://pubchem.ncbi.nlm.nih.gov/compound/94144), [ChEBI α-D-glucose](https://www.ebi.ac.uk/chebi/CHEBI:17925), [ChEBI β-D-glucose](https://www.ebi.ac.uk/chebi/CHEBI:15903), and [ChEBI β-cellobiose](https://www.ebi.ac.uk/chebi/CHEBI:36217).

The enhanced-stereo sheet uses two RDKit-generated V3000 SDF records. The first mixes absolute, relative and mixture groups. The second reuses the relative group number and must remain independent when both records are placed in the editor. The tests check edited SDF records, extended SMILES identity, and editable SVG. [RDKit enhanced stereochemistry](https://www.rdkit.org/docs/RDKit_Book.html#support-for-enhanced-stereochemistry)

## Independent targets

native/ contains independent ChemDraw 18 SVG exports of **synthetic test drawings**, created locally for this project, with their CDXML inputs. The label-direction and isotope/ammonium MOL sources are included. The lactic-acid case came from a generated MOL; the arrow cases were generated and manipulated in separate test documents. The typography input was exported by molsketch and translated inside the native page before capturing its native SVG. None contains artwork from the user's private Structures.cdx.

ChemDraw 18 saved the native lactic-acid CDXML from the previous MOL transfer control. The mixture marker is compared with the corresponding native SVG and the saved text ink bounds. Tests check visibility, ownership, edits and CXSMILES, as well as copied and re-exported labels.

The three curve-spacing sheets contain 27 ChemDraw 18 controls for doubled closed curves. The measured gap follows BoldWidth across two document styles, nine spacing choices and several combined outline flags. Tests measure the offset from the native path, verify picking on each painted edge, and check the gap and shaded interior independently. The editable doubled-curve snapshot keeps its spacing field and two transparent-gap contours.

The aromatic oval probe in transfer/ and its native re-save record ChemDraw 18.0’s bond-order rewrites. The re-save is preserved as evidence of the conversion behaviour.

The aromatic curve controls preserve excerpts of the input and the ChemDraw 18 re-save. They cover native ovals, closed curves with centred alternating bonds, and closed curves with order 1.5. The separate benzene review fixture is extracted from the earlier native ring controls. Its circle surrounds six saved single bonds, which trigger the review notice.

The aromatic ring controls retain centred source circles and the native ChemDraw save for six cases at the reference scale. Their tests verify the order rewrites and the chemical identities of the three successful rings. The aromatic native-transfer snapshot opens actual molsketch CDXML containing three editable native circles and two editable bond-line fallbacks.

The aromatic round-trip drawing was made in the standalone editor. ChemDraw 18.0.0.231 saved both native exports. Import tests verify the canonical SMILES and compare all six circle centres and radii against the original drawing.

The native graphic control records four rectangles, two circles, and an angled oval. It checks rectangle and oval contours against the ChemDraw SVG, circular radii, fill and stroke colours, and the connection table that ChemDraw actually saved. A nearby circle caused ChemDraw to change one single bond to order 1.5 in the source control. The standalone edit checks that moving, rotating, and recolouring a different frame preserves that saved connection table.

The drawn-shapes case uses a ChemDraw CDX re-save of the standalone drawing. It records a teal frame and a plum circle centred on cyclohexane. The exported closed curve keeps the circle separate from the six single bonds. The browser walkthrough also reopens each of its editable exports to check all three outlines and their colours.

The rounded reaction frame comes from a standalone drawing with a corner radius of about 9.2 pt. The walkthrough uses the corner handle, checks the frame dimensions and reopens the editable drawing with both molecules and their linked arrow.

The closed-shape-styles input pairs three synthetic curves with a separate carbonyl. Its ChemDraw 18 SVG records the foreground colour for both paint operations, the 0.05 pt filled outline and the combination of bold and dashed outlines. The standalone walkthrough moves a curve, edits its appearance and reopens all three editable exports.

The six-seven-ring-fusion case uses a ChemDraw CDX re-save of the ring drawn after switching to the clear side of a shared edge. The native save retains all 11 positions and 12 single bonds. The browser workflow verifies the occupied face preview, live Option override, Undo, Redo and both editable reopens.

The duplicate-route case records the ChemDraw CDX re-save of two mapped routes drawn and duplicated in the standalone editor. Each route has its own shared intermediate, two conditions and a mapped atom pair. The browser test reopens the native file alongside both exports and checks that each map points to its own molecules.

The clear-duplicate case records the ChemDraw 18 CDX re-save of a decalin duplicated with the keyboard beside a cyclohexane. Both decalin molecules retain their pastel ring fill, and all 26 atom coordinates agree.

The queued-reaction-pastes case records the ChemDraw 18 CDX re-save of a two-step route and three clipboard copies placed without moving the pointer. All four rows keep their own shared intermediate, and the re-save retains all eight steps and caption positions.

The closed-circle controls contain an independent ChemDraw CDXML save and a ChemDraw CDX re-save of the standalone export. They check that all 11 decalin bonds stay single and that the nearby curve opens as one editable oval.

The directly drawn route records two Arrow drags between three rings. The native CDX and CDXML saves verify its shared intermediate, both reaction SMILES lines and the coordinates of the atoms and arrow ends.

The moved reaction route records two arrows and an upright condition following a shared fused intermediate. The ChemDraw CDX and CDXML saves retain the drawing and keep the follow setting available in Molsketch.

The esterification walkthrough draws all four molecules on the canvas and links them through two plus signs in one Arrow drag. The native re-saves preserve the four chemical identities and the ordered pair of separator links.

The isolated-formula sheet pairs 24 generated labels with a ChemDraw save. The test compares label order across the sheet and typography for the nine hydrogen-first examples. The water walkthrough records a brush-placed molecule and two typed formulas. Both native re-saves retain their chemical identities.

The separately verified ChemDraw re-save of the structure specimen checks 11 molecular components, eight groups, and four arrows against the authored drawing. It uses publicly specified molecules.

Native SVG files are independent visual targets. The expected/ files are snapshots of the editor's current behaviour. A snapshot match detects side effects; it does **not** establish equivalence to ChemDraw.

The 36 native label endpoints are also compared numerically on every test run. The current largest difference is 0.267pt; automatic label origins agree within 0.015pt, limited by CDXML's rounded coordinates. These tolerances must be tightened as fidelity improves.

Known differences remain: bond joins, wedges/hashes, some angled clearances, enhanced-stereo annotations, Bézier head profiles/endpoints, and curved-arrow joins. Native SVG text positioning also differs slightly from native CDXML baselines. Add focused numerical comparisons as each discrepancy is resolved, rather than accepting new snapshots as evidence that it is fixed.

The constructed-ring target checks seven inner double-bond strokes against native SVG rectangles. Their endpoint difference is below 0.0052pt, with a 0.01pt test limit. The bond-contour sheet adds eleven endpoint and width comparisons across explicit sides, stretched and bold rings, an offset carbonyl and triples. Native relative spacing follows the bond lengths in the imported drawing. Within molsketch, stretching a bond keeps its stroke spacing in points. The stretched-multiple-bonds sheet and the browser drag test cover double and triple bonds. Optional private-reference checks cover 81 unlabelled offset doubles within 0.01pt and five labelled examples within 0.1pt.

The corpus currently has 66 cases and fourteen independent native targets. It includes page-edge isotope placement, charge and formula styling, inferred halide and carbon hydrogens, and explicit MOL radical valences. The isotope/ammonium case checks molecular identity. transfer/copied-typography.cdxml captures the browser SVG clipboard and combined CDXML export. The atom-property sheet uses an independent native render of the included synthetic MOL. Command-driven cases cover grouped reaction artwork, condensed and expanded abbreviations, stereochemical identity after transforms, and shared chain and ring operations, including 3–12 rings, fused aromatic systems and unsaturated spiro junctions. Preserving the native groups adds an SVG wrapper to the label-direction and atom-property snapshots. Their paint order and shape and text attributes agree with the earlier snapshots.

transfer/grouped-reaction-native-ungrouped.cdxml is ChemDraw 18’s save after ungrouping the synthetic reaction. Explicit caption interpretation settings keep `MeOH` as text. The saved arrow, both molecular identities and all 13 atoms and 11 bonds match the source.

transfer/arc-controls.cdxml and native/arc-controls.svg capture 18 independent circular and elliptical arrow controls at the reference line width. Focused contour checks cover both sweep directions, short arcs, full heads, fishhooks and paired heads. The suite allows 0.003pt for shafts and 0.04pt for heads. The command-driven circular arrow case also checks editable interchange.

The reference-style lactic-acid target checks the shared corner and both carbonyl stroke endpoints against the native SVG within 0.001pt. The 25 affected snapshots add angular join polygons or extend centred double-bond strokes. The exact SVG comparison confirmed that the other geometry, labels, and drawing data stayed the same.

transfer/stereo-controls.cdxml and native/stereo-controls.svg capture the reference-scale synthetic stereobond sheet reopened and rendered in ChemDraw. Five solid wedge contours agree within 0.001pt. Eleven unlabelled hash bars agree within 0.01pt, and four bars on a hash to oxygen agree within 0.06pt. The two native lactic acid examples cover a solid wedge and ten hash bars independently. The optional reference checks pair 107 polygons, with unlabelled examples within 0.01pt and labelled examples within 0.084pt. Ten reviewed baseline updates change only the stereobond outlines.

The hollow-wedge controls compare ten stroked perimeters with a ChemDraw 18 SVG and CDXML re-save. They cover terminal, connected, labelled, reversed, shortened and locally styled wedges. The bromopyrrolidine comes from the editor's bond drawer. Its native CDXML re-save comes from reopening the browser CDX in ChemDraw 18.

The separate-hash-junctions sheet places reference-scale hash bars beside a centred double bond, a triple bond and a hollow wedge. In the browser walkthrough, moving the double bond's second stroke restores a bar that now has room. Undo restores the centred drawing.

The compact-isotope-hollow-wedge control comes from the bond inspector on a 12 pt connection to nitrogen-15. Both ChemDraw saves retain its bonded isotope and hollow direction. The native SVG cap sits about 0.49 pt closer to the stereocentre than the Molsketch cap.

New generated artwork follows the supplied reference's style, rather than ChemDraw's bundled settings. transfer/reference-style-lactic-acid.cdxml is the actual production browser's New → Insert export, with SMILES stereochemistry checked through the clipboard. native/reference-style-lactic-acid.svg is ChemDraw's independent render of that compact input, reopened without an import warning. Its reference dimensions, 10pt labels and remaining wedge/clearance differences are visible in the gallery. The 27 reviewed default-style baseline updates leave the imported/native examples unchanged. Optional private tests compare the defaults directly with the source CDX's style, label sizes and median bond length.

transfer/bond-contours-input.cdx retains the exact automatic/manual position flags and dashed-secondary input used for the native bond sheet. native/bond-contours.cdxml and .svg capture ChemDraw's result, including its order-2 to order-1.5 normalization for Display2=Dash. Source-property tests retain untouched automatic flags through local-width edits.

native/dashed-double-transfer.cdx is ChemDraw 18’s re-save of the standalone dashed-double walkthrough. ChemDraw displays solid strokes and retains two order-2 bonds. Molsketch restores the dashed secondary stroke on the first bond and both dashed strokes on the second. The expected render and canonical SMILES check both parts of the round trip.

transfer/bond-style-edits-input.cdxml is the actual production browser export after one previewed command batch and Undo/Redo verification. native/absolute-spacing.cdxml and .svg retain its native result. Field tests verify document/local absolute spacing, widths, side changes and clearing a secondary display. **The native contours differ from the requested absolute gaps.** This case records that unresolved discrepancy; its snapshot is not evidence of visual equivalence. Both chemical exporters warn until the native transfer is corrected. Relative spacing has separate passing native contour comparisons. The mixed-spacing drawing checks the precedence of a local percentage or point value over the document's default. Clearing absolute spacing on the saved native control exercises both the signed marker and the previously projected unsigned values.

transfer/constructed-rings-input.cdxml is the actual browser export from manual aromatic-ring fusion followed by command-driven pyrrole construction. native/constructed-rings.cdxml and .svg are ChemDraw 18's saved chemical result and independent render. The native result preserves 15 atoms, 16 bonds, molecular identities and the NH hydrogen count, without unspecified-node warnings. Coordinate comparisons allow only its two-decimal CDXML rounding; geometric and chemical retention do not prove exact native line-join artwork.

native/long-reaction-condition.cdx is a ChemDraw 18 re-save of a two-step route drawn in the standalone editor. The caption retains its position above the first step, with clear space between the text and both neighbouring molecules. The browser verifies both editable exports and this native re-save.

native/edited-reaction-condition.cdxml is ChemDraw 18’s re-save of a compact two-step route after an inline edit expanded its linked condition. The expected render covers the new caption and its clearance above both neighbouring rings. The browser checks the same artwork and assignment when reopening the file.

native/grown-intermediate-condition.cdx is ChemDraw 18’s re-save of the standalone bond-growth walkthrough before caption link tags were added. It retains both captions and their positions but drops the distant caption’s link to the first step. The tagged browser export in transfer/grown-intermediate-condition.cdx provides the matching input for omission and reassignment controls. native/grown-intermediate-tagged-native.cdx and .cdxml are ChemDraw 18 re-saves of the tagged exports. Both omit the distant caption’s native link and retain the tags, so Molsketch restores the assignment on reopen. The CDX positions are exact and CDXML rounds them by at most 0.005 pt.

native/ecdysteroid-epimer.cdx and .cdxml are ChemDraw 18 re-saves of the reference ecdysteroid redrawn from a blank canvas and inverted at one side-chain centre. The two bonds that mark that centre swap wedge and hash. Both re-saves retain all 11 oriented stereobonds and the same epimer. CDX retains all 34 atom positions exactly, and CDXML rounds them by at most 0.006 pt.

native/fitted-fused-stereo.cdx and .cdxml are ChemDraw 18 re-saves of the pointer-drawn dimethyldecalin. The standalone walkthrough aims the wedge brush along a short bond and sprouts the opposite hashed branch at the other junction. Both re-saves retain the stereochemical SMILES, all 13 bonds and atom positions within 0.004 pt.

native/ecdysteroid-unknown.cdx and .svg come from ChemDraw 18 after marking that centre unknown in Molsketch. The sample keeps nine oriented stereobonds and one wavy bond. The wavy bond’s Bézier controls agree with the native wave within 0.001 after aligning and scaling along its axis. The oxygen end differs by 0.187 pt along the axis.

native/added-co-reactant.cdx and .svg record the ChemDraw 18 re-save of a standalone route after adding a co-reactant and a centred separator. The re-save retains both step identities, the separator's link and position, and every atom position.

transfer/detached-shared-product.cdxml is the standalone Unlink participant export with the detached intermediate still beside the first arrow. Both native/detached-shared-product-resaved files retain the artwork and reassign the intermediate as the first step's product in their native tables. Tests check Molsketch's restoration of the deliberately open end, the still-linked second step, the Heat condition and the original positions.

transfer/dragged-coproduct.cdxml and native/dragged-coproduct.cdx record a two-step route with a free 12 pt text plus dragged into its product gap. The ChemDraw 18 re-save preserves the sign's baseline and size, every atom position, and both step identities. Molsketch reads the second step's separator association from the saved tag.

transfer/split-intermediate.cdxml and native/split-intermediate.cdx record a route after erasing a bond in its shared intermediate and repositioning the two pieces. ChemDraw saved the connected steps as separate schemes in reverse order. On import Molsketch joins the uniquely tagged, still-connected steps and restores their order. Both conditions and both molecular fragments remain assigned.

native/cut-tagged-intermediate.cdx and .cdxml are ChemDraw 18 re-saves after the standalone Eraser cuts the shared intermediate in native/tagged-intermediate.cdxml. Both keep 19 atoms, 18 bonds and two shared participants. ChemDraw reverses their order in both role lists, and the sample tag stays on the six-atom fragment. The browser test reopens both files and checks bond-ordering references, participants and tag ownership.

## Reviewing changes

transfer/doublet-resources-input.cdxml records the corrected exporter output for the synthetic atom sheet. transfer/doublet-resources-native.cdxml is ChemDraw 18's saved result from an XML-equivalent control with its resource tables before the page. The doublet remains chemically identified, without an unspecified-node warning. Moving only the tables resolved the CDXML failure; FractionalWidths-only and InterpretChemically-only controls did not. These are interoperability evidence, not additional independent visual targets. The separate binary CDX doublet issue and native triplet normalization remain under investigation.

~~~
npm test
npm run visual:render
~~~

Open target/visual-regressions/index.html to compare current artwork, recorded editor baselines, and available ChemDraw targets. Each row uses one display scale in document units, so padding or crop differences do not independently enlarge the native fonts. Click artwork to inspect its full SVG. Test failures leave actual renders there; CI retains the review artifacts.

After inspecting an intentional change, explicitly record its new editor baselines:

~~~
npm run visual:render -- --record
npm test
~~~

Normal tests never rewrite expected renders. Review baseline diffs alongside the implementation. Keep the independent native targets unchanged unless deliberately recreating the test in ChemDraw; record the reason when replacing them.

The drawn amide fixture captures two lone pairs placed by repeated clicks on methylamide, with one hydrogen and a circled minus. The bracket fixture is ChemDraw 18’s CDXML re-save of a drawing with a double dagger and overall minus at the upper right. Both have expected SVG renders and standalone editing tests.

The written radical sites come from two typed labels in the standalone editor. The keyboard, symbol brush and atom inspector adjust NH₂ and ¹⁸OH to doublets with one and zero hydrogens. The ChemDraw 18 CDXML re-save of the browser CDX keeps the isotope and both electron marks.

The moved doublet comes from dragging the inline bullet of the saved ethyl radical. Its native CDXML re-save records the relocated dot and two hydrogens. The SDF of the written radical sites verifies that generated inline bullets can be dragged after import as well.

The fixed-inline-charge control pairs a right-justified nitrogen-15 methylammonium label with a centred methylamide label. The standalone editor separates the signs and exports the edited CDXML. The expected SVG records the remaining formula positions. ChemDraw's CDXML re-save and independent SVG retain both ions and separate signs with its own label placement.

The bond-length control scales a pointer-drawn fused bicyclic reactant using one stationary bond. The browser CDXML and ChemDraw SVG preserve the new ring dimensions, fixed reference bond and adjusted arrow. Both show the vector panel as the native-format placeholder.

The annotated repeat fixture captures direct keyboard and pointer edits on the round brackets of a branched repeat. Its ChemDraw 18 CDXML re-save retains both repeat units, the head-to-head pattern, and the overall minus and dagger alongside the separate repeat label.

The aromatic native alternatives are independent ChemDraw 18 CDXML and SVG saves of synthetic benzene and naphthalene controls. The test compares bond orders, the surviving reference tags, and the native stroke geometry at the midpoint of a naphthalene bond.

The reviewed naphthalene fixture is ChemDraw 18’s CDXML re-save of the recovered browser CDX. ChemDraw retains all 11 editable bonds. Molsketch restores both circles from the depiction settings on reopening.

The cleaned bridged alcohol starts as a pointer-drawn ring with an oxygen bridge and a wedged hydroxyl. The expected render records geometry cleanup after a deliberate distortion. ChemDraw 18 re-saved the CDXML and supplied the independent SVG. Separate generated cages cover rim substitution, substituted bridge atoms and geminal groups.

The bridge clearance fixture is a ChemDraw 18 CDX re-save of a two-step drawing constructed in the browser. The bridge passes through the original condition position. The edited artwork has a shorter outgoing arrow and places the long condition above the new ring. Molsketch restores the condition links on reopening the native re-save.

The caption-gap fixture is a ChemDraw 18 CDX re-save of a browser drawing with a separate curve above two linked steps. ChemDraw and Molsketch both pick the curve through the gap. The saved file retains the spaces, three arrows, and two linked steps.

Add each newly fixed rendering bug to this corpus. Extend the independent targets across more structures, fonts, scales and destination applications as those workflows are verified. The private full-reference checks remain optional local tests.
