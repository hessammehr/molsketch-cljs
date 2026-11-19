# Approved capability checklist

The full goal remains active. A checked entry records implemented and verified behaviour, not completion of its whole area. The original ChemDraw reference and its unsaved work must never be modified; use a separate local duplicate. Keep that private fixture out of the repository. Its measured appearance is the style authority, independently of ChemDraw's bundled settings or template library; future templates must inherit that style.

Measured typography evidence, native vector comparisons, and remaining visual differences are recorded in [visual fidelity checkpoints](visual-fidelity.md).

## Foundations

- [x] ClojureScript development build and executable Node regression target.
- [x] Immutable molecular operations, isolated history, and preview/commit gesture transitions.
- [x] One undo step per completed drag; cancellation, redo, and stale-selection cleanup.
- [x] Shared canvas/SVG renderer with explicit drawing styles.
- [x] Permanent synthetic structure corpus, complete SVG snapshots, independent ChemDraw targets, chemical/format checks, and a review gallery in normal tests and CI. Render every case through Reagent as well as the SVG exporter to catch browser markup errors.
- [x] Remove the unused legacy module scanner; dependency audit reports no vulnerabilities.
- [ ] Consolidate legacy modules as their remaining useful operations migrate; preserve a small, coherent codebase.
- [ ] Production build and browser verification for every delivered milestone.

## Drawing and interaction

- [x] Use the same sprouting geometry for Bond clicks and number shortcuts. Verified 120° placement, explicit hydrogen substitution, label hit testing, and minimum visible stroke length on OH and NH₂ throughout snapped drag directions.
- [x] Keep eight controls in the default toolbox and group secondary actions under File, Edit, and Tools. Verify a pointer and keyboard workflow in the React host for a two-step drawing with three edited molecules, two captions, reaction roles, atom mapping, CDXML export, and save to an entry.
- [x] Open bond types and ring sizes from the Bond and Ring controls. Show drawn bond previews and their shortcuts. In Labo, verify text placement, keyboard access to the choices, and click, drag, 0 and 1 directly over OH and NH₂ labels.
- [x] Edit common elements and bond types from a menu at the item. Verify right-click, keyboard menu navigation, one-step Undo, SMILES export, and middle-button panning with the Text tool.
- [x] Pick and highlight the drawn strokes of a bond, including offset double bonds, wedge edges and gaps at crossings. Verify keyboard and right-click edits on both bonds of a crossing in Labo.
- [x] Keep acyclic double bonds connected at a single unlabelled junction and support L, R and C placement shortcuts. Verify Ketcher caption scripts, the Labo quickstart imine, and placement edits with Undo.
- [x] Replace an element with its chemical defaults while retaining its bonds and label typography. Verify right-click and keyboard replacement, no-op selection of the current element, and explicit isotope and charge overrides through the headless agent, SMILES, CDX and CDXML.
- [x] Paste Unicode isotope, hydrogen and charge scripts into the atom editor. Keep supported condensed groups expandable and preserve custom label text. Verify clipboard input, visible terminal bond strokes, SMILES identity, and CDXML, CDX and SVG readback.
- [x] Preview horizontal layout for linked sequences. Space molecules and plus signs using their visible widths, clear arrow ends, and centre conditions above or below the shafts. Verify preview toggling and export in the React host, plus a rendered control with a co-reactant and one shared intermediate.
- [x] Arrange acyclic forks and joins with separate arrow endpoints at shared molecules. Place later co-reactants and their plus signs beside an existing intermediate. Exercise the preview and CDXML export on a route drawn in Labo.
- [x] Extend a reaction from an existing molecule or a linked arrow with a single product. Verify a cancellable preview, Undo and Redo, in-place product edits, and mapped CDXML from a route built by copying its intermediate.
- [x] Use the same bond-order editing logic in the inspector, shortcuts and agent. Verify an alcohol-to-ketone edit on a copied 34-atom ecdysteroid, including explicit hydrogen updates, neighbouring stereochemistry and retained atom pairs.
- [x] Recreate the reference's 34-atom ecdysteroid from a blank standalone canvas. Fuse four rings, draw the branches, set the bond orders, and add all eleven wedges and seven oxygen labels. Reverse an existing wedge with a brush click and undo it. Reopen both browser downloads in Molsketch and check the stereochemical SMILES against the saved reference.
- [ ] Compare common editing and multistep drawing workflows directly with the installed ChemDraw for interaction count, layout quality, and chemical round-trip fidelity.

- [x] Bond creation, angle snapping, atom joining, moving, rectangular selection, and connected-component selection.
- [x] Select a molecule from an atom or bond with the context menu, Shift-V or a modified double-click. Keep a selection together when dragging from an internal bond. Verify rigid movement of an ecdysteroid in Labo, deletion of the selection with the pointer over a neighbour, and Undo of both edits.
- [x] Cut explicitly selected artwork to the editable SVG clipboard. Verify one-step Undo, a grouped mapped reaction pasted at a new position in Labo, and preservation of the source when the clipboard fails or the drawing changes during the write.
- [x] Preview joining a whole selected molecule at a shared atom. Keep the target position and the moving fragment’s internal geometry. Verify cancellation, valence and isotope checks, and one-step undo. Recombine plain sibling CDX/CDXML connection tables after joining and preserve annotated tables with a warning.
- [x] Regular rings, alternating bonds, and bond fusion.
- [x] Element changes, multiple bonds, wedge/hash rendering, inferred hydrogens, charges/isotopes in the model.
- [x] Basic captions, straight/curved arrows, rotation, zoom/pan, native drawing files, and browser autosave.
- [x] Fit the selection or full drawing and zoom at the pointer. Retarget hover shortcuts after a viewport change. Verify a focused bond edit on an ecdysteroid in Labo, return to the full view, and undo the bond edit in that view.
- [x] Keep the drawing scale and pointer coordinates aligned while the toolbar or viewport resizes. Verify the transform before the resize notification, a bond click at the visible endpoint, and Fit after the resize.
- [x] Edit multiline captions and reaction conditions in place with a live preview, range formatting, alignment, and one-step Undo. Preserve styled text and reaction links through browser SVG copy and molsketch readback of CDX and CDXML.
- [ ] Rich atom-label editing, charge/isotope/radical controls, abbreviations with chemically valid expansion.
- [x] Atom/label inspector with preview, cancellation and one-step undo; compact formula input, charge/radical shortcuts, isotope and explicit-H settings, carbon labels and label placement.
- [x] Edit an atom label or caption directly with Text and access the common element brushes from the toolbar. Draw Boc-protected bromopyrrolidine with a ¹⁵N label and a wedge from a blank standalone canvas. Verify the exported stereochemical SMILES, reload the editable drawing, and retain its SVG as a regression case.
- [x] Bond inspector with numbered endpoints and live previews of bond order, wedge direction and independent double-bond strokes. Verify the reversed wedge and hashed wedge through browser Copy SMILES. Clearing an imported wedge also clears its old MOL stereo code.
- [x] Edit local line width, bold width, label margin, and percentage or point spacing in the bond inspector. Preview and undo as one edit, with inherited values on clearing and CDX/CDXML readback in molsketch.
- [x] Edit drawing-wide bond dimensions with live preview and one-step undo. Set a default length for new bonds and switch between points and percentages while retaining individual bond overrides.
- [x] Render and edit hollow wedges in both directions and crossed double bonds. Verify hollow-wedge stereochemistry in SMILES, MOL/SDF and CDX/CDXML readback in molsketch. Crossed bonds retain the unknown-geometry flag in MOL/SDF and CDX/CDXML and export without an E/Z assignment in SMILES. [CDX bond display conventions](https://iupac.github.io/IUPAC-FAIRSpec/cdx_sdk/properties/Bond_Display.htm)
- [x] Preserve imported font styling through atom edits; replace old nickname subgraphs when changing their chemical identity; retain unsupported stereo diagnostics independently of atom/query diagnostics.
- [x] Edit an atom label's font, point size and typeface with live preview and one-step undo. The inspector and agent retain isotope, hydrogen and charge scripts and recompute label clearance. Verify styled label runs through CDX and CDXML readback in molsketch.
- [x] Encode explicit H counts, including H0, through MOL V2000/V3000 and check their chemical identities, including aromatic NH.
- [x] Create and expand common one-ended abbreviations in the editor and agent. SMILES expands the group during conversion. CDX/CDXML retain hidden graphs, including supported native one-ended groups. Verified actual ChemDraw expansion of the exported Boc and Ph in CDXML and preserved a render case for both condensed and explicit drawings.
- [x] Create, rename and expand custom one-ended labels from selected drawings. Verify keyboard preview, cancellation, undo, stereochemistry under reflection, the SMILES clipboard and editable CDX/CDXML and SVG readback in molsketch.
- [x] Condense and expand custom linkers with multiple single attachment bonds. Ordered CDX/CDXML fields retain each connection through molsketch readback, including asymmetric and stereochemical linkers. Editable SVG retains vacant attachment positions for reuse.
- [x] Condense a connected selection, rename its label, and expand it from the item menu. Draw a chiral two-ended linker and a terminal group from a blank standalone canvas. ChemDraw re-saves both actual CDX and CDXML exports with their ordered attachments, visible labels and stereochemistry. Both formats expand in ChemDraw and in molsketch.
- [ ] Match the visual placement of centred multi-ended labels in native ChemDraw. The tested version shifts a centred linker label right and changes the two visible stroke lengths. SVG preserves the editor rendering. Extend other stereo annotations and rich-label controls.
- [x] Local geometry cleanup of complete molecules from atom, bond or group selections. Keep each molecule in its place in a scheme, preserve authored styles and condensed groups, and verify chemical identity and stereochemistry before committing the edit.
- [x] Read matching stereo wedges on both sides of a native one-ended abbreviation attachment. Expand the reference’s NHCH3, and retain its OR as oxygen bonded to generic R. Clean processes all 24 bonded molecules in the saved reference copy. Concrete chemical exports require a resolved substituent.
- [x] Align nearly vertical opposite sides of generated six-membered rings through a rigid component rotation. Verify caffeine through SMILES generation and Clean, and retain six reviewed render updates.
- [x] Add one- to six-atom bridges to existing ring systems or connected fragments. Preview the clear side automatically, flip the route, and use carbon or heteroatoms. Verify browser drag placement, chemical round trips and four rendered cage examples.
- [ ] Broaden template coverage and verify authored bridges through a native ChemDraw re-save.
- [x] Reusable chair, norbornane and decalin templates sized and styled for the current drawing. Place and rotate them on the canvas or use the same catalogue in agent plans. Save selected artwork in a browser-local template library.
- [x] Add a reference-scale 5α-androstane scaffold and both D-glucose anomers. Assemble β-cellobiose by picking the donor template and attaching its anomeric oxygen on the live canvas. Verify undo/redo, Copy SMILES, and headless SVG, CDX, CDXML, and SDF readback.
- [x] Drag-grown zigzag chains with 30° axis snapping, free direction, phase flipping, automatic 120° attachment, nearby endpoint reuse, cancellation and one-step undo; shared headless/live command with endpoint aliases and a permanent render case.
- [x] Preview atom connections at a consistent on-screen distance in Bond and Chain, preserve the brush on Escape, and fit chains to existing endpoints with equal lengths and 120° angles. Verify explicit hydrogen updates, one-step Undo/Redo, Labo SMILES export, and headless CDX/CDXML readback.
- [x] Previewed regular rings (3–12), explicit spiro/fused attachment, dragged orientation/side, automatic outward placement, valid alternating patterns, and shared atom/bond aliases for agent construction. Verify native chemistry from the actual browser-created naphthalene/pyrrole export and retain its independent render.
- [x] Preview single-bond or spiro placement at an atom from the Ring tool. Draw biphenyl and spiro[4.5]decane in the standalone editor, verify their SMILES and saved drawing, and use the same single-bond attachment in live and headless command plans.
- [ ] Lasso, duplication, grouping, alignment, reflection, scaling, and complete modifier/gesture previews.
- [x] Concave freehand lasso and region previews, Shift selection toggling/extension, constrained moves, and source-retaining Alt-drag/Cmd-D duplication with cancellation and one undo boundary.
- [x] Select curved arrows by tracing their rendered paths with the lasso. Press or release Shift during rectangular or lasso selection to update the preview, and press Escape to restore the previous selection. Verify grouping, rigid drag, Undo and Redo, and reopening a standalone drawing with a nearby unselected ring.
- [x] Keep unchanged canvas artwork mounted during selection and index bonds by atom. On the 519-bond reference copy, an 80-move lasso trace in production Chromium went from 124 seconds to 6.4–6.5 seconds across two runs. The reference renders and the geometry tests also pass.
- [x] Skip arrow paths and segments clear of the lasso boundary. The same 80-move trace took 2.28–2.31 seconds across three production runs. The selected CDXML and canvas screenshot matched the previous build byte for byte. A regression checks a narrow concave cut between sampled arrow points.
- [x] Reuse untouched molecules' bond outlines, joins and labels during pointer previews. Recompute crossings across the whole drawing. On the 519-bond reference copy, 60 pointer moves in production Chromium took about 2.1 seconds for an atom pivot and 1.6 seconds for a new C–C bond, down from 9.2 and 3.9 seconds across three runs each. Both gestures retain the expected geometry and undo in one step.
- [x] Rigid fragment alignment, equal visible-gap distribution, geometry scaling, and complete-structure reflection with outward labels and wedge/hash compensation; focused stereochemical checks across both reflection axes.
- [x] Persistent nested grouping, group selection and dragging, grouping-aware alignment and duplication, and undoable group/ungroup. The browser and headless commands share group membership. Native drawings, SVG, CDX and CDXML have automatic grouping round-trip checks.
- [x] Rotate and resize selected artwork with a live canvas frame, independent arrow controls, modifier snapping and one-step undo. Preserve caption and atom-label typography during the transform.
- [x] Add edge and centre guides for dragging complete artwork. Verify free movement, snapping, constrained axes, duplication and undo in editor tests. Align captions to stationary molecules and arrows in the live Commands panel; verify unchanged molecular geometry and reaction links in the export.
- [x] Update drag previews immediately when Shift, Alt, Ctrl or Command changes. Let Alt switch a pending atom join to free placement. Keep joins on the constrained axis when Shift is held. Constrain straight and curved arrow placement and handle drags, with one undo step per release.
- [x] Apply Option/Alt using the live modifier state throughout a drag. It frees a single atom for reshaping or placement and duplicates a dragged selection. Verify both key orders, live preview switching, one-step Undo, and save and reopen of a fused molecule with two independently painted rings in the standalone editor.
- [x] Nudge selections at fixed drawing distances from the canvas keyboard. Keep grouped structures, arrows and captions together. Preview repeats until release, with Escape cancellation and one undo step per hold. Verify both step sizes and Undo/Redo on a browser reaction figure with a stationary title. Reopen the copied SVG and its CDXML export with the reaction scheme and molecular identities intact.
- [ ] Native arrangement comparisons and broader controls for exact alignment and placement.
- [x] Preview and align to a stationary molecule, group or object from the canvas, with edge and centre guides, Escape and one-step Undo. In a ChemDraw horizontal-centre comparison, selecting the ring and caption moved the ring centre by 34.24 pt. Align to artwork kept the ring at 164 pt and centred the caption there. Both centres stayed at 164 pt in the ChemDraw CDXML re-save.
- [x] Position the visible centre of a selection at exact drawing coordinates, with a numeric rotation and uniform scale. Preview the combined edit and undo it once. Use the same operation in command plans and verify native-format readback in molsketch.
- [x] Transform a duplicate of the full reference and reopen it as CDX and CDXML in molsketch. Both retain 512 visible atoms, 519 bonds and six reaction schemes. Register fonts for imported labels whose position caches are replaced during transforms.
- [x] Reassign native reaction references when ungrouping a referenced participant. Verify fragment IDs, scheme contents and group removal in CDXML.
- [x] Drop/paste chemical text and multiple files at the pointer, with SDF record metadata and undo.
- [x] Wait for active edits before placing asynchronous drops and pastes. Keep submission order, preserve each placement and Undo step, and ignore reads that finish after cancellation. Verify two CDXML drops that finish out of order during a live bond drag in Labo.
- [x] Attach catalog and saved templates by dropping them onto an atom. Choose the attachment point in the thumbnail, preview and rotate the new bond, and commit one undoable edit. Internal artwork keeps its geometry and style.
- [x] Fuse catalog and saved motifs across a compatible bond. Preview either side, retain the host edge and endpoints, and fit the motif to the actual shared bond length. Verify the combined connection table, stereochemistry and retained bond styles through molsketch CDX/CDXML readback.
- [x] Preview imported files and chemical text before committing. Rotate, optionally attach or fuse a single molecule, and match the destination style while preserving source colours and text hierarchy. Keep direct drop and paste available.
- [x] Choose an imported atom or ring edge with the pointer or keyboard during placement. Verify explicit hydrogen substitution, full selection of the joined molecule, and Undo and Redo. From two browser-drawn rings and two CDXML file drops, attach through oxygen to make anisole and fuse a chosen pyridine edge to make isoquinoline. The actual CDX and CDXML exports re-save in ChemDraw 18 with identical canonical SMILES, 18 atoms, 19 bonds, and a maximum coordinate difference of 0.004pt.
- [ ] Extend opaque geometry handling for imported drawings.
- [ ] Retain source-specific ChemDraw subtrees, schemes, queries and enhanced-stereo metadata through fragment copy/paste and insertion.
- [x] Retain owned abbreviation subgraphs, known object references, stereo groups, and source style/resources through selection and repeated insertion; preserve native automatic bond-position flags.
- [x] Verify full-reference insertion in ChemDraw: all 573 raw atoms, 557 bonds, 56 fragments, six schemes and nine steps survive the native save.
- [x] Preserve inherited styles when combining differently styled source drawings. Verify bond width and label clearance, dashed arrow artwork, inherited caption runs, and generated label typography after CDX and CDXML reopen in molsketch.
- [x] Generate inserted SMILES at the receiving drawing’s bond length. Keep those atoms and bonds responsive to drawing-wide style edits, including in mixed SMILES and CDXML drops.
- [x] Keep native bracketed groups, bracket graphics, repeat metadata and crossing-bond links together when copying or translating a complete repeat unit. Diagnose an incomplete bracket group on native export and guard chemical conversion when it would flatten the repeat. [ChemDraw bracketed group specification](https://iupac.github.io/IUPAC-FAIRSpec/cdx_sdk/BracketedGroup.htm)
- [x] Render individual square, round and curly repeat brackets, with their letter or repeat count, in the canvas and vector exports. Preserve their geometry during whole-unit transforms and restore them from older editable files. Keep paired native graphic records in CDX/CDXML and report gaps in their vector rendering. [ChemDraw bracket graphic types](https://iupac.github.io/IUPAC-FAIRSpec/cdx_sdk/properties/Bracket_Type.htm)
- [x] Author linear structural repeat units from a connected selection in the editor or a command plan. Preview the label and brackets and apply them in one undo step. Verify membership, crossing bonds, and text through molsketch CDX/CDXML readback. [ChemDraw group and attachment records](https://iupac.github.io/IUPAC-FAIRSpec/cdx_sdk/BracketedGroup.htm)
- [x] Author branched repeat units with multiple bonds crossing the same mark. Verified three- and four-connection layouts, live Shift-P preview and Undo, editable SVG paste, CDX and CDXML readback in molsketch, attachment remapping on copies, and a permanent render case. [ChemDraw bracket attachments](https://iupac.github.io/IUPAC-FAIRSpec/cdx_sdk/BracketAttachment.htm)
- [x] Draw linear and branched repeat units from a blank standalone canvas, preview them, and verify Undo and Redo. Both browser CDX and CDXML exports reopen and re-save in ChemDraw 18 with ten atoms, eight bonds, four brackets, five crossing bonds with their original inner atoms, both repeat labels, and head-to-head connectivity. Reopen both native saves in molsketch. The regression includes the native SVG and CDXML with graphic-local annotation IDs.
- [ ] Complete opaque-reference and source document/table metadata handling when combining different documents.
- [x] Circular mechanism arrows with endpoint/bend handles, plus fishhook, resonance, equilibrium, no-go, and wavy variants.
- [x] Preview mechanism arrow ends on atoms and bonds with room for label and bond ink. Start a second arrow on a bond beside an existing arrow. Draw both bends of a carbonyl addition from a blank canvas, release snapping during the drag with a modifier, cancel, undo and reopen CDX and CDXML. Verify a snapped Bézier fishhook keeps its half head.
- [x] Keep attached mechanism arrow ends with their atoms and bonds during edits. Verify independent endpoint dragging, undo, copying and reopening edited artwork. A browser-authored carbonyl addition kept all four attachments through ChemDraw CDX and CDXML re-saves, which assigned new IDs to both arrows.
- [x] Match wavy shaft spacing and endpoints against the two reference waves and an independent horizontal control. Check fractional lengths, rotation and curved waves in the render corpus.
- [x] Bézier control-handle editing, curve-aware picking, exact cubic extrema for bounds, and predictable undo/cancellation.
- [x] Link one selected reaction step with Shift-R. Author and edit ordered multistep schemes with shared intermediates, conditions, and atom maps through the agent. Preserve editable relationships through native drawing, SVG, CDX and CDXML reopens and across copies.
- [x] Edit multistep schemes through canvas role picking, including plus signs and manual atom maps. Combine previously linked steps or reorder existing ones with their native metadata. Verify editable SVG, CDX and CDXML through molsketch.
- [x] Suggest atom maps from bonded neighbourhoods and manual pairs. Review suggestions one step at a time and retain separate manual and automatic fields through a browser CDXML export. Keep equivalent matches unresolved and verify isotope identity on an oxidation control.
- [x] Copy a linked step by selecting its arrow, and paste or open reaction SMILES as editable artwork. Preserve molecule roles and map classes, including map numbers above 999. Verify browser clipboard transfer and mapped multistep downloads. Report separate records and artwork losses.
- [x] Draft roles from selected reaction artwork with R, and review steps with the arrow keys. Verify a browser-drawn route with one shared intermediate, two independent conditions and a manual atom map through Labo save and CDXML export. Keep close competitors available for manual assignment.
- [x] Open reaction steps directly from the Arrow tool or a selected route. Expose the common role controls and suggestions in the scheme editor. Verify pointer-based correction, save and reopen, and CDXML with two step arrows and a separate mechanism arrow in the standalone walkthrough.
- [x] Place a previewed plus sign from the Arrow controls. Draw and arrange a two-step reductive amination with a co-reactant in the standalone editor. Export new separators as nonchemical captions after a native test showed that a graphic plus charged the adjacent carbonyl oxygen. Both ChemDraw 18 re-saves retain the neutral chemistry, E-imine, shared intermediate and visible separator.
- [x] Link clearly drawn routes with Shift-R and review ambiguous assignments before committing. Suggest maps across all steps with Shift-M. Verify the two-step browser workflow, independent reaction SMILES identities, and retention of shared intermediates and atom maps through CDXML and CDX.
- [x] Join newly inferred steps to an existing scheme when they share the same drawn molecules. Preserve authored step order and maps. Verify incremental linking and Undo in Labo, plus matching browser CDXML and headless CDX readback.
- [x] Move linked conditions with arrow drags and nudges. Keep them upright with their clearance during endpoint or bend edits. Verify Alt, Undo, the new expected render, and matching browser and headless artwork and reaction links.
- [x] Restore ordered plus-sign links from persistent artwork tags after a native ChemDraw re-save. Verify the actual two-step browser exports through ChemDraw in CDX and CDXML, then edit their plus-sign roles and undo the change in the standalone editor. ChemDraw renders the signs as captions and drops the standard field. [CDX separator property](https://iupac.github.io/IUPAC-FAIRSpec/cdx_sdk/properties/ReactionStep_Plusses.htm) · [Persistent object tags](https://iupac.github.io/IUPAC-FAIRSpec/cdx_sdk/ObjectTag.htm)
- [ ] Broaden other native reaction separators and annotations. Compare native editing and round trips for branched routes and mapped multistep schemes.
- [x] Encode Unicode subscript and superscript digits and signs in CDX captions as editable text formatting. Reopen the standalone browser export after a native ChemDraw re-save and verify both reaction conditions, both steps and the sign link. CDX substitutes an en dash for a Unicode minus sign in captions.
- [ ] Preserve arbitrary Unicode outside MacRoman when ChemDraw 18 for macOS re-saves binary CDX. UTF-16 controls failed to display on first open, and dividing literal UTF-8 into separate runs still lost text during re-save. The product warns for affected captions. CDXML re-saves retain the tested literal text.
- [x] Curve equilibrium arrows and edit the forward-to-reverse shaft ratio and gap with a live preview and one-step Undo. Verify the saved straight equilibrium contours and round-trip the curved arrow fields through molsketch CDX/CDXML.
- [x] Edit arrowhead shapes, shaft appearance, head dimensions and no-reaction marks in place. Preserve the underlying curve and object ID. Verify one-step history, the same edits through Commands, and edited fields through molsketch CDX/CDXML readback.
- [x] Preserve the native outer Bézier handles and match the solid full and left-half head controls. Verify undoable handle edits and CDX/CDXML readback.
- [x] Draw Bézier arrows directly with the curve tool and choose the same solid-head profile in command plans. Compare authored full and left-half styles with the independent native controls and retain both editable handles on reopen.
- [x] Drag circular shafts directly with Curve and reverse a selected arrow along its existing path. Verify preserved curves, reversed atom pairs for single-arrow steps, one-step Undo, and the edited mechanism arrow on reopening a two-step standalone drawing.
- [x] Draw and edit a circular equilibrium arrow from a blank standalone canvas. Change its shaft gap and ratio with the inspector, undo and redo, and reopen CDX and CDXML. ChemDraw re-saves the actual browser CDXML with its angle, gap, ratio and half-head settings. Compare both shaft directions with twelve independent native vector controls.
- [ ] Resolve the remaining native radius and head differences on shortened circular equilibrium shafts. Verify elliptical and Bézier equilibrium arrows and the remaining Bézier head styles in ChemDraw.

## Formats and fidelity

- [x] Self-contained SVG selection/document export with tight bounds and explicit typography.
- [x] Native SVG clipboard with feature detection and an explicit fallback.
- [x] CDX object/property tree reader and writer retaining unknown data.
- [x] Import the reference duplicate, its document styles, visible atoms/bonds, captions, and modern arrows.
- [x] Untouched reference CDX export retains every source object/property and opens in ChemDraw.
- [x] Regression checks for moved atoms and selected/new-structure CDX exports.
- [x] Reference label alignment and formula reversal, with explicit subscript runs.
- [x] Measured Helvetica/Arial glyph bounds, advances, kerning, and explicit script positioning shared by SVG and canvas.
- [x] Recompute all 185 reference atom-label bounds within 0.0002pt, independently of their cached bounds.
- [x] Normalize generated bond lengths independently of the coordinate engine's units; new drawings use the supplied reference's measured style, with direct private-source regression checks and a compact native comparison from the actual production browser export.
- [x] Preserve reference arrow head/tail shapes, dimensions, arc axes, signed angles, shaft spacing/ratio, marks, and line types.
- [x] Compare all eight straight reference arrowhead contours directly with native SVG; largest difference 0.02524pt.
- [x] Compare both reference arc shafts and heads with native SVG. Add independent controls for signed sweeps, ellipses, short arcs, fishhooks and paired heads. The two reference shafts agree within 0.0004pt and their heads within 0.037pt.
- [x] SMILES import/export, insertion, and clipboard control, with focused isotope/charge/radical/stereochemistry round-trip tests.
- [x] MOL V2000/V3000 and SDF codecs, large tables, source-coordinate retention, and unsupported-annotation diagnostics.
- [x] Import and export ordinary MOL/SDF abbreviation groups with full atom tables and plain single attachments. Cover V2000 Boc and a V3000 two-ended linker in the render corpus, with stereochemistry and record properties.
- [x] Read and write supported structural repeat units in MOL and SDF. Verify V2000 membership, bracket coordinates and repeat direction, and V3000 head bonds and ordered pairs. Two production-browser downloads reopen with all six crossing bonds and both repeat records, and RDKit independently reads the SDF groups. SMILES still guards against flattening bracketed chemistry. [BIOVIA CTfile Formats](https://www.wincept.eu/toxlab/pdf/ctfile.pdf)
- [x] Retain disconnected components of imported SDF records together with their title, data fields and chiral flag. Check edits, selection, legacy drawings, reused atom IDs, and joining or separating records. Report data precedence and mixed chiral flags when a join merges records.
- [x] Import an exported chiral MOL in ChemDraw and independently verify its canonical SMILES through the native clipboard.
- [x] Reopen saved SVG as an editable drawing, including chemical and source-format metadata.
- [ ] Exact reference arrow geometry, arrowheads, curves, equilibrium shafts, and line joins.
- [ ] Complete styled/structural CDX edit round trips: colours, text runs, abbreviations, fragment merges, deletion references, and unsupported-content diagnostics.
- [x] Honour declared CDX font-table character sets and verify styled Unicode export in native ChemDraw.
- [x] Calibrate automatic OH/NH2/Cl placement against 36 native angle examples; origins within 0.015pt and bond endpoints within 0.267pt.
- [x] Use both label clearances on compact bonds, with a visual case for short alcohol and carbonyl bonds and a two-label N–O link. Test fully covered strokes, including stereobonds, and preserve the native endpoint comparisons.
- [x] Clip single straight strokes using the painted width and label margin. The two shallow C–Cl endpoints agree with the native control within 0.025pt. All 36 control endpoints agree within 0.12pt.
- [ ] Grow independent native expected renders and tighten geometry comparisons for every resolved discrepancy; snapshots alone do not prove aesthetic correctness.
- [x] CDXML Open/Save, paste/drop, exact untouched-source retention, typed property conversion, and preservation/loss diagnostics.
- [x] Preserve unrelated XML, comments, label metadata, font/palette metadata, and styled Unicode through tested edits.
- [x] Native CDXML typography workflow, including charged/isotopic formula styling, caption alignment, and safe page placement for new/selected artwork.
- [ ] Native full-reference CDXML edit round trips, fragment merges/deletion references, and broader cross-format property coverage.
- [x] Retain explicit V3000 absolute, relative and mixture groups per atom in MOL/SDF, in editable SVG and through CXSMILES copy and paste. Keep independently imported group numbers distinct. Keep disconnected members of a relative or mixture group in the same SDF record.
- [x] Import and export enhanced stereo on wedged tetrahedral atoms through the CDX/CDXML codecs. Preserve group membership across copies and scopes. Verify the saved native lactic-acid control and CDX/CDXML readback of the mixed V3000 fixture.
- [x] Display owned ABS, OR and AND labels in the editor and vector exports. Match the native lactic-acid label baseline and ink bounds. Retain native visibility, placement, font and ownership through edits and CDX/CDXML codec reopens.
- [x] Assign, renumber and clear enhanced stereo groups as one undoable edit. Toggle marker visibility independently. Verify two-centre assignment and CXSMILES copying in the browser, and authored group membership through CDX, CDXML, MOL and SDF readback.
- [x] Keep legacy V2000 stereochemical scopes when several records become one MOL or a joined SDF table. Verify explicit absolute and independent mixture groups, relative isotope mass, unchanged unassigned centres and retained separate SDF record flags.
- [x] Use the same legacy stereo scopes for Copy SMILES and SMILES file export. Verify CXSMILES readback for the combined drawing and a single selected mixture, and plain SMILES for a standalone absolute or unassigned record.
- [ ] Re-save the labelled enhanced-stereo export in ChemDraw and extend MOL query/Sgroup/alias support.
- [ ] Exact bond-to-label clipping, wedges, hashes, and double-bond junctions, with native vector comparisons.
- [x] Transparent crossing gaps in the renderer and vector exports. Retain native bond drawing order and compare ten outlines in independent native controls.
- [x] Join the two axial bond outlines at unlabelled corners and extend centred carbonyl strokes into the adjacent bonds. Compare all three positions at the compact lactic-acid junction with the native SVG within 0.001pt.
- [x] Solid wedge joins at both ends and tapered hash bars at the supplied reference scale. Compare 107 distinct reference polygons within 0.084pt, including 33 unlabelled polygons within 0.01pt. Retain independent synthetic controls for direction, junctions and label clipping.
- [x] Replace fixed ring-inner-line shortening with local angle geometry; compare all seven pentagon/hexagon double-bond inner strokes against native SVG, with maximum endpoint difference below 0.0056pt and a 0.01pt regression limit.
- [x] Match all 66 unlabelled reference offset doubles within 0.00613pt; separately measure five approximate labelled endpoints within 0.09163pt. Retain a synthetic native control for stretched/bold bonds, explicit sides, triples and secondary dashes, with eleven focused endpoint/width comparisons.
- [x] Preserve automatic/manual bond-position flags through unrelated source edits; patch document/local geometry styles and optional secondary display without replacing unrelated source properties. Verify live preview, one-step Undo/Redo and native saved field retention from the actual browser export.
- [ ] Resolve the demonstrated absolute-spacing native contour mismatch. Retain the browser input, native saved data and independent SVG; warn on transfer until geometry is verified. Field retention alone does not complete this item.
- [x] Apply spacing overrides at the bond before falling back to the document style. Keep the inherited gap after copying a bond to a differently styled drawing, including on CDXML and CDX reopen in molsketch. Clear ChemDraw's signed marker when clearing the corresponding absolute field.
- [x] Independent native atom target; bold paired-electron and doublet marks, focused radical glyph placement checks, D/T aliases, and explicit multivalent-charge run encoding.
- [x] Test unchanged native radical controls, six node/text variants, a 24-node native-header probe, and the actual binary CDX product export; isolate doublet preservation to document settings/resources.
- [x] Resolve CDXML doublet reinterpretation by declaring font/colour tables before the page; retain native saved evidence, verify the production browser export against that successful control, and add focused regressions.
- [ ] Resolve binary CDX doublet reinterpretation and native triplet normalization. Binary property sorting and a full MacRoman text transcode both failed in native saved results. Accept only demonstrated product workflows.

## Destination workflows

- [x] Browser clipboard SVG pastes into VectorCraft as an editable vector group. Verified the full specimen from the current Chrome editor, including the enlarged benzene and azulene circles, natural-product stereobonds, and reaction artwork.
- [x] Exported untouched CDX opens in the installed ChemDraw.
- [x] Gesture-created circular/fishhook arrows, equilibrium shafts, and wavy lines reopen in ChemDraw without import warnings.
- [x] Browser-generated styled CDXML reopens in ChemDraw and exports intact isotope labels and Unicode artwork.
- [x] Open and save the standalone editor’s hand-drawn ecdysteroid in ChemDraw 18 as CDX and CDXML. Both reimports retain 34 atoms, 37 bonds, all 11 stereobonds and the same stereochemical SMILES.
- [x] ChemDraw 18 opens the grouped lactic-acid reaction from CDXML and enables Ungroup. Its subsequent save retains 13 atoms, 11 bonds, the arrow, and the `MeOH` caption. The canonical SMILES agree before and after. New captions explicitly disable chemical interpretation, and new groups use ChemDraw’s editable group semantics.
- [x] Inkscape 1.4.4 for Mac opens the saved caffeine SVG with vertical ring bonds and editable 10pt labels. File → Import with editable objects inserts the mechanism sample as a group of 11 objects, retaining the shafts, arrowheads, bonds and labels. A plain SVG round trip of the full specimen retained all three circle radii and all 56 text objects. Chrome's Copy SVG reached Inkscape as text in the clipboard test.
- [x] Word 16.114.3 inserts the exported SVG through Pictures → Picture from File. A saved DOCX references the embedded SVG, with tested bond and glyph positions within 0.001pt of the source. Chrome's direct SVG clipboard pasted text in this version.
- [x] Print the selected artwork or whole drawing at its SVG scale through the browser. Chrome saved the specimen to one vector PDF page with embedded Helvetica and searchable labels. Inkscape reopened it as 244 paths and 76 text objects. Word stored the original PDF alongside a bitmap rendition, so SVG remains the verified vector route for Word.
- [x] Tested native SVG alone, SVG URL and HTML SVG image clipboard variants in Word. File insertion is the verified vector workflow on this installation.
- [x] WordCraft 0.18.1 accepts the browser’s EMF download through Insert → Pictures. Verified the upright caffeine drawing, mechanism arrow shafts and heads, and labels. Saved WordCraft DOCX files retained the embedded EMFs byte for byte. The full specimen also rendered all three delocalisation circles, the natural products and the reaction artwork on one page. Its saved DOCX references the original 65,008-byte EMF. SVG pasted as text and the Pictures picker rejected SVG.
- [x] draw.io Desktop 31.7.0 inserts the exported SVG through Insert → Image → Open. The saved diagram embeds the SVG and reopens with the same artwork. The importer removes bond data attributes and normalizes SVG dimensions to canvas units.
- [x] Copy SVG in Chrome pastes into draw.io Desktop as an embedded SVG image through Edit → Paste when enabled. In a fresh window with Paste disabled, Insert → Image → paste the URL → Apply succeeds. Verified both the 41-atom control and the full 121-atom specimen. The specimen’s saved diagram retained all line, wedge, arrow and text geometry and all three circle radii. Its embedded SVG reopened in molsketch with the full canonical SMILES.
- [ ] Edited/new CDX and CDXML reopen in ChemDraw with the expected chemistry and drawing style.
- [ ] Final visual and chemical rechecks of every destination after the renderer/format work is complete.

## Agent skill

- [x] Read and apply the skill-creator instructions; validate the repository-local molsketch-drawing skill.
- [x] Versioned shared operations for inspection, atom/bond construction, captions/arrows, selection, styling, transforms, chemical insertion, cleanup and deletion; atomic validation and stale-plan protection.
- [x] Node CLI for headless execution, rendered SVG, and multi-format file input/output; tested chemical identity through native drawing, SVG, CDX, CDXML and SMILES.
- [x] Live Commands panel with visible snapshots and previews; verified selection-change rejection, one-step undo/redo, preserved original atoms, and combined chemical identity through browser Copy SMILES.
- [x] Concise skill instructions, command reference, and executed construction/export example; permanent command-driven expected render.
- [x] Extend a manually dragged chain through the live Commands panel, preview/apply as one edit, verify Undo/Redo and both chemical identities, and export the shared headless chain example.
- [x] Inspect/edit secondary bond displays, explicit sides and absolute-spacing overrides through shared command plans; document their demonstrated native transfer limitations.
- [x] Create editable circular mechanism arrows with the shared `bend` command, using the same construction as the manual bend handle.
- [x] Target inserted atoms and bonds by alias and anchor captions precisely. The specimen uses those commands for label clearance and movable figure groups in both browser and Node.
- [x] Compare pending command edits in the same focused frame and inspect proposed reaction roles, atom maps and selections. Replay an ecdysteroid edit in Node and Labo, continue on the selected bond with a number key, and verify separate Undo steps and the exported stereochemistry.
- [ ] Extend commands alongside remaining drawing features and verify collaborative workflows against complex reference structures. Full goal completion remains subject to the drawing, fidelity and destination checks above.

## Palette, specimen and aromatic depiction

- [x] Measure the two principal accent colours from the native render of the reference. Show a proposal using actual molsketch strokes, wedges and labels on white.
- [x] Apply the approved eight-colour palette to selected artwork in one undoable edit. Preserve the original Vermilion and Leaf accents and verify SVG, EMF, CDX and CDXML colour transfer.
- [x] Compose an editable structure specimen and SVG at the reference scale. Verify all 11 molecular components, eight groups, native and SVG reopening, and single-step browser editing. A native ChemDraw CDXML re-save preserved its canonical SMILES, eight groups, four arrows, and all 22 drawing objects. The repository builder reproduces the specimen.
- [x] Add one delocalisation circle per aromatic ring, including fused rings, with reference-scale stroke widths and label clearance. Verify chemical identity, editable SVG, EMF and expected renders.
- [x] Determine the native aromatic-circle representation with independent ChemDraw saves of benzene, pyridine and toluene. The codec reads and writes centred six-membered aromatic circles in CDX and CDXML, with identity and edit regressions.
- [ ] Verify actual molsketch product downloads through native ChemDraw CDX and CDXML re-saves. Broaden the verified native depiction to five-membered and fused systems. The installed 18.0.0.231 build rewrites bonds when some circles are too small, and the five-membered controls lost aromatic orders. These cases currently export using editable bond lines.

## Completion evidence still required

Recreate representative reference structures using the editor, including complex natural products; verify chemical identity/stereochemistry and visual fidelity; exercise all named application workflows; complete the capability checklist and tests. Importing the reference alone does not prove efficient construction or overall completion.

## Ring interior colours

- [x] Colour individual isolated, fused, spiro and macrocyclic ring interiors beneath bonds, labels and delocalisation circles. Fills follow coordinate edits and retain their colours in editable SVG and EMF. Verified independent fused-face colouring, Undo, motion, and editable SVG paste in the browser, plus EMF import in Inkscape.
- [x] Encode ring fills as closed Bézier curves in CDX and CDXML and reattach matching imports to their ring atoms. The production browser downloaded and reopened all 11 specimen fills in both formats, with identical canonical SMILES. An edit on a copy of the reference retained 512 atom positions, 519 bonds, 17 objects and six schemes through both codecs. Tests cover page ownership, unpadded curves, colour changes, geometry edits, copies, and deletion. [ChemDraw Curve object](https://iupac.github.io/IUPAC-FAIRSpec/cdx_sdk/Curve.htm)
- [x] Open and re-save the filled-ring specimen in ChemDraw 18 as CDX and CDXML. Both native re-saves retain 72 atoms, 75 bonds, 11 fills and identical canonical SMILES. Set positive back-to-front depths so the fills sit behind the bonds and labels. Encode closure in the curve type so CDX retains solid fills. The standalone brush paints several faces in one drag with one Undo.
- [x] The user approved the specimen swatches: Mist blue `#E1ECF3`, Soft sage `#E7EEE1`, Pale straw `#F5EDD6`, Shell pink `#F4E4E8`, Lilac grey `#EAE5F2`, and Warm clay `#F5E7DE`.

## React embedding

- [x] Build the full editor as a documented local React 18 package with instance-scoped controls, state, and optional storage. A separate host verified two editors, keyboard focus, independent Undo and templates, editable SVG and SMILES, storage, and clean remounts with blank or saved drawings.
