# Drawing command plans, version 1

```json
{
  "version": 1,
  "base": "revision from the current snapshot",
  "commands": [
    {"op":"add-atom","id":"oxygen","pos":[60,60],"properties":{"elem":"O"}},
    {"op":"add-atom","id":"carbon","pos":[86,75]},
    {"op":"add-bond","ends":["oxygen","carbon"]},
    {"op":"select","items":[["nodes","oxygen"],["nodes","carbon"]]}
  ]
}
```

Plans are atomic: all commands must succeed before the live editor changes. An invalid reference, property, coordinate, or conversion rejects the whole plan. Results expose an `ids` map for new aliases. Aliases belong to a single plan; existing objects use numeric snapshot ids. At most 2000 commands per plan.

Coordinates and style dimensions are points; positive y goes down. Angles use degrees counterclockwise, so -90 points down. Scale changes geometry around a center, retaining font sizes and line widths. There is no implicit cleanup. New atoms, bonds, captions, and arrows do not alter selection; `insert` and `chain` select the inserted items. Use an explicit final `select` to leave a useful manual editing state.

New documents follow the supplied reference's style (14.3984pt bonds and 10pt Helvetica labels), independently of ChemDraw's bundled presets. Imported documents retain their own styles. Read the snapshot's actual style before planning geometry; rings and chains use its bond length. Reusable fragment geometry should inherit the target drawing's style.

`items` is an array of `["nodes"|"bonds"|"objects"|"groups", numericIdOrAlias]`, or `"all"`. Without it, target operations use the current selection. Selecting a group member selects the whole outer group. Selecting bonds includes their endpoints for transforms and export. `select` with `[]` clears selection. The base revision includes selection as well as the full drawing.

Pass `--properties` to the headless CLI to add `molecular-properties` to the snapshot, with formula, charge, exact and average masses in daltons, and component count. An explicit `select` in a plan measures each complete molecule touched by the selection. With no selection the result combines all molecules in the drawing.

| Operation | Fields |
| --- | --- |
| `select` | `items` |
| `find-structure` | Search the drawing with `smiles`, `items`, or the current selection. Set `match` to a 1-based occurrence in canvas reading order, or omit it to select all. Matches use a connected substructure and respect specified stereochemistry, isotopes and formal charge. Hidden abbreviation atoms select their visible label. Unresolved graphs are skipped. |
| `select-reaction` | `arrow` ID or alias for a linked arrow. Set `scope` to `"step"` (default) or `"route"` to select participants, conditions, arrows and separators for the entire linked scheme. |
| `add-atom` | `pos`, optional `id` alias and `properties` |
| `add-bond` | `ends:[atom,atom]`, optional `id` alias and `properties` |
| `add-branches` | `atom` ID or alias. Uses the same placement as **9** and **Add branches** on the canvas. Adds two terminal single bonds, or one on an isolated atom. Optionally name each new atom and bond with `atoms` and `bonds` alias arrays. Set `allow-overlap:true` for deliberate overlaps with labels or foreground artwork. |
| `join` | `from` and `to` atom IDs or aliases, optional `id` alias for the surviving atom |
| `fuse-rings` | `from` and `to` outside ring bond IDs or aliases, optional `id` alias for the shared bond. Moves the `from` molecule onto `to` without reflecting it. Use matching atoms. Set `fit:true` to resize the moving molecule uniformly when the edges have different lengths. For benzene, pyridine, pyrrole, furan and thiophene drawn with alternating bonds, choose an unsubstituted carbon edge. The double bonds adjust across both rings while the `to` atoms stay fixed. Aliases on the matched edge refer to its surviving items. |
| `copy-branch` | `bond` attachment and destination `atom`. Optional `root` picks which endpoint to copy, `angle` gives the direction of the new bond, and `id` names that bond. By default the smaller side copies to a clear angle at the destination. |
| `move-branch` | Same fields as `copy-branch`. Move the branch to a stationary atom on its original molecule or another one. The atoms, attachment bond and internal bonds keep their IDs. Reaction roles stay with the stationary molecules and invalidated atom maps are cleared. Choose junctions without assigned stereochemistry. |
| `chain` | `bonds` (1–128), exactly one of `at:[x,y]` or `atom` numeric/alias, optional `join` numeric/alias for the existing endpoint. Supports `angle` (default 0), `flip` boolean, and `id` alias for the last atom. Use `allow-crossings:true` for deliberate intersections with bonds, atoms or their labels and `allow-overlap:true` for foreground graphics. Selects the chain. |
| `ring` | exactly one of `at:[x,y]`, `atom` to share a vertex, `bond` to fuse an edge, or `attach-to` to create a single bond. Supports `size` (3–64, default 6), `alternating`, `angle`, `side` for fusion, `atoms` and `bonds` alias arrays, and an `attachment` alias for the new link. |
| `bridge` | `ends:[atom,atom]` on one or two structures, optional `length` (1–6, default 1), one entry in `elements` per new atom, `side:left\|right` and `atoms`/`bonds` alias arrays for the new path. Holds both endpoints fixed and replaces counted hydrogens on ordinary atom labels where necessary. Uses a clear path around existing artwork. Set `allow-overlap:true` for deliberate overlap with foreground artwork. |
| `template` | Set `name` from the catalogue below and exactly one of `at:[x,y]`, `atom`, or `bond` (target id or alias). Optional `atoms` and `bonds` alias arrays. Use `angle` for placement or a new attachment, `anchor` and `attachment` for an atom, `share-atom` to share matching terminal atoms, and `edge` and `side` for a shared bond. Automatic attachments and fusions check foreground artwork. For an explicit attachment angle, set `allow-overlap: false` to check it. Set `allow-overlap: true` on a join for deliberate overlap. |
| `set-atom` | `id` numeric/alias, `properties` |
| `set-atom-labels` | Optional `items` defaults to the selection. Set `elem` to replace the selected elements, or edit `style` (font, font-size or color), `label-face`, `label-alignment` and `isotope`. An isotope edit requires one shared element or a replacement `elem`. Use `isotope:null` to restore natural abundance. |
| `number-atoms` | `atoms` ordered list of atom ids/aliases, optional positive integer `start` (default 1) |
| `adjust-charge` | Atom `id` and `delta` of `-1` or `1`. Uses the same hydrogen adjustment as the canvas brush. Set `circled:true` for a circled unit charge or `false` for plain text. |
| `lone-pair` | Atom `id` and `toward:[x,y]`. Places a pair on that side of the atom. Pass its `pair-id` as `pair` to reposition that pair. Set `enabled:false` to remove the specified pair or the pair at `toward`. |
| `move-electron` | Atom `id`, `electron` from the mark's `electron-id`, and target `at:[x,y]` in drawing points. Moves that dot and refits its attached fishhook. |
| `overall-charge` | `pos`, signed integer `charge`, optional `id` alias and `style`. Places an editable charge sign for the artwork. |
| `set-bond` | `id` numeric/alias, `properties` |
| `set-bonds` | Optional `items` defaults to the selection. Uses the same `properties` as `set-bond` for selected bonds or bonds between selected atoms. Updates each atom’s hydrogens and formal charge from the final set of bond orders. |
| `set-bond-dimensions` | Optional `items` defaults to the selection. Bonds and pairs of selected endpoints are targets. Supply `dimensions` with any of `line-width`, `bold-width`, `margin` or `spacing`. Numbers are points. Spacing also accepts a string such as `"18%"`. Use `null` to inherit the drawing value. |
| `crossing-order` | Bond IDs or aliases `over` and `under`. Read the bond IDs and position `at` in the snapshot's `crossings` array. Moves the gap to the lower bond and preserves the other crossings. A cyclic stack rejects the plan. |
| `invert-stereocentre` | Atom `id` or alias. Inverts one tetrahedral configuration marked with a wedge or hashed wedge. Verifies the remaining stereochemistry and keeps the atom positions and group memberships. |
| `invert-stereocentres` | Optional `items` defaults to the current selection. Inverts every selected assigned tetrahedral centre together, including centres stored as ordered bonds. A selected wedge refers to its narrow end. Preserves positions, unselected configurations and stereo groups. |
| `draw-as-chair` | Bond `id` or alias on a saturated six-membered ring with separate substituents. Draws a chair projection, carries the substituents and verifies the connected molecule's stereochemistry. |
| `mark-stereo-unknown` | Atom `id` or alias. Replaces this centre’s wedges with one wavy bond and removes the centre from its stereo group. Verifies the other stereochemical assignments. |
| `stereo-group` | optional `items`, `group` and/or `show-label` (boolean). Select the atoms at the stereocentre ends of wedge or hashed-wedge bonds. |
| `stereochemistry` | Optional `items` and required boolean `show`. Displays or hides assigned R/S and E/Z descriptors on the targeted atoms and bonds. |
| `condense` | `label` up to 40 characters, optional `items`, optional `atom` anchor (id or alias), optional `id` alias for the remaining atom |
| `expand` | optional `items`; expands selected condensed groups and restores the endpoints of their attachment bonds |
| `replace-group` | terminal abbreviation atom `id` or alias, and `label` for a supported group or element. Rebuilds the chemistry and preserves its existing attachment bond. |
| `define-r-group` | `query` atom ID or alias, `query-bonds` ordered bond IDs or aliases for a query with several attachments, `ports` array of alternative end atoms in rank order within each fragment, optional `name` such as `"R2"`, optional `id` alias for the title |
| `caption` | `text` or `runs`, optional `id` alias, `style`, and `text-anchor` of `"start"`, `"middle"`, or `"end"`. Use `pos` for free text, or `arrow` and optional `side` (default `"above"`) to attach it to a reaction shaft. The caption can be attached before adding the molecules. |
| `set-caption` | Existing caption `id` or alias. Optional `text` or `runs`, `style`, and `text-anchor`. Keeps the caption's position and reaction links. |
| `match-caption-size` | Match selected captions, or explicit `items`, to the body type of `sample`, a pair such as `["nodes","nitrogen"]` or `["objects","heading"]`. Preserves relative run sizes, formatting, wrap widths, and reaction links. |
| `math-formula` | Formula centre `pos:[x,y]`, LaTeX `tex`, optional `id` alias, `point-size` (defaults to the drawing's label size), and `style`. |
| `set-math-formula` | Existing formula `id` or alias. Optional `tex`, `point-size` and `style`. Preserves the centre, rotation and frame scale. |
| `plus` | `pos`, optional `id` alias and `style`. Assign the alias to `pluses` in a reaction step |
| `arrow` | `from`, `to`, optional `bend` or `control` and optional `control2`, `id` alias, `style`, `arrow-type`, optional `equilibrium-ratio`, `shaft-spacing`, and `head-profile`. Set `arrow-type` to `none` for a free line, or `wavy` for a wavy line. |
| `shape` | `shape` of `"rectangle"` or `"oval"`, opposite corners `from` and `to`, optional `id` alias, `style`, and `properties`. Rectangles accept a `corner-radius` in points. |
| `set-shape` | Existing shape `id` or alias, optional `style` and `properties`. For a rectangle, `corner-radius` adjusts the radius in points without resizing the frame. Use zero for square corners. Omitted fields keep their values. Style and properties also work with imported closed curves. |
| `brackets` | Opposite corners `from` and `to`, optional `shape` of `"square"`, `"round"`, or `"curly"`, optional `id` alias and `style`. Address the pair as a `groups` item. |
| `set-arrow` | `id` numeric/alias and `properties` for in-place appearance edits |
| `attach-arrow` | Free normal, resonance or fishhook arrow `id` and `end` (`from` or `to`). Set `atom` with optional `pair`, or `bond` with optional `fraction`. For a fishhook, `atom` and `electron` attach to the dot's `electron-id` shown in the snapshot. Omit the target to detach at the current position. |
| `set-arrow-handle` | arrow `id`, `handle`, `at:[x,y]`, optional `follow-conditions` (defaults to true). Handles include `from`, `to`, `bend`, `control`, `control2`, `["beziers",i,j]` and `["outer-controls","from"]` or `["outer-controls","to"]` when present on the arrow. |
| `retarget-reaction-end` | Linked arrow `id`, `end` (`from` or `to`), and an `atom` ID or alias in the target molecule. Refits the arrow and its conditions and keeps maps between the remaining participants. Set `scope:"route"` to replace the shared participant in all affected steps of this scheme. Target the current molecule to resume following after manual placement. |
| `move-reaction-condition` | Caption `id`, one reagent `atom`, or an `atoms` array with a representative atom per reagent, plus destination `arrow` and `side` (`above` or `below`). Use IDs or aliases. Moving a caption to a bare reaction arrow starts its first condition row. A set of standalone reagents or a set from the same condition row moves together, preserving its layout. |
| `set-equilibrium` | `id` of an existing equilibrium arrow and one or both of `equilibrium-ratio` and `shaft-spacing` |
| `insert` | `text`, optional `filename` hint, `offset:[0,0]`, `atoms` or `bonds` alias arrays, `link-steps:true` to assemble matching reaction SMILES records, and `match-style:true` to adopt drawing dimensions and fonts while retaining source colours |
| `translate` | `delta:[dx,dy]`, optional `items`. With Follow molecules, the arrow ends track the nearest participants and linked plus signs track their neighbouring pairs. Set `snap-angle:true` for the pointer drag’s 15° stops, including parallel paths around painted obstacles. Set `follow-conditions:true` to carry exclusive conditions when moving the arrow itself. `allow-overlap:true` permits new crossings between a mechanism arrow attached at both ends and neighbouring artwork. |
| `rotate` | `angle`, optional `items`, `center` (default selected bounds center), and `allow-overlap` for deliberate crossings with an attached mechanism arrow |
| `rotate-branch` | Attachment `bond` ID or alias, `angle`, and optional `fixed` atom ID or alias. Rotates one side of a non-ring single bond around its stationary end. |
| `reflect-branch` | Attachment `bond` ID or alias and optional `fixed` atom ID or alias. Mirrors the opposite branch across the bond while checking stereochemistry. Both ends stay in place. Use `allow-overlap:true` for deliberate crossings. |
| `resize-bond` | `bond` ID or alias and `length` in points. Moves the smaller branch along the bond axis. Pass a `fixed` atom ID or alias to choose its stationary end. For a ring bond, omit `fixed` to scale the molecule about the bond midpoint. Multiple strokes keep their spacing in points. |
| `insert-bond-atom` | Insert `element` (`C`, `N`, `O` or `S`) into a single `bond`. On a chain, omit `fixed` to move the smaller branch and omit `bend` to prefer a clear bend. Set `bend` to `left` or `right` to choose. The two new spans use the original length. A convex ring can expand along an eligible single bond while carrying its branches, double bonds and fill. A partially unsaturated ring needs an sp³ carbon on its perimeter. An unfused ring uses the median edge length and keeps the original edge midpoint stationary by default. For an outer ring fused along one edge, choose a perimeter bond and omit `fixed`. Both shared atoms stay fixed. `id` aliases the new atom. |
| `remove-linker` | Remove a neutral `atom` between two plain single bonds and reconnect its neighbours. A chain keeps the larger branch stationary. An eligible convex ring of at least four atoms contracts and carries its branches, double bonds and fill. For a chain or unfused ring, optionally set `fixed` to a neighbouring atom ID or alias. An outer ring fused along one edge keeps both shared atoms fixed. `id` aliases the reconnected bond, which becomes selected. Choose a linker clear of mechanism-arrow attachments and repeat units. |
| `hydrogens` | `mode:explicit\|collapse` and optional `items`. Use selected atoms or both ends of selected bonds. With an empty selection, operates on the drawing. Collapse retains isotopic, mapped and arrow-attached hydrogens. |
| `flip-alkene` | Double `bond` ID or alias and optional `fixed` atom ID or alias. Flips assigned E/Z geometry on a non-ring carbon double bond with substituents on both ends. Use `allow-overlap:true` for deliberate crossings. |
| `scale` | positive `factor`, optional `items` and `center`. Use `allow-overlap:true` for deliberate crossings with an attached mechanism arrow. |
| `transform` | optional `at:[x,y]`, `angle`, positive `factor`, and `items`. Uses the selection centre as the pivot for scaling and rotation, then places the resulting artwork centre at `at`. Omit `at` to keep the original centre. Use `allow-overlap:true` for deliberate crossings with an attached mechanism arrow. |
| `duplicate` | optional `items`, `offset` (default one bond length in each direction); selects the new copy |
| `group` | optional `items` and `id` alias; groups selected artwork including its complete connected molecules |
| `ungroup` | optional `items`; releases each selected outer group while leaving nested groups selectable |
| `reaction` | ordered `steps`, optional `id` alias and existing `scheme` id to replace. A step with one straight or curved reaction arrow and at least one molecule can set `follow-participants:true`. |
| `link-arrow` | Reaction `arrow` ID or alias and at least one atom ID or alias for `reactant` or `product`. The assigned end follows its molecule while an unassigned tip stays fixed. Completion preserves the arrow's style, bend, roles and conditions. Supply an existing `scheme` ID or alias to add the step to that route, which must share a drawn molecule. You can choose the scheme when assigning the first end or completing the step. Without `scheme`, a completed step joins a route when exactly one shares a participant. Ambiguous matches save separately with a preview or CLI notice. Use chemical roles for retrosynthesis arrows. |
| `unlink-reaction-step` | `arrow` ID or alias belonging to exactly one linked step. Removes that step's relationships and atom maps, leaving all arrows, molecules and annotations in place. |
| `unlink-reaction-participant` | Linked `arrow` ID or alias and an `atom` in an extra reactant or product. Keeps the artwork and other steps in place, unlinks adjacent separators, and removes atom maps involving the detached molecule. At least one molecule must remain on the same side. |
| `layout-reaction` | existing `scheme` ID or alias. Arranges closed loops around their centres and spaces open routes, forks, and branches between loops from left to right. A two-state loop uses separate forward and return shafts. The arrangement shifts into nearby clear space when needed and keeps surrounding artwork in place. Use `translate` or `transform` for interlocking loops that share intermediates. |
| `reverse-reaction` | Existing `scheme` ID or alias. Reverses its step order, arrow directions, reactant and product roles, and atom-map pairs. Conditions and separators keep their placement. A shaft shared with a step outside the route blocks the reversal. |
| `map-reaction` | existing `scheme` ID or alias. Optional `step` counts from 1. Suggests additional pairs for that step or for all its steps. Uses element, isotope, bonded neighbours, and existing pairs. Review the resulting `auto-map`; ambiguous atoms stay unmapped. |
| `extend-reaction` | `items` or current selection identifies one molecule or a linked arrow with a single participant on the chosen `side` (`product` or `precursor`). Set the requested centre with `at`, or omit it for automatic placement. Add `snap-angle: true` for the editor’s 15° stops or `allow-overlap: true` for deliberate overlaps. Optional `id` binds the scheme and `arrow` binds the new arrow. Use `atoms` and `bonds` to address the selected copy in source ID order. |
| `insert-intermediate` | Linked `arrow` ID or alias and an `atom` in the existing intermediate molecule. Optional `id` binds the new downstream arrow. Keeps conditions on the first step. Carries an existing atom pair through as automatic pairs when both new steps suggest the same intermediate atom. Check the command preview or CLI `notices` for pairs that need remapping. |
| `infer-reaction` | `items` or current selection, optional `id`. Reads unlinked straight arrows, molecules, plus signs and captions, with a clear match on both sides of each arrow. When every new step connects to one existing scheme through shared drawn molecules, `id` refers to that scheme. Inspect `schemes` for the resulting roles. Use `reaction` with explicit steps to resolve ambiguous membership. |
| `repeat-unit` | optional `items`, `shape` (`"square"`, `"round"`, `"curly"`), `label`, and `connectivity` (`"head-to-tail"`, `"head-to-head"`, `"either"`). Select the connected atoms inside the unit. Select the same atoms or target a bracket object to edit an existing unit. Omitted fields keep the existing settings. New units default to square brackets, `"n"`, and head-to-tail. |
| `reflect` | `axis:"x"` (horizontal flip) or `"y"` (vertical flip), optional `items`. Select complete structures to preserve stereochemistry. Use `allow-overlap:true` for deliberate crossings with an attached mechanism arrow. |
| `align` | `mode:left|center|right|top|middle|bottom`, optional `items` and stationary reference `to:[kind,idOrAlias]`; moves selected fragments and drawing objects rigidly |
| `orient-bond` | `bond` ID or alias and `mode:horizontal|vertical|parallel`. For `parallel`, supply a stationary bond ID or alias in `to`. Rotates the complete molecule and its grouped artwork about the bond midpoint. |
| `align-by-atom` | `atom` ID or alias, stationary atom ID or alias in `to`, and `axis:"y"` for the same row or `axis:"x"` for the same column. Translates the source molecule and its group along that axis. |
| `match-bond-length` | `bond` ID or alias and stationary bond ID or alias in `to`. Scales the complete source molecule and its grouped artwork around the source bond midpoint. Keeps the source direction and the reference geometry. |
| `match-bond-style` | Apply colour, widths, label margin, and hash spacing from the bond in `to` to `bond`. Use IDs or aliases. Matches spacing in points when both bonds have multiple strokes. Keeps coordinates, bond order, and stereo depiction. |
| `distribute` | `axis:x|y`, optional `items` and nonnegative `gap` in points. Space at least two rigid molecules, groups, or objects from the first item's edge. Without a gap, use the selected span if it fits. |
| `style` | `properties`, optional `items`; `scope:"document"` changes document defaults instead |
| `delete` | optional `items`; deleting atoms also removes incident bonds |
| `clean` | optional `items`. Cleans complete molecules touched by the selection, or all molecules when nothing is selected. Keeps their centres, labels and atom IDs. A plan fails atomically if any target's chemistry cannot be verified. |
| `clean-branch` | Attachment `bond` ID or alias and optional `fixed` atom ID or alias. Regularises the opposite branch while retaining both attachment positions and the stationary scaffold. Omit `fixed` to clean the smaller eligible side. |
| `set-sdf-data` | `atom` ID or alias, `title` string, and the full `fields` list as pairs of field name and text value. |
| `fill-ring` | `at` point inside a bounded ring, plus `color` as a six-digit hex colour or `null` to clear the fill |
| `aromatic` | `mode` set to `"circle"` or `"bonds"`, optional `items`; changes how the selected connected molecules are drawn |
| `style-aromatic-circle` | `at:[x,y]` inside a ring that already has a circle. Set `radius` or `line-width` in points. Pass null to inherit the default. The drawing snapshot lists each ring’s centre and dimensions under `aromatic`. |
| `restore-aromatic-orders` | Optional `items`. Restores alternating bonds for flagged ChemDraw imports with intact centred ring circles. Omit `items` to include all flagged rings. Use when the intended aromatic chemistry is known. |

`insert` accepts molecule and reaction SMILES, MOL/SDF, RXN, CDXML, native EDN, and molsketch SVG through the same importer as paste/drop. Its offset translates the imported coordinates. For reaction records, inspection returns the new scheme and atom pairs. The CLI writes one record per step with `--write route.smi`. For a drawing with one linked step, use `--write step.rxn` to transfer its molecular geometry, reagents and maps. For a step in a longer route, select its arrow in the live editor and use **Save selection as RXN**. Use CDXML for reaction artwork and cross-step links. Binary CDX can be loaded with CLI `--input` or browser Open/drop.

Alias arrays are ordered by source ID. MOL and SDF SUP groups appear as expandable labels. Supported SRU groups retain bracket geometry and crossing bonds, including explicit bond correspondence in V3000. Supply one entry per visible inserted atom or bond, using null for entries without an alias.

Read `sdf-records` in the snapshot for source atom IDs, titles, and fields. To edit a salt, use any atom in its record, including a disconnected counterion. Supply all fields to keep and omit any fields to remove. Field values can contain newlines between nonempty lines. Use SDF, an editable drawing, or editable SVG to retain the data.

Use `node target/agent.js --input route.smi --link-steps --write route.cdxml` or `insert` with `link-steps:true` for a multiline route. Compare atom IDs on both sides of a shared intermediate in the snapshot. The importer matches isomeric structures with their atom-map assignments and keeps ambiguous records separate. Resolve conflicts explicitly in the scheme editor.

`chain` makes regular 120° zigzags. For example, `{"op":"chain","atom":"oxygen","bonds":6,"id":"end"}` extends an existing oxygen. A following `set-atom` can change the new end to another element. To connect two existing atoms, use `{"op":"chain","atom":"oxygen","join":"nitrogen","bonds":4}`. The chain fits their exact positions with equal bond lengths, and `id` refers to the existing endpoint. The automatic zigzag tries the other side if the preferred route intersects existing bonds, atoms, or foreground artwork. Supply `flip` to require a specific side. With the manual **Chain (J)** tool, drag onto an existing atom and release when it is highlighted. Hold **Shift** to try the other side and **Alt** for deliberate overlap.

`join` translates a separate source molecule so `from` coincides with `to`, then transfers its bonds to `to`. In a single connected molecule it joins the two existing positions without translating the rest. The target keeps its ID and coordinates. For example, place a five- and six-membered ring on opposite sides and join their facing carbons to make a spiro junction. Matching atoms can share their bonds by replacing a written hydrogen. A join checks valence, explicit atom properties, bond orders and assigned stereochemistry before committing.

`ring` starts at its first vertex. `atom` shares that vertex to form a spiro junction and defaults to the largest gap between neighbours. `bond` shares the first edge and matches its length, preferring a side clear of ring faces, other bonds, and foreground artwork. Side means left or right looking along the bond's ordered endpoints. Choose an explicit `side` or `angle` and set `"allow-overlap":true` to draw over foreground artwork. This also allows fusing a differently sized ring on an occupied side. Set `"allow-crossings":true` when new ring or attachment bonds intentionally cross existing bonds. `attach-to` creates a new ring and a single bond from the named atom to its first vertex. `angle` points toward the ring centre and sets the direction of that new bond. New attachment bonds replace counted hydrogens where needed. `alternating` chooses the fullest valid pattern and preserves existing ring bonds and the remaining counted hydrogens. The optional `atoms` and `bonds` arrays each contain `size` aliases in cyclic order, with null for unnamed entries. For the single bond between rings, use the separate `attachment` alias. `{"op":"ring","attach-to":"aryl","alternating":true,"attachment":"biaryl-bond"}` adds a benzene ring to an atom named `aryl`.

When `atom` or `attach-to` is used without an `angle`, the ring can rotate to clear crossing bonds and avoid enclosing other atoms.

Shape `properties` takes the booleans `filled`, `dashed`, and `bold`. These match the canvas **Shape options** menu. A shape uses `style.color` for both the stroke and its solid fill. Outline edits preserve imported shading or hatching. Setting `filled:false` removes the fill effect, and turning the fill back on creates a solid fill. Use `["objects", id]` with `translate`, `rotate`, `scale`, or `select` to continue editing.

```json
[
  {"op":"shape","id":"frame","shape":"rectangle","from":[40,60],"to":[130,110],"properties":{"dashed":true,"bold":true},"style":{"color":"#3B7E88"}},
  {"op":"rotate","items":[["objects","frame"]],"angle":15},
  {"op":"select","items":[["objects","frame"]]}
]
```

Atom properties include `elem` (element symbol, default carbon), `charge` (-128…127), `isotope` (mass number), `radical` (0 none, 1 singlet, 2 doublet, 3 triplet), `hydrogen-count` (0…14), `label`, `label-visibility` (`auto`/`show`), `label-alignment` (`left`/`right`/`above`/`below`), `hide-hydrogens?` (boolean), and `style`. `null` clears optional chemical properties and explicit label alignment. `label` parses `Cl`, `NH2`, `15NH3+`, `Fe3+`, `D`, `T`, `CH3•`, and `CH2:`. Setting a label resets its chemical fields before explicit property overrides. Changing `elem` clears the old label, charge, isotope, radical and explicit hydrogens by default. Include any replacement values in the same command. Editing only charge or isotope preserves unrelated properties. Source font styling carries through ordinary atom edits.

Use `{"op":"adjust-charge","id":"acid-oxygen","delta":-1}` to get the effect of pressing **−** on that atom. A formula whose counted hydrogens match the usual valence updates with its charge, so a carboxylic OH becomes O⁻. Use `set-atom` with explicit `charge` and `hydrogen-count` when you need exact fields.

Use `{"op":"adjust-charge","id":"acid-oxygen","delta":0,"circled":true}` to change a unit charge to a circled sign. Set `circled` to `false` for a plain sign. A positioned mark keeps its centre. The atom's charge and hydrogen count are preserved.

Use `{"op":"rotate-branch","bond":59,"fixed":54,"angle":-30}` to pivot a branch clockwise about atom 54. Omit `fixed` to rotate the smaller eligible side. This preserves the bond lengths and the position of the fixed side. A rotation beyond the stereochemical limits or through an atom label or foreground artwork rejects the plan. Set `"allow-overlap":true` for deliberate visual overlaps. Read the actual bond and atom IDs from the current snapshot.

Use `{"op":"flip-alkene","bond":59,"fixed":54}` to reflect the branch opposite atom 54 across the double bond. Both ends of the double bond stay in place. Omit `fixed` to use the smallest clear eligible branch. Both `flip-alkene` and `reflect-branch` reject changes to neighbouring stereochemistry. The overlap option overrides drawing clearance only.

`condense` takes a connected selection bounded by plain single bonds. For an attached fragment, the atom at the lowest-numbered attachment bond keeps its ID. Supply `atom` to choose another attachment atom. A standalone fragment uses its leftmost atom by default. Condensing an existing abbreviation changes its name while preserving the hidden graph. `expand` restores the fragment, and SMILES, MOL and SDF use its expanded chemistry. CDX/CDXML retain connected positions. Use molsketch or editable SVG to retain vacant positions.

Use `set-atom` with `properties.label` to write a terminal group such as `CN`, `NC`, `NO2`, `N3`, `CONH2`, `CF3`, `CO2Et`, `SO2Me`, or `Cbz`. Condensed chains such as `O(CH2)3OH` and `O[CH2CH2O]2Me` also expand. Write them from the attachment outward. Pasted Unicode subscripts are accepted. To change an existing abbreviation's chemistry, use `{"op":"replace-group","id":"end","label":"N3"}`. Use `condense` for a literal rename.

Use `{"op":"set-atom","id":"link","properties":{"label":"O[CH2]2NH"}}` at an ordinary atom between two plain single bonds to make a two-ended counted linker. Use `{"op":"replace-group","id":"link","label":"O[CH2]3NH"}` to update its chemistry, or `condense` to rename it. The formula runs from the left attachment to the right, or top to bottom for a vertical span. Leave room for the label and both bond strokes.

Use `NHBoc`, `NHCbz`, `NHFmoc` and `NHAlloc` for N-linked carbamates. `OTBS`, `OTIPS`, `OAc`, `OBn`, `OMs`, `OTs` and `OTf` attach at oxygen. `Bpin` attaches at boron. All expand to atom and bond graphs.

Use `properties.label: "[F,Cl,Br]"` or `"NOT [F,Cl,Br]"` to set an atom list in a structure query. The snapshot shows the ordered elements and exclusion flag. Save the query as MOL, SDF, CDX, CDXML, or editable SVG. Set concrete elements before requesting SMILES.

Draw the query and its alternatives as separate molecules. Leave a terminal carbon or a generic R on a plain single bond at each attachment. Place the alternatives together so the generated frame encloses just those fragments. For example, `{"op":"define-r-group","query":"phenylEnd","ports":["fluoroEnd","methoxyEnd"],"id":"substituents"}` chooses the next available R number. The snapshot lists the definition under `r-groups` and exposes `attachment-point` on the marked atoms. Use `set-caption` on the title to rename the definition and its linked query. Use editable SVG for Molsketch or CDX/CDXML to exchange the named query. For a two-attachment query, add `"query-bonds":["toAmine","toAryl"]` and supply two ends per alternative in the corresponding order. The snapshot includes the ranked query bonds.

Labels such as `Boc`, `Ph`, `Bn`, and `OMe` carry one-ended chemical graphs. Use a single bond to attach the group. The snapshot marks expandable groups with `expandable?`. Use `expand` to inspect the hidden atoms. MOL and SDF retain supported labels as abbreviation groups with the full connection table. SMILES writes the expanded graph. Display-only labels such as `R1` require a chemical graph for molecular export. Adjacent labels may lengthen the attachment bond when `add-bond` or `set-atom` would crowd the text.

Both atom commands accept formatted labels such as `¹⁵NH₃⁺`, `¹⁸O⁻` and `CO₂H`. Use superscripts for isotopes and charges and subscripts for hydrogen counts. The snapshot exposes the resulting chemical properties or expandable group.

Use `number-atoms` for drawing annotations. In `set-atom`, `atom-number` takes text such as `"12a"` or null to clear it, and `atom-number-hidden?` controls visibility. Drawing numbers have no effect on reaction atom maps or molecular identity.

In `set-atom`, set `properties.unsaturation` to `"unsaturated"` to require an unsaturated bond, `"saturated"` to exclude all unsaturated bonds, or null to clear the constraint. Select the query atom in `find-structure` to use it alone or as part of a larger fragment. CDX, CDXML and editable SVG carry both modes. MOL and SDF carry the unsaturated mode.

Set `properties.substitution-count` to an exact count such as `"2"`, a maximum such as `"<=2"`, `"6+"`, `"*"` for as drawn, or null to clear it. `find-structure` counts non-hydrogen neighbours, including when isotopic hydrogens are drawn explicitly. CDX and CDXML preserve exact and maximum counts and convert as drawn to the current exact count. MOL and SDF support exact counts from zero to five, six or more and as drawn. Editable SVG retains all modes.

Set `properties.hydrogen-query` to 0 to require no additional hydrogens, 1–4 to require at least that many, or null to clear the constraint. Hydrogen atoms explicitly drawn in the query are counted separately. This field is independent of the label’s `hydrogen-count`. MOL, SDF and editable SVG retain all five modes. CDX and CDXML retain H0.

For legacy MOL and SDF atom aliases, set `properties.mol-alias` to one line of literal text or null to clear it. The recorded atom remains under the alias. Set `properties.label` explicitly to resolve the alias into an element or a recognised group before SMILES export.

Use `set-atom` with `{"label-face":3,"style":{"font":"Arial","font-size":12.5}}` in `properties` to style the whole atom label. The face values are 0 for regular, 1 for bold, 2 for italic and 3 for bold italic. Formula scripts and chemical identity are retained.

Bond properties include `order` (1, 1.5, 2, 3), `display` (`solid`, `dash`, `bold`, `wedge`, `wedge-end`, `hash`, `hash-end`, `wavy`, `hollow`, `hollow-end`), `display2` (`solid`, `dash`, or null to inherit), `double-side` (-1, 0, 1, or null for automatic), `z-order` (signed 16-bit integer or null), and `style`. For ordered endpoints `[a,b]`, a wedge starts at `a` and an `-end` variant starts at `b`. A double bond with `display: "wavy"` uses crossed strokes and represents unspecified E/Z geometry. Side +1 offsets along `[-dy,dx]`, -1 reverses it, and 0 centres the double bond. Imported ChemDraw automatic and manual flags survive unrelated edits. Higher drawing orders pass above lower ones at a crossing. The bond ID breaks ties when no explicit order is set. Creating a duplicate bond or a self bond is rejected. CDX and CDXML use solid strokes to preserve the chemistry of dashed double bonds in ChemDraw. Molsketch restores the original strokes on reopen. Use SVG for the exact artwork.

Set the bond property `topology` to `ring`, `chain`, `ring-or-chain`, or null to clear it. Supply the query bond in `find-structure` with `items:[["bonds","query-bond"]]` to find matching bonds in the drawing. CDX, CDXML and editable SVG retain each choice. MOL and SDF store explicit `ring-or-chain` as unrestricted.

In `add-atom` and `set-atom`, set `ring-bond-count` to `none`, `as-drawn`, `two`, `three` or `four-or-more`. Use null to clear the query. Send the atom in `find-structure` with `items:[["nodes","query-atom"]]`. Save these constraints in CDX, CDXML, MOL, SDF or editable SVG.

Set `query-order` to `single-or-double`, `single-or-aromatic`, `double-or-aromatic` or `any`. A numeric `order` assignment clears the query, and `query-order: null` returns to the displayed single bond. Drawn searches can combine alternative bond orders, ring or chain constraints, and atom lists. Save query chemistry as CDX, CDXML, MOL or SDF.

In `set-bond`, `reaction-center` accepts `centre`, `made-or-broken`, `order-changed`, `made-or-changed`, `not-centre`, `unchanged`, `unmapped` or null to clear. Set `reaction-center-hidden?` to true to hide a visible mark. CDX, CDXML and editable SVG retain the marks. RXN keeps each supported reacting-centre type and the step's atom maps.

For a coordinate bond, use `{"op":"add-bond","id":"coordination","ends":["donor","acceptor"],"properties":{"display":"dative"}}`. A coordinate bond has order 1 and counts toward the acceptor's valence. Use `display: "dative-end"` with the same ordered endpoints to reverse the direction. CDX, CDXML and MOL/SDF reopens store donor first with `display: "dative"`.

The arrow types are `normal`, `both`, `equilibrium`, `retrosynthetic`, `fishhook`, `wavy`, and `no-go`. Use `bend` for an editable circular arrow passing through three noncollinear points. This uses the same geometry as dragging the manual bend handle. For a Bézier arrow, `control` creates a quadratic and adding `control2` makes it cubic. Use either `bend` or Bézier controls. Equilibrium and retrosynthesis arrows curve both shafts along the centre path. `shaft-spacing` gives the gap between shaft centrelines in points. For equilibrium, `equilibrium-ratio` gives the forward-to-reverse ratio and 1 means equal shafts. Use `set-equilibrium` to edit either property on an existing equilibrium arrow.

Set `head-profile` to `"chemdraw"` with Bézier controls on normal, resonance (`both`), or fishhook arrows to use the measured ChemDraw solid-head profile. `from` and `to` are the shaft anchors. The solid head extends beyond its anchor in the direction of the end tangent.

`set-arrow` changes appearance and keeps the object ID. Set `properties.arrow-type` to reuse the arrow’s path with a different preset. Linked reaction arrows offer `normal`, `equilibrium` and `retrosynthetic`. Switching to or from retrosynthesis on a single linked shaft preserves the chemical direction and atom maps. Attached ends refit when they need more room, and the command fails if the new ink cannot clear the attachments. Set `head` and `tail` to `none`, `full`, `half-left`, or `half-right`. `head-type` accepts `solid`, `hollow`, or `open`. `line-type` accepts `solid`, `dash`, `bold`, or `wavy`. Set `no-go` to `cross`, `hash` for a double slash, or `none`. Dimensions `line-width`, `head-length`, `head-center` (shaft inset), and `head-width` (half-width) use points. Imported Bézier heads use their handles for head geometry. An equilibrium arrow also accepts `equilibrium-ratio` and `shaft-spacing`. A retrosynthesis arrow has an open chevron. Adjust it with `head-length` and `shaft-spacing`.

```json
{"op":"arrow","from":[50,50],"bend":[80,70],"to":[110,50],"arrow-type":"fishhook"}
```

For a mechanism arrow, draw the curve and attach its ends. The snapshot lists each atom's `chemical-symbols` with a `pair-id` for every lone pair. A fresh atom numbers its first pair 1. Bond fractions run from the first to the second atom in the bond's `ends` array and default to 0.5. The endpoints follow these marks during manual and command edits. Read a fresh snapshot after reopening CDX or CDXML because IDs may be reassigned. [Example mechanism](mechanism.json)

```sh
node -e 'const fs = require("node:fs"); const blank = JSON.parse(require("node:child_process").execFileSync(process.execPath, ["target/agent.js", "--new"])); const commands = JSON.parse(fs.readFileSync(".agents/skills/molsketch-drawing/references/mechanism.json")); console.log(JSON.stringify({version: 1, base: blank.revision, commands}))' |
  node target/agent.js --new --plan - --write mechanism.svg --write mechanism.cdx
```

In the live editor, use the example array as `commands` and set `base` to the revision of a blank drawing at version 1.

Use `reaction` to link existing artwork into an editable scheme. Each step takes `reactants` and `products` as arrays with one atom ID or alias per connected molecule. Supply `arrows` as arrow IDs or aliases. Optional `above` and `below` arrays contain `["objects", id]` captions or `["nodes", id]` molecules. Optional `pluses` contains plus caption IDs. The `atom-map`, `manual-map`, and `auto-map` fields take pairs of reactant and product atom IDs. An intermediate can be the product in one step and the reactant in the next.

```json
{"op":"reaction","id":"route","steps":[{"reactants":["start"],"products":["intermediate"],"arrows":["first"],"above":[["objects","conditions"]]},{"reactants":["intermediate"],"products":["finish"],"arrows":["second"]}]}
```

The snapshot exposes schemes and their step IDs. Use `scheme` with an existing ID to replace that scheme's steps. Molsketch, editable SVG, CDX and CDXML retain the links. In the browser, **Shift-R** links steps from the arrows and surrounding artwork. When a new arrow joins a single route, the existing steps and their maps carry through.

Reflection keeps text readable, swaps outward label alignment, and reverses wedge/hash depth so absolute stereochemistry is retained. Select complete connected structures for reflection. Alignment/distribution treat each connected selected fragment as a unit, and each caption/arrow as another unit; they do not flatten molecular bond geometry. Duplication uses the same source-preserving insertion path as normal copy/paste, retaining chemical subgraphs and format metadata.

An alignment reference can be an atom, bond, drawing object or group. The visible bounds of its complete molecule or outer group set the target. For example, `{"op":"align","mode":"center","items":[["objects","conditions"]],"to":["objects","arrow"]}` centres a caption above the arrow without moving the arrow or changing the caption's height.

Caption `runs` have `text` and optional `font`, `size` in points, `color`, and numeric `face`. Add the flags for bold (1), italic (2), underline (4), subscript (32), or superscript (64). Use one script flag per run. For example, `{"op":"caption","id":"acid","pos":[100,72],"runs":[{"text":"H"},{"text":"2","face":32},{"text":"SO"},{"text":"4","face":32}]}` draws H₂SO₄. Use JSON newline escapes for multiple lines. `set-caption` with plain `text` preserves the styles on the unchanged prefix and suffix. Supply `runs` when you want to control the formatting of replacement text.

Both caption commands accept `line-spacing`. Use `"auto"` for uniform font-driven spacing, `"variable"` to fit each line, a number from 0.1 to 1638.35 for fixed points, or `null` to use the drawing default.

Set `wrap-width` to a whole number from 1 to 32767 points to wrap the paragraph. Use `null` to clear it. Explicit newlines stay in the caption.

Style properties: `bond-length`, `line-width`, `bold-width`, `bond-spacing` (fraction of each bond's actual length), `bond-spacing-abs` (points, taking precedence over relative spacing), `margin`, `hash-spacing`, `font`, `font-size`, `color` (`#RRGGBB`). Dimensions must be positive except a zero margin is allowed. Null clears an absolute-spacing override. Selected-node/caption styling updates imported runs as well as their entity styles. Document styling changes defaults; imported per-object/per-run overrides still apply. Absolute-spacing fields survive native ChemDraw's saved data, but its tested CDXML import renders different gaps; the exporter warns. Prefer relative spacing for that workflow until resolved, and use SVG to retain exact artwork. Inspect the actual render when changing fonts or sizes.

Standalone placement uses the template’s visible centre. Catalog templates inherit the current bond length and stroke widths. The new artwork is selected after placement. Alias arrays follow the template’s atom and bond order. With `atom`, an optional `anchor` selects a template atom by its one-based local ID. Both glucose anomers default to their anomeric oxygen (ID 7). Templates with a named attachment use that site. Automatic attachment defaults to an available atom. `angle` controls the outgoing attachment bond. The connecting bond is last in `bonds` and can also receive its own alias through `attachment`. With `bond`, `edge` identifies a local template bond and `side` is `left` or `right` relative to the target bond’s first-to-second endpoint direction. Omit them for automatic placement on a compatible edge and side. The host bond and both atoms keep their IDs. Alias arrays cover the newly added items. Browser-saved selections can also be exported as editable SVG and supplied to `insert`.

With `bond`, set `reverse: true` to swap the endpoints of the chosen template edge on the same side. For example, use `{"op":"template","name":"morpholine","bond":"seam","edge":8,"reverse":true}` to swap which end of the seam lies nearest the oxygen. The reverse fit checks valence and surrounding artwork.

Template names include `cyclohexane-chair`, `oxane-chair`, `norbornane`, `bicyclo-2-2-2-octane`, `spiro-3-3-heptane`, `decalin`, `5alpha-androstane`, `alpha-d-glucose`, `beta-d-glucose`, `indole`, `benzofuran`, `benzothiophene`, `quinoline`, `isoquinoline`, `naphthalene`, `morpholine`, `piperazine`, `ouabagenin`, and `alpha-l-rhamnose`. Bicyclo[2.2.2]octane attaches at bridgehead 1. Spiro[3.3]heptane attaches at the outer vertex of its first square, local atom 3. Attachment replaces counted hydrogens where a new bond needs the room. The default morpholine and piperazine attachment is a nitrogen. Use quinoline local atom 9 for C2 or indole local atom 7 for C3.

The cage templates `7-oxanorbornane` and `adamantane` default to bridgehead 1. `nortropane` uses the bridge nitrogen at local atom 8. `cubane` uses the outside corner of the front face at local atom 8.

The aromatic ring templates are `pyrrole`, `furan`, `thiophene`, `imidazole`, `pyrazole`, `oxazole`, `thiazole`, `pyridine`, `pyrimidine`, `pyridazine`, and `pyrazine`. Their default anchor is the first carbon following the initial heteroatom or adjacent pair. For example, `{"op":"template","name":"thiophene","bond":"benzene-edge"}` fuses thiophene to a compatible edge of benzene.

Automatic attachment searches nearby angles when the usual direction would cross a bond or crowd an atom. It leaves the host structure and the template's internal geometry intact. An explicit `angle` can place an intentional crossing. Preview the result against the surrounding artwork.

With `atom` and `share-atom` set to true, the matching terminal atoms share one position and the host atom keeps its ID. A template alias at the shared site resolves to that ID. The shared template uses `angle` to aim its existing bond from the shared atom. For ouabain, place `ouabagenin` with an alias on atom 27, then place `alpha-l-rhamnose` at that alias. The rhamnose template defaults to sharing its anomeric oxygen at atom 7. Set `share-atom` to false for a new attachment bond.

Glucose local IDs 2–6 are carbons C1–C5, and IDs 7–10 are the hydroxyl oxygens on C1–C4. To join two β-D-glucose units into β-cellobiose, place the acceptor and give C4 and its hydroxyl oxygen aliases. Delete that hydroxyl oxygen, attach a second `beta-d-glucose` at C4, and set the new connecting bond to `hash` from the acceptor C4 toward the donor oxygen. Verify the stereochemical SMILES after joining.

Template atom 7 is the anomeric hydroxyl of both `3-amino-3-deoxy-alpha-d-glucopyranose` and `6-amino-6-deoxy-alpha-d-glucopyranose`. To assemble Kanamycin A, place the three chair templates separately, then use `join` to share those oxygens with local atoms 7 and 9 of `2-deoxystreptamine`, respectively. Both donors keep their chair geometry.

Use `{"op":"fill-ring","at":[52,41],"color":"#E1ECF3"}` to fill the smallest bounded ring containing that point. The snapshot lists each coloured face as its atom IDs and colour. SVG and molsketch retain the editable fill. EMF and PDF include the vector artwork. CDX and CDXML encode closed curves. Molsketch restores the ring attachment when the vertices still match the atom positions.

Use `aromatic` with `mode` set to `"circle"` to show delocalised rings within the selected connected molecules. SVG and EMF retain the artwork. CDX and CDXML carry editable circles for supported six-membered rings. Other rings use editable bond lines, with a warning when the display changes. SMILES retains the molecular identity.

Use `{"op":"stereo-group","items":[["nodes",3]],"group":"&17","show-label":false}` to assign atom 3 to mixture group 17 and hide its marker. Choose `"abs"` for absolute, `"or1"` for a numbered relative group, or `"none"` to clear membership. Omit `group` to change only visibility. Assign several stereocentres the same group in one command by selecting all their IDs. Read `stereo-group` and `stereo-label-hidden?` in the snapshot to verify the result. Group membership transfers through V3000 and CXSMILES, which omit annotation visibility.

Imported stereocentres without a drawn wedge can report `tetrahedral-order`. It lists the four ordered bond IDs, with `0` for an implicit hydrogen. SMILES, MOL and SDF use the stored configuration. `invert-stereocentre` and `mark-stereo-unknown` also accept those atoms and make the change visible.

Use `{"op":"stereochemistry","items":[["nodes",3],["bonds",11]],"show":true}` to annotate the selected centre and double bond. The snapshot's `stereochemistry` array reports their displayed descriptors. CDX, CDXML and editable SVG retain the labels.

Use `--chemdraw-stereobonds` to draw those configurations as stereobonds in CDX and CDXML outputs. In the live editor, choose **Add stereobonds for ChemDraw** in File. Inspection and SVG exports continue to use the original artwork.

Inspection includes full visible entities, bounds, styles, selection, source conversion warnings, and revision. It intentionally omits large opaque source trees; those remain in the editable document. The CLI result also includes `exports` with warnings for each output. Keep a native drawing or SVG alongside chemical-only exports when the drawing contains captions or arrows.
