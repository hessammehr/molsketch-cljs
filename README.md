# molsketch-cljs

A browser-based, keyboard-driven chemical drawing workspace in ClojureScript.

[Try the published app](https://hessammehr.github.io/molsketch-cljs/) (the published version may lag local development).

## Development

Install Node.js and a JDK, then:

~~~sh
npm ci
npm run dev
~~~

Open [localhost:9500](http://localhost:9500). Java runs the development compiler; users only need a browser. If Java is installed outside the system search path, set JAVA_HOME to its JDK directory before running these commands.

~~~sh
npm test
npm run build
~~~

The production build is a static site in resources/public. No server, installed helper, or native wrapper is required for editing or export.

After a build, run the standalone drawing walkthroughs with `npm run test:browser`. Install the test browser once with `npx playwright install chromium`. To use an already running standalone build, set `MOLSKETCH_BROWSER_URL` to its URL.

## React embedding

Build the full editor as a local React package with `npm run build:react`. The [React integration guide](docs/react.md) covers installation, loading a drawing, and saving edits in a host application.

## Drawing

In a narrow pane the drawing buttons use symbols. Hover for the full tool name and shortcut, or press **?** to open the shortcut list.

Click **Ring fill**, then click or drag through ring interiors. The chevron opens fill swatches, a custom colour picker and hex field, and **Clear fill**. A drag previews each ring it reaches, then applies the stroke as one undoable edit. Fused rings can be filled individually. **Esc** cancels an active stroke or returns to selection. Fills move with their rings and are retained in molsketch, editable SVG, EMF, and vector PDF. CDX and CDXML place separate closed curves behind the artwork. Molsketch restores the editable fill when the curve still matches its ring.

- Click **Bond** or press **B** for a single bond. **Double** and **Wedge** have their own buttons. The chevron beside **Bond** opens the other types and shows their shortcuts. Click an atom to add a bond at an open angle, click a bond to apply the chosen type, or drag to choose its direction. At a terminal atom, the 30° steps follow the existing bond. An atom at the snapped endpoint previews a connection. Hold **Alt** for free placement.
- **J** draws a regular zigzag chain from empty space or an atom. Length follows the drag. **Shift** flips the zigzag and **Alt** frees its direction. With Bond or Chain, drag onto an existing atom and release when it is highlighted. A chain fits the two endpoints with equal bond lengths. **Escape** cancels the preview.
- **4–8** or the chevron beside **Ring** chooses a ring size. The chevron offers sizes 3–12 and remembers its own **Alternating double bonds** setting. Point at an atom or bond to preview the attachment and any new double strokes. Hold **Shift** to preview alternating bonds and release it to return to the brush setting. **Automatic** shares an atom when it has room for two bonds and uses a single attachment bond when it has room for one. Choose **Share atom** for a spiro junction or **Attach by bond** to link two rings. Point at a bond and drag across it to choose the side of a fusion. The preview highlights the ring face or bonds blocking placement. Drag to the clear side, or hold **Alt** to allow a deliberate overlap and free the drag angle. Hover an atom or bond and press the number to place immediately. **Alt-number** reverses the direction.
- While dragging, press **4–8** to resize a ring or **1–3**, **W** or **H** to change the bond brush. Release to apply the preview in one step. **Esc** or **⌘/Ctrl-Z** cancels an active drag.
- Ring placement can replace hydrogens shown in a formula label. With **Automatic**, point **5-ring** at **NH₂** to share the nitrogen or at an alcohol **OH** to share the oxygen as an oxonium centre. The preview shows the updated label and highlights the new bonds. Use **Attach by bond** for a neutral ether.
- Choose **Ring**, then **Build bridge**, or press **Shift-B** away from an atom. Pick two atoms to bridge a ring or link separate molecules. Both ends stay fixed. Press **C**, **N**, **O** or **S** to choose the new element and **[ / ]** to change the number of atoms. Drag between the ends to place the path in one gesture, or click both ends and press **Enter** to apply the preview. **Shift** flips the path and **Esc** cancels.
- **V / U** switches between rectangular and freehand lasso selection. The lasso can follow the curve of an arrow. Hold **Shift** to include the previous selection. You can press or release it while dragging. **Escape** cancels the drag. **Shift-click** toggles a picked item. Double-click an atom or bond with Select or Lasso, or tap **Space** over it, to select the connected molecule. **Shift-double-click** adds it to the selection. **Enter** edits the item at the pointer. Drag a selection from any of its atoms or internal bonds. A terminal atom pivots at its existing bond length within the bounds of nearby stereochemistry. An internal atom moves its molecule. **Option/Alt** reshapes the picked atom freely. Double and triple bonds keep their stroke spacing as they stretch. To join atoms, release the drag on a stationary atom when the join preview appears.
- Select a branch attached by one single bond and drag it to pivot around the attachment. **Shift** snaps to 30° steps and **Alt/Option** duplicates. You can also right-click the attachment bond and choose **Rotate branch…** to rotate either side with the pointer or keyboard.
- Right-click a single attachment bond and choose **Copy branch to atom…** to preview and copy the smaller side onto other atoms. Select the atom at the root first to choose the other side. Each click places one copy and keeps the tool ready for another. **Esc** or **Done copying** returns to Select.
- Right-click an assigned non-ring carbon double bond and choose **Flip alkene geometry…** to preview the other E/Z configuration. **Switch end** or **← / →** changes which branch moves when both ends are eligible. **Enter** applies the preview and **Esc** cancels. Both double-bond atoms stay in place and neighbouring stereochemistry is preserved.
- Drag a bond with Select or Lasso to move its two ends together. Double-click the bond to select its whole molecule, then drag from the same bond to move the molecule as a unit. **Option/Alt** duplicates the selection, and **⌘/Ctrl** snaps it into alignment with nearby artwork.
- To fuse two rings already on the canvas, double-click the ring to move. Drag its outside bond onto a matching outside bond of the other ring and release when the shared edge lights up. **Shift** constrains movement to one axis and bypasses fusion. **Escape** cancels.
- Choose **Eraser** or press **Shift-Delete**. Click an item or sweep across several items in one undoable edit. **Escape** cancels a sweep before release. Eraser and **Delete** remove plain skeletal ends that lose their last bond and keep any unpicked labelled atoms.
- Hold **Option/Alt** when dragging a molecule selection, caption, or arrow to duplicate it. On a single isolated atom, it allows free placement when a join is available. Press or release the key at any point during the drag to switch the preview. **Shift** constrains movement or duplication to a horizontal or vertical axis. **Escape** cancels the drag and **⌘/Ctrl-D** duplicates the selection by a bond length in each direction.
- **Edit → Arrange selection** aligns or equally spaces connected fragments and drawing objects without changing their internal geometry. **X / Y** reflect complete selected structures horizontally/vertically while retaining stereochemistry. **< / >** scale selected geometry, keeping label sizes and line widths.
- Choose **Align to artwork…** under **Arrange selection** to align against a stationary molecule, group or drawing object. Choose an edge or centre, point at the reference to preview, then click or press **Enter** to apply. Click blank space or press **Esc** to cancel.
- Choose **Space horizontally** or **Space vertically** to preview equal gaps between selected drawings. Enter **Gap (pt)** for exact spacing or leave it blank for automatic spacing. The first item stays in place. **Enter** applies and **Esc** cancels.
- **Shift-D** or **Edit → Arrange selection → Transform…** lets you place the selection's centre by its drawing coordinates in points, rotate it counterclockwise in degrees, and scale its geometry by a percentage. Preview all four values and apply them as one edit.
- With the canvas focused, use the **arrow keys** to move selected artwork by **1 pt**, or **Shift-arrow** for **10 pt**. Holding a key produces one undo step on release. Press **Escape** during the hold to cancel.
- Hold **⌘/Ctrl** while dragging complete molecules, groups, or drawing objects to snap their visible edges or centres to nearby artwork. The dashed guides show the alignment. Add **Shift** to limit the drag and snapping to one axis.
- Select a molecule, group, or several objects to show the transform frame. Drag the round grip to rotate in 15° steps. **Alt** frees the angle and **Shift** snaps to 45°. Drag a corner to resize uniformly from the opposite corner. **Alt** resizes from the centre and **Shift** snaps to 10% steps. Release to commit or press **Esc** to cancel.
- **⌘/Ctrl-G** groups selected molecules, arrows and captions. Select any member to move or duplicate the whole group. **⌘/Ctrl-Shift-G** releases the outer group. Both commands are also in **Edit → Arrange selection**.
- Use the **N** and **O** toolbar buttons or the adjacent element chooser to pick a brush, then click an atom or blank space. At an atom, **C, N, O, S, P** set those elements. **F**, **I**, **B**, and **L / Shift-C** set fluorine, iodine, bromine, and chlorine. **H**, **D**, and **K** set hydrogen, deuterium, and potassium. **Shift-B**, **Shift-N**, and **Shift-S** set boron, sodium, and silicon. **W** and **Q** also set nitrogen and oxygen. **0** or **1** on an atom adds a single bond. **1–3** on a bond sets its order, and **1–3** in empty space chooses a bond tool.
- Choosing a different element starts it with its natural isotope, neutral charge, and automatic hydrogen count. Set specific values by typing a formula in **Edit atom**, such as `18O-` or `15NH3+`.
- **Edit atom** also accepts pasted formulas with scripts, such as **H₂O**, **¹⁸O⁻**, **¹⁵NH₃⁺**, and **CO₂H**. A wide terminal label can lengthen its single bond along the existing direction to keep the stroke visible.
- Type `[F,Cl,Br]` or `NOT [F,Cl,Br]` into an atom label to include or exclude those elements in a structure query. Press **T** over the list or choose **Edit atom list…** from its context menu to change it. Save queries as MOL, SDF, CDX, CDXML, or editable SVG. To export SMILES, first choose a concrete element for each list.
- Right-click an atom to pick a common element, or a bond to pick its order or wedge direction. **Shift-F10** opens the same choices from the pointer or a single selection. Use the arrow keys and **Enter** to choose, or **Esc** to close.
- **T** starts editing the atom label or caption under the pointer, and arms Text over blank space. **Enter** or **Edit → Edit item…** also edits the hovered or selected item. Type the atom label in place, with **Atom properties** for charge, isotope, radical, hydrogen count, and label position. **Enter** applies an atom edit and **Escape** cancels. For captions, **⌘/Ctrl-Enter** applies the edit and plain **Enter** adds a line.
- Open **Label typography** in the atom inspector to set the font, point size or typeface. The preview retains formula scripts and updates the space around the label.
- Enter **Boc**, **Ph**, **Bn**, **Me**, **Et**, **iPr**, **tBu**, **OMe**, **OEt**, **CO2H**, **CO2Me**, or **TMS** as a label to draw the corresponding one-ended group. Select the label and press **E** or **Expand** to show its atoms and bonds. New bonds between condensed labels and neighbouring atom labels get extra length where needed for legibility.
- Common terminal formulas also expand, including **CN**, **NC**, **NO₂**, **N₃**, **CHO**, **CONH₂**, **NHNH₂**, **CF₃**, **CO₂Et**, **SO₂Me** and **Cbz**. Type or paste the label at a free bond end. Right-click a terminal abbreviation and choose **Replace group…** to enter a different group or element. **Rename abbreviation…** changes the displayed name while retaining its chemistry.
- **NHCH3** and **NHMe** expand to an N-methylamino group. Use **R** for an unspecified substituent or **OR** for one attached through oxygen. Clean can lay out their bonds, and CDX/CDXML retain the generic group. Resolve it before exporting concrete chemistry as SMILES, MOL or SDF.
- To define an R-group, draw the query and at least two separate alternatives. Leave a free carbon at the end of each alternative attachment bond. Right-click the carbon that will become the query label and choose **Define R-group…**. For a query with several bonds, click those bonds in attachment order. Then click the ends of each alternative in the matching order. Press **Enter** when at least two alternatives are complete. Drag the frame with **Select** to move its alternatives and double-click the title to rename the group.
- Select a connected fragment, then right-click it and choose **Condense selection…** or press **Shift-E**. Type a name and review the preview. Right-click the abbreviation to rename or expand it. **E** also expands it and reconnects each attachment bond. Save a selected label in **Templates…** to reuse the fragment.
- Press **T** over an abbreviation or click it with **Text** to rename it in place. The name and typography edits keep the stored structure and attachment order. Press **Enter** or click away to apply. Use **E** to expand the fragment for atom and bond edits.
- Use **Colour** in the toolbar to pick a swatch or enter a custom colour. With a selection it colours the selected artwork in one undoable edit, including the bonds in a selected molecule. With an empty selection it sets the colour for new artwork.
- **M** or **Tools → Aromatic bonds** switches the selected molecules between bond lines and delocalised rings. With no selection it applies to the drawing. Each aromatic ring gets its own circle, including rings that share an edge. Crowded systems retain their bond lines.
- A ring circle in a ChemDraw file can accompany single or mixed aromatic bond orders. Molsketch flags this combination at import and carries the warning into chemical exports. Check the intended structure against the original drawing.
- Right-click a stereocentre or its wedge and choose **Stereo groups…**. **Shift-S** opens the same controls for selected centres. Choose Absolute, Relative, or Mixture. Enter an existing number to join its group, or leave the field blank to create a new group. Double-click a visible stereo label to edit its centre. **Label visibility** can show or hide the marker independently.
- Choose **Mark stereochemistry unknown** from a stereocentre's atom or wedge menu to replace its directional marks with one wavy bond. The edit preserves neighbouring stereochemical assignments and removes this centre from its stereo group.
- The **Templates…** picker includes 5α-androstane and both D-glucose anomers. For glucose, activate the template by its name to use its anomeric oxygen as the default attachment. Click an atom in the thumbnail to choose a different site.
- Use **+ / −**, the atom menu or **Atom properties** to change formal charge. The usual hydrogen count adjusts with the charge, so a carboxylic **OH** becomes **O⁻**. Enter a **Hydrogen count** in Atom properties to override it. **.** cycles radical types. Imported label styling is retained.
- Hover a bond and press **1–3** for its order, **W** for a wedge, or **H** for a hashed wedge. Add **Shift** to start the wedge at the other end.
- With the matching wedge brush active, click an existing wedge to reverse its narrow and wide ends.
- Right-click a stereocentre or its wedge and choose **Invert stereocentre**. **Shift-I** does the same at the pointer. Molsketch verifies the new configuration and the other stereocentres before applying the edit. An inverted hollow wedge uses a hashed wedge.
- Choose **Coordinate bond** from the **Bond** chevron and drag from donor to acceptor. Click an existing coordinate bond with that brush to reverse its direction. CDX, CDXML, V3000 MOL/SDF, and SMILES preserve the bond and its direction.
- Hover a bond and press **Enter** for a live preview of bond order, stroke, and double-bond placement. The numbered ends show where each wedge starts and the direction used for left and right. **Enter** applies the edit and **Escape** cancels.
- Right-click or press **Shift-F10** at crowded artwork to reach overlapping items. Point at a choice or focus it with the arrow keys to highlight it on the canvas, including the full stroke of a bond under a crossing. Choose the item to open its actions.
- Point at a double bond or select it and press **L**, **R**, or **C** to place its second stroke on the left or right of the bond direction, or centre both strokes.
- Increasing bond order uses up explicit hydrogens on the bonded atoms. A carbon that becomes planar loses its tetrahedral stereo marks, while wedges assigned to neighbouring centres stay in place.
- A covalent bond that takes a neutral nitrogen, oxygen or boron to its conventional ionic valence assigns the formal charge after hydrogen replacement. For example, adding a methyl group to pyridine nitrogen gives pyridinium.
- Open **Dimensions** in the bond inspector to set local line width, bold width, label margin, and stroke spacing. Enter spacing as points or as a percentage of the bond length, such as `2.5 pt` or `18%`. Clear a field to inherit its value.
- For a point gap, CDX and CDXML export a percentage calculated for the bond’s current length. ChemDraw can round the gap and applies a minimum based on line width. Its percentage follows any later length changes there. Molsketch restores the point setting on reopen. SVG keeps the exact spacing.
- CDX and CDXML use solid strokes for dashed double bonds to preserve order 2 in ChemDraw. Molsketch restores the dashes on reopen. Use SVG to transfer their exact appearance. [CDX second-stroke display](https://iupac.github.io/IUPAC-FAIRSpec/cdx_sdk/properties/Bond_Display2.htm)
- The bond inspector supports hollow wedges in either direction and crossed double bonds for unknown E/Z geometry. MOL and SDF retain the configuration of a hollow wedge as a solid wedge.
- Right-click an atom or bond and choose **Clean up molecule…** to compare **Before** and **After**. Use **Tools → Clean geometry…** for the selection or the whole drawing. **Enter** applies the preview and clicking the canvas cancels. Attached mechanism arrows follow their anchors. **L** applies cleanup directly when it is available.
- The chevron beside **Arrow** opens a pictured drawer of straight and curved styles. With Arrow focused, press **↓** to open the drawer, **↑ / ↓** to move between styles, **← / →** to switch groups, and **Enter** to choose. The Arrow button shows and reuses the last style. **A / Q** choose straight or curved, **Shift-A** chooses equilibrium, **Shift-Q** chooses a fishhook, and **Alt-A** chooses a headless wavy line. Choose **Bézier arrow** or hold **Alt** while drawing a curve to start with two adjustable control handles. **T** chooses Text.
- Drag the middle handle to bend or straighten an arrow. With **Arrow** active you can also grab the shaft of a straight or circular arrow directly. Hold **⌘** on Mac or **Ctrl** while dragging to place a shallow curve. The status line shows when snap is off. Release the pointer while still holding the key to keep the shallow bend.
- With **Arrow**, drag between the two molecules nearest the shaft to preview and link a reaction step. Clearly placed plus signs bring neighbouring molecules into the preview. You can start or finish inside a ring. The step joins an existing route when exactly one route shares a participant. Drag in blank space or hold **Alt** to draw freely.
- For an existing step, choose **Plus sign** and point between molecules. When the partner and arrow are clear, the preview centres the sign and highlights the step and any new reactant or product. Click to apply, or hold **Shift** to place a free sign.
- With **Select**, drag a free plus sign into the gap to use that same preview. Release to link it, hold **Shift** to bypass the link, or press **Esc** to cancel the move.
- Moving or editing a molecule adjusts the arrow at its end of the step and any linked plus signs between it and its neighbours. Linked conditions follow the arrow and move clear if a growing molecule would cover them. In a narrow gap the arrow shortens while keeping its head, shaft and label clearances visible. Select a straight reaction arrow and turn on **Follow molecules** to refit it and its conditions. Drag an end onto its current molecule to refit, or onto a different molecule to replace that participant. **Esc** cancels and **Alt** gives free placement. Dragging an end into blank space or moving the shaft switches to manual placement. The editor prompts you for more space when a linked item cannot fit.
- If erasing a bond splits a reaction molecule, each surviving fragment keeps the molecule’s reaction roles. Linked arrows can then follow the fragments independently.
- Click a linked arrow with **Text**, point at it and press **T**, or select it and click **Add condition…**. Choose **Above arrow** or **Below arrow** and press **Enter** to place and link the caption. **Shift-Enter** adds a line. The live preview moves long captions clear of neighbouring molecules, text and arrows. Press **T** over an existing condition to edit its text or switch sides. **Alt-click** with Text places a free caption.
- With **Select**, drag a free caption or a condition near either side of a straight reaction arrow. Release when the arrow highlights to link it there. Dropping a free caption directly on the shaft places it above. The editor places it clear of other conditions. Hold **Shift** to bypass linking while constraining the drag axis, or press **Esc** to cancel.
- Double-click a drawn reagent to select the whole molecule, then drag it near either side of a linked arrow. The preview places it clear of nearby artwork and shows the destination step. Right-click it and choose **Unlink reaction reagent** to keep the drawing in place and remove its reaction role.
- Right-click a linked arrow and choose **Select reaction step** or **Select reaction route**. Over the arrow, **Space** selects the step and **Shift+Space** selects the route. Drag any selected arrow or participant to move the selection, or **Option/Alt-drag** to duplicate it with its conditions and atom maps.
- Select a route and drag a frame corner to resize it. The captions on its straight reaction arrows stay upright and keep clearance from the shafts and adjacent rows. A turn or flip updates the corresponding above and below assignments.
- Choose a curved style and drag a mechanism arrow from its source to its target. The source highlights before you press, and teal markers show both contacts during the drag. An amber marker means the ends need more room. Hold **⌘/Ctrl** for free placement or **Shift** to constrain the drag axis. Attached ends follow their atoms or bonds and adjust as labels or bond widths change. With **Select** or **Arrow**, drag an existing endpoint to change its attachment. Endpoint drags keep the arc’s bend proportional to its span. The bend slider sets the starting curve for new arrows.
- With **Text**, click an atom to edit its label. Click text to edit a caption or blank space to add one. Use **Alt-click** to place a caption at an atom. With Select, double-click text or point at it and press **Enter**. New captions start at 13 pt. Use **Size** to change it. Select text to toggle bold, italics, subscript, or superscript. **Enter** inserts a line break and **⌘/Ctrl-Enter** applies. Clear an existing caption and apply to remove it. Click away to apply a valid change and return to Select, or press **Escape** to cancel.
- Point at an unlinked arrow or select a multistep route and press **Shift-R** to link clear roles and suggest atom pairs in one undo step. Ambiguous roles open for review. With a single arrow and manually selected molecules, **Shift-R** assigns those participants to the arrow.
- If several schemes share a molecule, select the intended route's arrow along with a new unlinked arrow before pressing **Shift-R**.
- Choose **Reaction steps…** with the Arrow tool or with a reaction arrow or route selected. Point at an unselected arrow and press **R** to open its step from the keyboard. **Suggest roles** or **G** uses the layout to suggest participants for unassigned steps. A route selection uses reaction arrows for the proposed steps and keeps mechanism arrows as drawing artwork. Use **←** and **→** to review steps, **Enter** to apply, and **Esc** to cancel.
- To change an existing scheme, select one of its arrows and choose **Reaction steps…**. Use **Add step** to click another arrow. Assign participants directly with **Reactants**, **Products**, **Above arrow**, and **Below arrow**. Use the role menu or **1–7** for all seven roles.
- Press **M** in the scheme editor to suggest atom maps for the current step, or **Shift-M** for all steps. For manual mapping, choose **7**, then click a reactant atom followed by its product partner. Repeat a pair to clear it. Manually pairing a symmetric atom can give the next **M** pass enough information to continue.
- Select a molecule or linked arrow and choose **Extend reaction…** or press **Alt/⌥–R**. Choose **Product** or **Precursor**. Press **Enter** to accept the suggested placement, or click to choose a position. **Shift** snaps the arrow angle. The preview marks overlaps. Hold **Alt** to place freely, or press **Esc** to cancel. Editing the copy retains mapped atoms whose elements and isotopes still agree.
- In the scheme editor, choose **Arrange reaction** or press **L** to preview the layout. Closed loops keep their circular layout, with separate forward and return arrows for two-state loops. Open routes, including branches that enter or leave a loop, run left to right. Conditions stay upright. If the arranged route overlaps neighbouring artwork, the preview shifts it into clear space. Press **F** to fit the preview, **L** again to restore the original positions, or apply the scheme to save roles and layout in one undo step.
- Drag an arrow by its shaft to move it with either **Select** or **Arrow**. Click an arrow to show its endpoint, centre and Bézier handles. Drag the centre handle to bend a straight arrow or flatten a curve. The bend eases toward straight as it crosses the line between the ends. Hold **⌘/Ctrl** while dragging the handle for a shallow bend. **Reverse arrow** changes direction along the same path and reverses roles and atom pairs in a single-arrow step. **Enter** edits heads, shafts and dimensions. Double-click a linked arrow to select its reaction step. Each edit takes one Undo.
- Select an equilibrium arrow and use **Balance** to make its shafts equal or favour either direction. Press **Enter** to set an exact ratio or shaft gap. Under **Curve controls**, choose **Bézier handles** and Apply to shape the curve with individual handles. Pairs open as grouped curves in ChemDraw, with linked reaction roles and atom maps. Molsketch restores the shared handles on reopen.
- The bend handle preserves the axis ratio and orientation of an imported elliptical arrow. CDX and CDXML retain the ellipse and shaft settings. Native ChemDraw can shift the shorter shaft of a circular or elliptical pair. SVG preserves the drawn spacing.
- Drag or nudge a linked arrow to carry its conditions with it. When reshaping the arrow, captions stay upright and retain their clearance. Hold **Alt** during a handle drag to keep the conditions in place. Shared conditions can be moved directly.
- **[ / ]** rotates by 15°. **F** away from an atom fits the drawing and **Shift-F** fits the selection. Use **⌘/Ctrl-+ / −** to zoom around the pointer while it is on the canvas.
- Select the atoms inside a connected repeat unit and press **Shift-P** or choose **Repeat unit…**. Set the shape, label, and connectivity, then apply the preview. Select the same atoms to edit an existing unit. Several bonds can leave through the same bracket. Leave clearance for both marks to cross the external bonds. CDX, CDXML, MOL, and SDF carry supported repeat units and their crossing bonds. MOL and SDF use V3000 when explicit head bonds or bond pairs are present, and use square marks in place of curly brackets. Editable SVG retains the drawing.
- **⌘/Ctrl-K** inserts SMILES or chemical text. **L** cleans complete molecules touched by the selection, or all molecules when nothing is selected. Molecules stay centred in place and condensed groups stay visible. The status line reports any molecules skipped because their chemistry could not be verified.
- **Shift-T** opens **Templates…**. Pick a template or press **Enter** when the search has one result. Point at an atom to preview a new bond, or at a compatible ring bond to fuse the rings. **Choose join site…** lets you pick the atom or ring bond on the template. An automatic attachment tries a nearby angle if the usual one overlaps. Drag from the destination atom to aim the new bond. Hold **⌘/Ctrl** to allow a deliberate overlap. Written hydrogen counts update in the preview. Use **[ / ]** to switch the fusion side. Click blank canvas for a separate fragment, or hold **Alt** for free placement and rotation. **Enter** commits the preview. Save selected artwork by name to reuse it.
- With a template active, **Share atom** joins matching terminal atoms at the same position. Point to the receiving atom to preview the join, click to place, or drag to aim the outgoing bond. The α-L-rhamnopyranose template starts in this mode at its anomeric oxygen. Place **Ouabagenin**, then click its leftmost hydroxyl with the sugar template to draw ouabain.
- The template library includes 2-deoxystreptamine and two α-D-amino sugar chairs. Place the chairs separately, then double-click a donor to select it and drag its anomeric hydroxyl onto a hydroxyl on the receiving ring. The preview shares one oxygen and removes its hydrogen as the glycosidic bond forms.
- **⌘/Ctrl-Shift-K** or **Commands…**: inspect the current drawing and selection, preview a JSON command plan, and apply it as one undoable edit. Plans reject intervening drawing/selection changes.
- Wheel: zoom around the pointer. **Space-drag** or middle-button drag: pan.
- **⌘/Ctrl-Z** undoes an edit and **⌘/Ctrl-Shift-Z** redoes it. **Escape** cancels a gesture. **Delete** removes the selection, or the item at the pointer when nothing is selected.
- **⌘/Ctrl-X** or **Edit → Cut selection** copies the selection as editable SVG and then removes it. **⌘/Ctrl-V** pastes it at the pointer. Undo restores a cut in one step.

A completed drawing gesture is one undo step. Edits autosave in browser storage; **File → Save editable drawing** creates a portable .molsketch file. Opening a drawing is undoable.

## Transfer

**Save SVG** exports the whole drawing. Use **Save selection as SVG** for selected artwork. The other export formats offer the same scope choices. SVG includes explicit styles and point dimensions. **Copy vector artwork** writes native SVG where the browser supports it and a self-contained SVG URL for draw.io and editable paste back into molsketch.

Choose **PDF**, then **Print / PDF** for the drawing or **Print selection / PDF** for selected artwork. **⌘/Ctrl-P** prints the selection or the whole drawing when nothing is selected. Choose **Save as PDF** in the browser’s print dialog.

In VectorCraft, use **Copy SVG** and paste for an editable group. In Inkscape for Mac, use **Save SVG**, then **File → Import** and choose **Include SVG image as editable object(s) in the current file**. You can also open the saved SVG as its own document.

In draw.io Desktop, use **Copy SVG**, then paste into the diagram. If draw.io disables Paste in a fresh window, use **Insert → Image**, paste in the URL field, and click **Apply**. You can also use **Insert → Image → Open** with the saved SVG. In Word for Mac, use **Insert → Pictures → Picture from File** with the saved SVG. Both apps store embedded, scalable graphics.

In WordCraft, choose **EMF** in the export menu, then **Save EMF** and **Insert → Pictures**. EMF stores vector strokes, fills and text. Keep the molsketch drawing or CDXML for chemical editing.

Delocalised ring artwork is retained in molsketch, SVG and EMF. CDX and CDXML carry editable circles for regular pyrrole rings at the reference scale and supported circles imported from ChemDraw. Other aromatic rings appear as editable bond lines in ChemDraw. Molsketch restores their circles on reopen. SMILES retains the molecular identity.

Groups and linked reaction steps persist in molsketch and editable SVG. CDX and CDXML encode them with native references on a single ChemDraw page. When ChemDraw drops off-axis molecules or distant captions from a step on save, Molsketch can recover the assignments from its saved tags. Caption recovery requires matching arrow and caption positions, and existing native assignments take precedence. If ChemDraw adds an originally unassigned molecule, Molsketch can recover the saved roles when the arrow and extra molecule match the recorded geometry and no atom map refers to the extra molecule. Making an assignment in ChemDraw without moving or mapping the added molecule can leave the original Molsketch assignment in effect on reopen. The editor and Commands panel can link several steps into one scheme and set atom maps. Manual pairs are stored with the general map and the manual-map field. [CDX atom mapping](https://iupac.github.io/IUPAC-FAIRSpec/cdx_sdk/properties/ReactionStep_Atom_Map.htm)

**Open** accepts CDX/CDXML, .molsketch, MOL/SDF, SMILES, and SVG saved by molsketch. Paste chemical text or CDXML, or drop files, to insert structures at the pointer. Reaction records open in separate rows. **Shift-drop**, or **Preview placement** in **Insert…**, lets you position the import before committing it with a click or **Enter**. Use **[ / ]** to rotate and **Esc** to cancel. For a single molecule, **Choose join site…** lets you pick an imported atom or ring bond, then click the destination in the drawing. With **Automatic site**, hold **Shift** to snap to a destination. **Alt** places freely. Brackets switch the fusion side. **Match drawing style** (**Shift-M**) matches the drawing’s bond dimensions and typography while preserving the source colours and relative text sizes. Saved SVG includes editable chemical data. Generic SVG without that data remains artwork and cannot be converted back into chemistry.

Press **Esc** to cancel a pending **Open**. If you resume editing while a file loads, your edit takes precedence.

Choose **Rectangle** or **Oval** under **Tools** and drag in the drawing colour. Hold **Shift** for a square or circle and **Option/Alt** to start from the centre. Press **Esc** to cancel a drag. With **Select**, drag the outline to move it or click it to show resize and rotation handles. Filled shapes can also be picked from their interior. CDX and CDXML exports use editable curves for free ovals near molecules so ChemDraw keeps the bond orders. Molsketch restores their shape on reopen.

Drops and pastes finish in the order you send them. An import waits for the current drag or edit, then uses the original placement. Press **Esc** on the idle canvas to cancel pending imports.

**Copy SMILES** (⌘/Ctrl-Shift-C) copies the selection's chemistry. Choose SVG, CDX, CDXML, MOL, SDF, or SMILES in the export menu. The ChemDraw codecs retain source data: untouched CDXML keeps its exact original text, while edits patch known properties and retain unrelated XML content. Cross-format conversions report unmapped data. Chemical export reports unsupported annotations and unexpanded abbreviations. See [the capability checklist](docs/roadmap.md) for remaining interoperability and fidelity gaps.

Select a linked arrow to copy its complete step as `reactants>agents>products`, including atom maps. An unselected drawing exports one line per linked step, and any standalone molecules get another line. Paste or open reaction SMILES to recreate editable molecules, arrows, separators, roles and pairs at the drawing’s bond length. For a route, paste the lines into **Insert structure…** (⌘/Ctrl-K), choose **Link matching reaction steps**, then preview or insert. Matching uses structure, stereochemistry and atom maps. Ambiguous matches stay separate. Use CDXML or editable SVG to retain the original layout, captions, shared intermediates and enhanced reaction stereochemistry. [Daylight reaction SMILES](https://www.daylight.com/dayhtml/doc/theory/theory.smiles.html#h3.5)

MOL and SDF retain absolute, relative and mixture stereo groups in V3000. **Copy SMILES** uses CXSMILES for structures with those groups. The Commands snapshot shows group membership. CDX and CDXML exchange atom-level stereo groups on tetrahedral centres with wedge or hash bonds. A native export reports groups divided by separate fragments or abbreviations. The canvas and vector exports show compact stereo labels beside their atoms. ChemDraw imports respect the source visibility setting.

**Copy SMILES** also reads configurations stored as bond ordering in CDX or CDXML. The canvas and SVG keep the imported strokes, while MOL and SDF add explicit stereobonds in the exported file. ChemDraw 18 can clear these assignments after editing and re-saving a native file. [ChemDraw tetrahedral geometry](https://chemapps.stolaf.edu/iupac/cdx/sdk/properties/Atom_Geometry.htm)

In File, enable **Add stereobonds for ChemDraw** to make these assignments editable in CDX and CDXML. The option draws wedges or hashes on the exported copy. The canvas and SVG keep their original appearance.

SDF export keeps the ions or fragments of each imported record together with its title and data fields. Joining two records by a bond combines their fields. The first record supplies the title and any conflicting values, and the export reports the merge.

When an export combines V2000 records into one table, molsketch can promote their assigned centres to V3000 stereo groups. Absolute centres stay absolute, and each legacy mixture keeps its own correlated group. Separate SDF records keep their individual chiral flags. [RDKit chiral flag conversion](https://rdkit.org/docs/cppapi/MolFileStereochem_8h_source.html)

Copying or saving SMILES uses CXSMILES when the source contains an assigned V2000 mixture. The group preserves the relationship between its centres, including when copying just one mixture from a larger drawing.

Copy/paste and insertion retain ChemDraw source fragments, including hidden abbreviation graphs, known reaction references, and enhanced-stereo groups. Copies receive independent object, font, colour, and stereo-group identifiers. Selecting part of a drawing retains its owned source content and excludes incomplete reaction steps. An empty canvas adopts the style of an incoming styled drawing. When combining differently styled drawings, editable exports retain the incoming stroke settings, colours and text styles. Structures generated from SMILES use the current default bond length and inherit later changes to the drawing’s stroke and label settings.

New drawings and selection exports are placed inside the ChemDraw page, with a 36pt margin. Imported document layouts remain unchanged. This prevents page-edge clipping and isotope-label wrapping observed in native ChemDraw exports.

Circular arrows retain native ChemDraw arrow settings in CDX. ChemDraw 18 uses a different head profile and endpoint convention for Bézier arrows; CDX export reports that difference. SVG uses the editor's shared renderer for exact artwork.

The canvas and SVG export use the same renderer. New drawings use the supplied reference document's measured style: 14.3984pt bonds, 10pt Helvetica labels, 0.9071pt lines, 2pt bold width, 1.6016pt margins and 18% multiple-bond spacing. Imported documents retain their own dimensions. ChemDraw's bundled settings and templates do not define the target aesthetics. Helvetica and Arial advances, ink bounds, kerning, and script positions are shared by browser and headless rendering. RDKit runs locally as WebAssembly for chemistry and geometry cleanup; no helper or remote service is involved.

Open **Drawing style…** (**Shift-M**) to preview and apply the drawing's stroke widths, label margin, hash spacing, multiple-bond spacing and default length for new bonds. Enter spacing as `2.5 pt` or `18%`. Clear a field to restore the reference value. Bond-level settings take precedence.

CDX, CDXML, MOL and SDF retain supported abbreviation labels, the full molecular graph and its occupied attachments. MOL and SDF recognise ordinary V2000 and V3000 SUP groups. Keep the molsketch drawing or editable SVG to reuse vacant attachment positions. SMILES exports the expanded chemistry. Labels without a chemical graph, such as R1, produce an explicit error during chemical export. Changing an imported nickname to an element replaces its old hidden graph. Explicit hydrogen counts are encoded in both MOL versions. Hydrogen display settings remain drawing properties in CDX/CDXML.

## Code

- model: immutable molecular and selection operations.
- atoms: periodic table, compact atom definitions, and property edits that invalidate derived label data.
- construction: shared chain/ring geometry, explicit attachments, and graph construction for gestures and agent commands.
- history: undo/redo transactions.
- editor: gesture previews and transitions.
- selection/arrange: region picking, rigid fragment layout, duplication, and drawing transforms.
- drawing: shared vector geometry and chemical typography.
- arrows/curves: arrow contours, arc and Bézier geometry, bounds, and picking.
- typography/font-data: measured text layout and portable glyph metrics.
- chemistry: local RDKit lifecycle, molecular validation, and coordinate generation.
- formats: file codecs, separated from the browser.
- transfer: browser clipboard and download operations.
- agent: versioned atomic command plans and inspection shared by Node and the browser.
- agent-panel/agent-cli: visible co-drawing controls and headless file/render entry point.
- core: browser state, controls, and event wiring.

The repository-local [molsketch drawing skill](.agents/skills/molsketch-drawing/SKILL.md) covers headless and live-browser drawing. Compile once with `npx shadow-cljs compile agent`, then run `node target/agent.js --help` for inspection, command execution, rendering, and multi-format export. The same operations run in the browser's Commands panel; no application globals or installed product helper are needed. Its executable example and command reference live with the skill.

## Structure specimen

Run `node scripts/draw-specimen.mjs` after compiling the agent to generate an editable drawing and a matching SVG in `target/specimen`. The builder checks all molecular identities and confirms that both files reopen with the same artwork, captions, and groups.

## Reference regression checks

The permanent [drawing corpus](test/fixtures/README.md) runs in ordinary tests and CI. It includes chemical, style and geometry examples with expected SVG snapshots, plus independent synthetic ChemDraw targets. Changed artwork fails the test; actual renders and a comparison gallery are written to target/visual-regressions. Run **npm run visual:render** to rebuild the gallery without changing baselines.

Keep the private reference outside the repository and work on a duplicate. After compiling the tests, run them with a local CDX fixture:

~~~sh
npm test
MOLSKETCH_REFERENCE_CDX=/absolute/path/to/reference-copy.cdx node target/tests.js
~~~

The additional checks exercise the full object tree, drawing settings, visible structure counts, edited coordinates, SVG generation, and all visible atom-label bounds. The fixture is optional in ordinary CI.

Set MOLSKETCH_REFERENCE_SVG to a native ChemDraw SVG export of the same duplicate to compare its eight straight arrowhead contours numerically.

The optional scripts/build-font-metrics.py regenerates numeric metrics from installed macOS Helvetica and Arial fonts using fontTools. Normal builds use the checked-in metrics and need neither fontTools nor font files. Font outlines are not embedded.

## License

Copyright © 2015-2026 S. Hessam M. Mehr. MIT License.
