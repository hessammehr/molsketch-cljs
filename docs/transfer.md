# File and clipboard reference

## Save, copy and print

**Save SVG** exports the whole drawing. Use **Save selection as SVG** for selected artwork. The other export formats offer the same scope choices. SVG includes explicit styles and point dimensions. **Copy vector artwork** offers native SVG where the browser supports it, an embedded SVG in HTML for PowerPoint, and a self-contained SVG URL for draw.io and editable paste back into molsketch. If only the link can be copied, the status bar points to the SVG save command for the same scope.

Downloads keep the name of the opened file with the new format’s extension. **Save selection** adds “selection” to the name. The browser’s autosave keeps the opened name when you reload.

Hover over a **Copy** or **Save** heading, or tap it on a touch screen. A short pane brings the first formats into view beneath their heading. Scroll for the remaining formats.

With **File** focused, press **↓** to open it. Use **↑ / ↓** to move between commands and **Home / End** to jump to the first or last. Press **→** or **Enter** to enter **Copy**, **Save**, or their selection submenus. **←** or **Esc** returns to the heading.

When an open, import, save or copy has notices, the status bar points to **File → Transfer details…**. During import, review the notices before placing the preview. The preview holds its position while you read. **Esc** or a click on the canvas closes the details and leaves placement pending. After placement, the details describe the completed transfer until the next transfer or drawing.

The **ChemDraw** copy command and **CDX** and **CDXML** saves show **Artwork as frames** when the drawing or selection includes embedded graphics or formulas. Choose SVG at the same scope to keep the complete artwork.

When saving CDX from a CDXML source, transfer details name the unmapped fields and elements in the exported artwork. The selection matters. Fields attached to excluded artwork stay outside the selection’s notice.

Drag the **SVG** row under **Save** or **Save selection** to an editor that accepts SVG drag data. A drop back into Molsketch keeps the chemistry editable. Click the same row to download the SVG for desktop file import. If embedded artwork needs preparation, the status line tells you when the SVG is ready to drag. [Browser drag data](https://html.spec.whatwg.org/multipage/dnd.html)

Shift-click individual bonds to transfer just those strokes and their endpoints. The transform frame keeps those strokes highlighted. A marquee around atoms includes the bonds between the enclosed atoms.

Copying or saving a selection from a ChemDraw drawing keeps metadata attached to the selected artwork. Source-document and page names, author fields and comments are carried by the whole drawing. [ChemDraw document properties](https://iupac.github.io/IUPAC-FAIRSpec/cdx_sdk/Document.htm)

Choose **PDF**, then **Print / PDF** for the drawing or **Print selection / PDF** for selected artwork. **⌘/Ctrl-P** prints the selection or the whole drawing when nothing is selected. Choose **Save as PDF** in the browser’s print dialog.

## Place artwork in other apps

In VectorCraft, use **Copy vector artwork** and paste for an editable group. In Inkscape for Mac, use **Save SVG**, then **File → Import** and choose **Include SVG image as editable object(s) in the current file**. You can also open the saved SVG as its own document.

Embedded SVG text uses Arial or the system sans-serif fallback where the artwork leaves the font unspecified. The same defaults apply on the canvas and in SVG, draw.io, and EMF transfers.

For a clipboard transfer to draw.io Desktop, choose **Copy → Vector artwork**. In draw.io, open **Arrange → Insert → Image…**, paste into the URL field and click **Apply**. The diagram stores an embedded SVG image. Use **Copy selection** for selected artwork. Where draw.io enables **Edit → Paste** for clipboard diagrams, **Copy → draw.io** supplies diagram cells. You can also save and open a `.drawio` file.

Back in Molsketch, open the `.drawio` file or paste its copied cells to recover visible editable chemistry and embedded artwork. Image cells with embedded PNG, JPEG, GIF or WebP data can be selected and resized individually. Their placement and order relative to the chemistry carry over. Show hidden layers or expand collapsed groups in draw.io to bring their contents over. Fully transparent images stay hidden on import, and separately visible labels can still appear as artwork. Cell positions, proportional resizing, and rotation carry over. Atom labels stay upright. If a cell has been stretched or mirrored, Molsketch keeps the editable chemistry proportional and preserves its handedness. The import message reports these adjustments and any omitted diagram items.

Partially transparent chemistry cells keep their opacity as editable groups. Right-click a bond and choose **Select this bond** to work inside a group. **Ungroup and remove fade** restores full opacity. Save SVG to keep the fade in vector artwork. CDX and CDXML keep the editable chemistry at full opacity and show an export notice.

Direct import also keeps rectangles, ellipses, simple single-line labels, and supported free connectors as vector artwork in their original stacking order. For automatically routed connectors, formatted labels, and custom shapes, export an SVG with the diagram included. [Draw.io style reference](https://www.drawio.com/docs/reference/diagram-generation/style-reference/)

An SVG exported from draw.io with **Include a copy of my diagram** also reopens as editable chemistry. Molsketch recovers the visible image cells at the authored diagram scale and keeps surrounding shapes and connectors in the order they were painted. Plain raster cells in the recovered figure can be moved and resized individually, including copies that share the same image. Raster cells with clipping or opacity keep those effects as SVG artwork. An all-pages SVG imports the exported pages side by side, including pages with only vector artwork. You can edit exposed chemistry through a backdrop and change the layer of imported artwork. Draw.io labels that use an image fallback keep that image. [draw.io SVG export](https://www.drawio.com/docs/manual/export/export-to-svg/)

For a file-free transfer to Word for Mac, paste **Vector artwork** onto a PowerPoint slide, copy the selected graphic from that slide, then paste into Word. Word stores an embedded SVG. Direct paste from the browser creates a linked-picture field in Word. You can also use **Insert → Pictures → Picture from File** with the saved SVG.

In PowerPoint for Mac, use **File → Copy → Vector artwork** or **File → Copy selection → Vector artwork**. Wait for **SVG artwork copied**, then paste onto a slide with **⌘V**. PowerPoint keeps the SVG in the saved presentation.

DeckCraft accepts **Copy → Picture** and **Copy selection → Picture** as transparent PNGs. Place the saved SVG with **Insert → Picture from File** for a vector graphic.

WordCraft pastes the browser’s SVG URL as text. For vector transfer, choose **File → Save → EMF**, then **Insert → Pictures** in WordCraft. EMF stores vector strokes, fills and text alongside embedded images. Keep the molsketch drawing or CDXML for chemical editing.

## EMF graphics

EMF exports opaque SVG gradients and hard transparency stops as vector colour bands. Opaque patterns also stay vector. Gradual fades and translucent patterned fills or strokes use transparent images for the affected paint. Surrounding bonds, labels and opaque artwork stay vector. Save SVG to retain the original gradients and patterns. [EMF alpha blending](https://learn.microsoft.com/en-us/openspecs/windows_protocols/ms-emf/34e07d4f-aee6-4b63-a4bb-96996ad47669)

EMF keeps fully open or closed SVG mask regions as vector cutouts, including masks made from letters in supported fonts, hard gradient stops and repeated patterns. Soft masks use a transparent image for the masked area. Save SVG to keep the editable mask and its paint.

EMF keeps SVG arrowheads and other vertex markers on paths, lines and polygons as vectors. It preserves solid colours borrowed from the line or fill. Save SVG to retain markers that borrow a gradient or pattern.

EMF preserves bevels and fractional miter limits on embedded SVG strokes. Clipped or custom-miter strokes use filled vector outlines. Save SVG to retain the editable stroke settings.

EMF keeps SVG chart labels as text with centred, top-edge and bottom-edge baselines, including rotated labels. Other text positioning settings may require SVG. [SVG text baselines](https://www.w3.org/TR/SVG2/text.html#DominantBaselineProperty)

EMF carries supported SVG drop shadows as transparent image layers beneath the source artwork. Use SVG in Inkscape for the shadow and its editable filter settings.

EMF carries a standalone SVG Gaussian blur as a transparent image patch, including directional blurs and blurs of the source alpha. Surrounding artwork stays vector. Save SVG to keep the source geometry and filter settings. EMF reports unsupported filter chains, custom primitive regions and edge modes. [SVG Gaussian blur](https://www.w3.org/TR/filter-effects-1/#feGaussianBlurElement)

Editable SVG retains colour matrices and per-channel colour or opacity adjustments, including translucent artwork saved by VectorCraft. EMF keeps simple sRGB colour adjustments as vectors when they can be applied directly to the source paints. Other single-stage colour transfers use transparent image patches. Save SVG to retain the filter settings and source curves. VectorCraft 0.24.1 preserves the appearance of the tested scaled panel but rasterizes its filtered portion when it saves the combined SVG. [SVG colour matrices](https://www.w3.org/TR/filter-effects-1/#feColorMatrixElement) · [SVG component transfer](https://www.w3.org/TR/filter-effects-1/#feComponentTransferElement)

Delocalised ring artwork is retained in molsketch, SVG and EMF. CDX and CDXML carry editable circles for regular pyrrole rings at the reference scale, compatible larger six-membered circles, and supported circles imported from ChemDraw. Other aromatic rings appear as editable bond lines in ChemDraw. Molsketch restores their circles on reopen. SMILES retains the molecular identity.

ChemDraw object tags with string, integer or decimal values retain their values and tracking flags through CDX and CDXML. Copying artwork places the tags with the copy. Page-positioned tags keep their page coordinates when their atom moves, and relative tags follow their atom. When you split a molecule, plain data tags on the connection table stay with the piece that retains the original ChemDraw fragment ID. [ChemDraw object tags](https://iupac.github.io/IUPAC-FAIRSpec/cdx_sdk/ObjectTag.htm)

Groups and linked reaction steps persist in molsketch and editable SVG. CDX and CDXML encode them with native references on a single ChemDraw page. When ChemDraw drops off-axis molecules, molecular reagents or distant captions from a step on save, Molsketch can recover the assignments from its saved tags. Caption recovery requires matching arrow and caption positions. Molecular reagent recovery also checks the saved connectivity and step participants. Existing native condition assignments take precedence. If ChemDraw adds an originally unassigned molecule, Molsketch can recover the saved roles when the arrow and extra molecule match the recorded geometry and no atom map refers to the extra molecule. Making an assignment in ChemDraw without moving or mapping the added molecule can leave the original Molsketch assignment in effect on reopen. The editor and Commands panel can link several steps into one scheme and set atom maps. Manual pairs are stored with the general map and the manual-map field. [CDX atom mapping](https://iupac.github.io/IUPAC-FAIRSpec/cdx_sdk/properties/ReactionStep_Atom_Map.htm)

## Open, paste and place

Select an atom, bond, or molecule and open **Options → Molecular properties…**. Choose **Add live caption** to place the formula, exact mass and molecular weight in nearby clear space. The dropdown lets you place a single field. Whole-molecule captions recalculate as you add or erase branches and include the surviving fragments after a split. Analysis attached to specific atoms or bonds keeps its original scope. Imported analysis fields outside the three supported fields and partially specified bases retain their saved values. Move or copy the complete analysed structure to carry its caption. Page-fixed captions keep their position when the molecule moves. Drag a caption itself to adjust its placement. Editing the caption text directly preserves your wording in Molsketch. CDX and CDXML retain the native analysis links for recalculation in ChemDraw. [Chemical property records](https://iupac.github.io/IUPAC-FAIRSpec/cdx_sdk/ChemicalProperty.htm)

**File → Open drawing…** replaces the current drawing. It accepts CDX/CDXML, .molsketch, MOL/SDF, RXN, SMILES, and SVG. Paste chemical text or CDXML, or drop files, to insert drawings at the pointer. Reaction records open in separate rows. Use **File → Paste and place…** (⌘/Ctrl-Shift-V), **Shift-drop**, or **Preview placement** in **Insert…** to position artwork before committing with a click or **Enter**. Hold **Shift** over an atom or bond to preview joining a single molecule. Use **[ / ]** to rotate and **Esc** to cancel.

Paste again without moving the pointer to place a copy in clear space near the previous one. With the pointer outside the canvas, Paste looks for clear space near the centre of the view. Each paste takes one Undo step.

Open or drop a Ketcher `.ket` file to bring in editable molecules, captions, plus signs, rectangles, ovals and lines. Standard, dashed, failed, retrosynthetic, two-ended, balanced equilibrium and elliptical arrows use Molsketch's drawing styles. Elliptical arrows keep their endpoints, height and bend direction. Captions keep their measured widths when Ketcher saved them, with the same proportions between styled runs. A caption that touches an atom label can move slightly to clear it.

Ketcher element lists, common generic atoms, alternative bond orders and ring or chain bond constraints stay editable and can be used in Find Structure. Molsketch reports unsupported content, including structural groups, multi-tail and unbalanced equilibrium arrows, custom SMARTS queries and exact ring-bond counts of four or higher. Save the converted drawing as Molsketch or editable SVG. [Ketcher file schema](https://github.com/epam/ketcher/blob/master/packages/ketcher-core/src/domain/serializers/ket/schema.json)

When the browser exposes several clipboard items, **Paste and place…** keeps them together in one placement. Typed CDX and CDXML take precedence over image previews of the same item. If the browser only exposes clipboard text, **Paste and place…** can still read copied SVG links and chemical text. When neither is accessible, Molsketch prompts for the regular paste shortcut.

Select an atom or bond and choose **Options → SDF data…** to give its record a title or edit its data fields. The command appears when the selection identifies one record. A counterion opens the same imported record as the rest of the salt. The drawing highlights that record while the editor is open. **Apply** saves the edits as one Undo step. Keep the data in SDF, an editable drawing, or editable SVG.

Plain MOL and SDF text data groups appear as captions. Edit them with **Text** or move them with **Select**. A caption positioned relative to an atom follows that atom as it moves. Drag the caption to adjust its offset. MOL, SDF and editable SVG retain the association when the labelled atoms are copied. ChemDraw displays the captions, and Molsketch restores their tagged assignments when reopening CDX or CDXML, including complete copies pasted and moved together in ChemDraw.

**Shift-drop** a single molecule onto an atom or bond to preview attachment or fusion immediately. Release **Shift**, then click the highlighted site or press **Enter**. Hold **Alt** for free placement. **Choose join site…** picks the imported atom or ring edge, and **[ / ]** switch the fusion side. When you start a preview in blank space, hold **Shift** to snap. During placement, click **Match style** or press **Shift-M** to match the drawing’s bond dimensions and typography. Arrowheads scale with their shafts, and caption spacing and wrap width scale with the type. Source colours carry through. Toggle again to restore the source style.

**Shift-drop** a molecule or salt above or below a linked arrow to preview it as a reagent. Move the pointer to switch sides or steps. Click or press **Enter** to place and link the drop in one edit, or hold **Alt** to place it freely. To move several reagents already on the same side of an arrow, select them together and drag to the new side or step.

## Embedded graphics and formulas

Use **File → Import into drawing…** to preview placing files into the current drawing. Click the canvas to place at the pointer, or press **Enter** to place the visible preview. On touch, **Place** accepts the preview at its current position. Use **Cancel** or **Esc** to discard it.

Large imports zoom the view out so you can see where they will land. The artwork keeps its size. Use **Fit import preview** or **Shift-F** to bring the preview back into view. Choosing another drawing tool cancels the preview, including when you choose a bond or ring with a number key. The editor restores the earlier view after automatic framing and keeps any pan or zoom you make yourself.

PNG, JPEG, GIF and WebP also work as embedded images. Drop a file or paste an image from the clipboard onto the canvas to place it at the pointer. This also accepts image data URLs, including inside copied HTML. A drag carrying SVG markup places vector artwork. Use **File → Paste and place…** to preview placement. When the same clipboard item carries a readable SVG and a bitmap preview, Molsketch uses the SVG. Select an image to move it or use the handles to resize and rotate it. With **Lasso**, start in transparent SVG space and draw around the visible marks to select the diagram. Images save with the drawing.

Press **Enter** over an embedded graphic or right-click and choose **Size artwork…** to set its width and height in points. The lock keeps the current proportions. The preview keeps the centre and rotation fixed. Press **Enter** to apply or **Esc** to cancel.

Open, import or drop a PDF to place its pages side by side as SVG artwork at their physical sizes. When the clipboard offers a PDF and a bitmap preview, paste uses the PDF and can fall back to the preview. PDF paths stay vector in SVG exports, and text uses available fonts. PDF links, annotations and hidden text are omitted. The headless agent accepts PDF through `--input`.

Choose **Math formula** from the **Text** chevron or press **Alt-T**, click the canvas, and enter LaTeX. The formula previews as you type. **Formula settings** opens the size field at the existing toolbar. Press **Enter** to apply or click another item to apply and select it. You can keep drawing while the formula finishes typesetting. Double-click an existing formula to edit it. Editable drawings and Molsketch SVGs retain the LaTeX source. SVG and PDF keep the typeset glyph outlines.

Molsketch SVGs reopen with editable chemistry. Plain SVGs open as movable, resizable artwork. Import resolves supported presentation styles from embedded stylesheets, including element, class and ID selectors with descendant and child relationships. Conditional rules and external stylesheets are omitted and reported. SVG and PDF retain embedded images, vector paths and text. SVG downloads and clipboard artwork encode WebP as PNG for compatibility. The editable drawing keeps the original image. EMF carries vector artwork, clipping, text, formula outlines and embedded bitmaps into WordCraft. Partly clipped labels in supported faces use open Liberation glyph outlines, and EMF reports when an outline is unavailable. Animated images use a still frame. Open SVG in Inkscape to preserve gradient fades. CDX and CDXML show dashed frames in place of embedded artwork and report the substitution.

Press **Esc** to cancel a pending **Open drawing…**. If you resume editing while a file loads, your edit takes precedence.

Choose **Rectangle** or **Oval** in the **Shapes and brackets** drawer and drag in the drawing colour. The toolbar button remembers the chosen shape. Hold **Shift** for a square or circle and **Option/Alt** to start from the centre. Press **Esc** to cancel a drag. With **Select**, drag the outline to move it or click it to show resize and rotation handles. Drag a side handle to change just the width or height. Drag a corner to resize along both axes. The opposite side or corner stays fixed. Hold **Shift** to keep proportions or **Option/Alt** to resize from the centre. Filled shapes can also be picked from their interior. CDX and CDXML exports use editable curves for free ovals near molecules so ChemDraw keeps the bond orders. Molsketch restores their shape on reopen.

Drag the dot inside a selected rectangle to round its corners. Hold **Shift** to snap the radius to whole points, or drag the dot back toward the corner to square it.

Drops and pastes finish in the order you send them. An import waits for the current drag or edit, then uses the original placement. Switching drawings cancels pending reads. Press **Esc** on the idle canvas to cancel pending imports.

## Transfer chemistry and reactions

**Copy SMILES** (⌘/Ctrl-Shift-C) copies the selection's chemistry. Choose SVG, CDX, CDXML, MOL, SDF, RXN, or SMILES in the export menu. Untouched CDXML keeps its exact original text. Edits patch known properties and retain unrelated XML content. Cross-format conversions report unmapped data. Chemical export reports unsupported annotations and unexpanded abbreviations. See [the capability checklist](roadmap.md) for remaining interoperability and fidelity gaps. CDX and CDXML transfers can also recover saved reaction steps after a ChemDraw re-save when the associated artwork and connectivity still match.

Imported shaded and hatched ChemDraw curves are editable shapes. Drag them by the fill and right-click for outline and fill options. CDX and CDXML save the native fill settings. Vector export uses a tint or diagonal hatch and reports the approximation.

New MOL, SDF and RXN output writes verified aromatic systems as alternating bonds. Aromatic query bonds keep their query representation. If the alternating orders cannot be verified, the export retains the original orders and reports them. Save editable SVG for the exact aromatic drawing style. [CTfile bond types](https://mdli.com/downloads/literature/ctfile.pdf#page=15)

Use **File → Copy → ChemDraw** to copy the whole drawing as editable CDXML, or choose **Copy selection → ChemDraw** for selected artwork. The shortcut ⌘/Ctrl-Alt-C uses the selection when present. In ChemDraw 18 choose **Edit → Paste Special → MOL/CDXML Text**. Versions with separate paste commands call it **CDXML Text**. To go back, choose **Edit → Copy As → CDXML Text** in ChemDraw and paste onto the Molsketch canvas. The clipboard copy draws wedges or hashes for stereocentres stored only as bond ordering.

For repeated saves in ChemDraw 18, use CDX to keep palette values exact. Reopening a CDXML document that ChemDraw has saved can lower a colour channel by one 8-bit level.

Select a linked arrow to copy its complete step as `reactants>agents>products`, including atom maps. An unselected drawing exports one line per linked step, and any standalone molecules get another line. Paste or open reaction SMILES to recreate editable molecules, arrows, separators, roles and pairs at the drawing’s bond length. Absolute, relative and mixture tetrahedral groups use a reaction CXSMILES suffix. Use editable SVG for other reaction annotations, the original layout and captions. [Daylight reaction SMILES](https://www.daylight.com/dayhtml/doc/theory/theory.smiles.html#h3.5) · [CXSMILES stereo groups](https://docs.chemaxon.com/latest/formats_chemaxon-extended-smiles-and-smarts-cxsmiles-and-cxsmarts.html#enhanced-stereochemical-representation)

Reaction CXSMILES also keeps explicitly grouped fragments, such as a salt and its counterion, in one participant. Double-click any member to select the participant, or drag an isolated ion to move it. For an intermediate shared by two steps, arrows set to **Follow molecules** track the group along with their conditions and neighbouring plus signs. CXSMILES and RXN reopen reagents above the arrow. [CXSMILES fragment grouping](https://docs.chemaxon.com/latest/formats_chemaxon-extended-smiles-and-smarts-cxsmiles-and-cxsmarts.html#fragment-grouping)

For a route, paste the lines into **Insert structure…** (⌘/Ctrl-K), choose **Link matching reaction steps**, then preview or insert. Matching uses structure, stereochemistry and atom maps. Ambiguous matches and participants whose stereo group extends to another molecule stay separate. Save the whole route as CDXML or editable SVG to keep shared intermediates.

ChemDraw can treat a grouped route as one participant when it re-saves the file. Molsketch can recover the original roles when the saved geometry and connectivity still match and consecutive shafts show the group was collapsed.

For a step in a longer route, select its arrow and choose **File → Save selection → RXN**. RXN exchanges a single step’s reactants, products, molecular reagents, stereochemistry, relative geometry within each participant, and atom maps. Import sets a common bond scale and recreates the arrow and separators. Use CDXML or editable SVG to keep captions, arrow styles, and the entire route layout. [CTfile Formats](https://www.wincept.eu/toxlab/pdf/ctfile.pdf)

MOL and SDF retain absolute, relative and mixture stereo groups in V3000. **Copy SMILES** uses CXSMILES for structures with those groups. The Commands snapshot shows group membership. CDX and CDXML exchange atom-level stereo groups on tetrahedral centres with wedge or hash bonds. A native export reports groups divided by separate fragments or abbreviations. ChemDraw 18 can drop group numbers above 127 when opening and re-saving CDX. Save CDXML to carry those numbers into ChemDraw 18. The canvas and vector exports show compact stereo labels beside their atoms. ChemDraw imports respect the source visibility setting.

**Copy SMILES** also reads configurations stored as bond ordering in CDX or CDXML. The canvas and SVG keep the imported strokes, while MOL and SDF add explicit stereobonds in the exported file. ChemDraw 18 can clear these assignments after editing and re-saving a native file. [ChemDraw tetrahedral geometry](https://chemapps.stolaf.edu/iupac/cdx/sdk/properties/Atom_Geometry.htm)

In **File → ChemDraw save options**, enable **Add stereobonds for ChemDraw** to make these assignments editable in CDX and CDXML. The option draws wedges or hashes on the exported copy. The canvas and SVG keep their original appearance.

In **File → ChemDraw save options**, enable **Keep circles in ChemDraw saves** to carry circular aromatic artwork into CDX and CDXML. The save groups the circles and replacement strokes with their molecule and retains the underlying bond orders. Molsketch restores editable circles and their original colours when the group stays intact through ChemDraw’s palette conversion. Edited artwork reopens as individual curves and bonds. Ordinary saves and **Copy → ChemDraw** use editable bond lines when the ring’s circle geometry falls outside the compatible range. The agent CLI accepts `--chemdraw-circles` on CDX and CDXML writes.

SDF export keeps the ions or fragments of each imported record together with its title and data fields. Joining two records by a bond combines their fields. The first record supplies the title and any conflicting values, and the export reports the merge.

When an export combines V2000 records into one table, molsketch can promote their assigned centres to V3000 stereo groups. Absolute centres stay absolute, and each legacy mixture keeps its own correlated group. Separate SDF records keep their individual chiral flags. [RDKit chiral flag conversion](https://rdkit.org/docs/cppapi/MolFileStereochem_8h_source.html)

Copying or saving SMILES uses CXSMILES when the source contains an assigned V2000 mixture. The group preserves the relationship between its centres, including when copying just one mixture from a larger drawing.

Copy/paste and insertion retain ChemDraw source fragments, including hidden abbreviation graphs, known reaction references, and enhanced-stereo groups. Copies receive independent object, font, colour, and stereo-group identifiers. A copied selection keeps its owned source content and complete reaction steps, with the captions, reagents and separators you selected. An empty canvas adopts the style of an incoming styled drawing. When combining differently styled drawings, editable exports retain the incoming stroke settings, colours and text styles. Structures generated from SMILES use the current default bond length and inherit later changes to the drawing’s stroke and label settings.

CDX and CDXML save common Unicode subscripts and superscripts in new or edited captions as editable ChemDraw text formatting and preserve the mathematical minus sign. Editable SVG keeps the original characters.

For new or edited compact coordinate bonds, CDX and CDXML use the fitted shaft width and keep the authored setting for reopening in Molsketch. ChemDraw applies its own label clearance and can draw a shorter arrow. Use editable SVG for the exact artwork.

New drawings and selection exports are placed inside the ChemDraw page with a 36 pt margin. Oversized exports use one continuous canvas sized around the artwork at its authored scale. Imported ChemDraw documents keep their page settings for edits within the existing area. When the file has one drawing space, edits beyond the right or bottom edge extend the sheet grid or poster. Edits past the left or top edge shift the export as a unit. Page grids insert whole sheets on those sides, and posters use the space needed for the new margin. Editable SVG keeps the canvas coordinates. [ChemDraw page format](https://iupac.github.io/IUPAC-FAIRSpec/cdx_sdk/Page.htm)

Circular arrows retain native ChemDraw arrow settings in CDX. ChemDraw 18 uses a different head profile and endpoint convention for Bézier arrows; CDX export reports that difference. SVG uses the editor's shared renderer for exact artwork.

The canvas and SVG export use the same renderer. New drawings use the supplied reference document's measured style: 14.3984pt bonds, 10pt Helvetica labels, 0.9071pt lines, 2pt bold width, 1.6016pt margins and 18% multiple-bond spacing. Imported documents retain their own dimensions. ChemDraw's bundled settings and templates do not define the target aesthetics. Helvetica and Arial advances, ink bounds, kerning, and script positions are shared by browser and headless rendering. RDKit runs locally as WebAssembly for chemistry and geometry cleanup; no helper or remote service is involved.

Open **Drawing style…** (**Shift-M**) to preview and apply the drawing's stroke widths, label margin, hash spacing, multiple-bond spacing and default length for new bonds. Enter spacing as `2.5 pt` or `18%`. Clear a field to restore the reference value. Bond-level settings take precedence.

Select several bonds and press **Enter** to edit their dimensions together. For a molecule or an area selection, click the bond count in the floating selection toolbar. Edit the fields you want to match, or choose **Use drawing defaults** to clear their dimension overrides.

CDX, CDXML, MOL and SDF retain supported abbreviation labels, the full molecular graph and its occupied attachments. MOL and SDF recognise ordinary V2000 and V3000 SUP groups. Keep the molsketch drawing or editable SVG to reuse vacant attachment positions. SMILES exports the expanded chemistry. Labels without a chemical graph, such as R1, produce an explicit error during chemical export. Changing an imported nickname to an element replaces its old hidden graph. Explicit hydrogen counts are encoded in both MOL versions. Hydrogen display settings remain drawing properties in CDX/CDXML.

Plain text data labels from MOL and SDF open as editable captions. Use **Text** to edit one or **Select** to move it. MOL, SDF and editable SVG keep the label’s atom and bond assignments. Copying its members includes the label. Deleting an assigned atom or bond leaves its text as a regular caption. CDX and CDXML carry the assignments as tags that Molsketch reads when reopening the file. [CTfile Formats](https://mdli.com/downloads/literature/ctfile.pdf)
