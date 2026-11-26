---
name: molsketch-drawing
description: Draw, co-draw, inspect, edit, render, and exchange chemical structures with molsketch, either headlessly or in its live browser editor. Use for molecular drawings and reaction artwork made with this repository.
---

Use the same versioned command plans in both modes. Read [the command reference](references/commands.md) for the schema, chemical conventions, and supported operations.

Preserve the user's current drawing and selection. Inspect first, target the requested items explicitly, and keep unrelated artwork. Never overwrite a reference file. A command plan needs the revision from a fresh snapshot; when it becomes stale, inspect the new state and reconsider the edits before changing its base. Do not blindly rebase an old destructive plan.

## Headless

From the repository, compile once with `npx shadow-cljs compile agent`. Then run `node target/agent.js --help`. Node uses the existing local RDKit package; the browser product needs no installed helper. Compilation needs the project's development JDK.

- Inspect: `node target/agent.js --input drawing.cdxml --inspect snapshot.json`.
- Create: inspect `--new`, then supply a JSON plan with that snapshot's revision.
- Edit/render: `node target/agent.js --input drawing.cdxml --plan plan.json --write edited.molsketch --write preview.svg --write edited.cdxml --inspect result.json`.
- WordCraft artwork: `node target/agent.js --input drawing.molsketch --write figure.emf`. Use Insert → Pictures in WordCraft.
- Import PDF pages as SVG artwork with `node target/agent.js --input figure.pdf --write figure.molsketch --write preview.svg`. Use File → Import or drop the PDF in the live editor.
- `--plan -` reads JSON from stdin; repeat `--write` for multiple exports.

The CLI starts each invocation with an empty selection. Inspect the actual input file afresh before planning another invocation; selection and opaque source serialization can differ after a save/reload. Use `select` in the plan for subsequent operations. Read export warnings from the result. `.molsketch` and molsketch SVG retain editable drawing data. MOL and SDF retain supported repeating units. SMILES rejects bracketed chemistry.

Run [the executable example](scripts/draw-example.mjs) with `node .agents/skills/molsketch-drawing/scripts/draw-example.mjs /absolute/output/directory`. It protonates an isotopic amine, fits it onto a benzene vertex, inserts a chiral molecule and exports the resulting artwork. Inspect both the SVG preview and the molecular identity.

## Live co-drawing

Use the available browser/computer tools through their documented APIs. Attach to the user's molsketch tab, or open the development editor when requested. Do not replace their document to establish a session.

1. Open **Commands…** (Cmd/Ctrl-Shift-K). Finish an active atom/caption/drag edit first. Read the **Drawing snapshot** textarea; it contains ids, coordinates in points, selection, styles, warnings, and revision. DOM reads of this visible field are sufficient; no application globals or hidden-state evaluation is needed.
2. Fill **Command plan** with a version 1 plan based on that revision, then choose **Preview commands**. Toggle **Before** and **After** to compare the same area. Use **Whole drawing** to check surrounding artwork. If the snapshot goes stale, **Refresh snapshot** keeps the draft and clears the preview. Check the target IDs and selection against the refreshed snapshot, revise the plan and its base, and preview again.
3. Open **Preview snapshot** to check the proposed chemistry, reaction roles, atom maps, and final selection. **Apply commands** performs the batch as one undoable edit and leaves its final selection available for manual drawing. The panel checks again for intervening edits before applying. Selection-only plans do not add history.
4. Verify the resulting canvas, status, and refreshed snapshot. Use normal Undo/Redo, Save, Copy SVG, or Copy SMILES controls as appropriate. Close the panel to continue manual drawing.

For larger imported artwork, use `insert` with chemical text or the normal Open/drop controls. Prefer SVG for vector destinations and CDX/CDXML for chemically editable ChemDraw transfer. Follow the current format warnings and actual target-app round-trip evidence; especially do not assume every radical or unsupported source annotation converts without loss.
