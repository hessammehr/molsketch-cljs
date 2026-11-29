# molsketch-cljs

A browser-based, keyboard-driven chemical drawing workspace in ClojureScript.

[Try the published app](https://hessammehr.github.io/molsketch-cljs/) (the published version may lag local development).

![Molsketch editor showing pastel ring fills on 20-hydroxyecdysone and kanamycin A, Fischer esterification, a delocalisation circle in each ring of naphthalene, and curved electron-flow arrows for acetate resonance.](screenshot.png)

## First drawing

1. In a blank drawing, click **Draw a bond** in the footer and drag on the canvas.
2. Choose the six-membered **Ring** and click the bond to build a cyclohexane ring.
3. Choose **Bond** and click a ring atom to add a branch. Choose **O** and click the branch tip to turn it into OH.
4. Place another six-membered ring to the right at the same height. Use **Double bond** on one edge. Drag with **Arrow** from inside the first ring to inside the second to link the reaction.
5. From **File → Save**, choose **SVG** for scalable artwork or **CDX** for editing in ChemDraw. Use **Save selection** to export just the selected artwork.

To start with a known structure, choose **Insert structure** in the footer or paste SMILES onto the canvas. You can also open or drop a drawing file.

Hover over a toolbar icon for its name and shortcut. Press **?** to search shortcuts. With **Select**, double-click an atom or bond to select its molecule. Press **Enter** over an item to edit it.

- [Drawing reference](docs/drawing.md) for reactions, labels, rings, selection and arrangement.
- [File and clipboard reference](docs/transfer.md) for supported formats and sending artwork to other apps.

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

After a build, run the standalone drawing walkthroughs with `npm run test:browser`. Install the default browser once with `npx playwright install chromium`. To run a walkthrough in WebKit, install it with `npx playwright install webkit` and set `MOLSKETCH_BROWSER_ENGINE=webkit`. Set `MOLSKETCH_BROWSER_URL` to test an already running standalone build.

## React embedding

Build the full editor as a local React package with `npm run build:react`. The [React integration guide](docs/react.md) covers installation, loading a drawing, and saving edits in a host application.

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

The optional scripts/build-font-metrics.py regenerates numeric metrics from installed macOS Helvetica, Arial, Times New Roman, and Courier New fonts using fontTools. Normal builds use the checked-in metrics and need neither fontTools nor font files. Font outlines are not embedded.

## License

Copyright © 2015-2026 S. Hessam M. Mehr. MIT License.
