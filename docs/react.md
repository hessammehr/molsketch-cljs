# Embed molsketch in React

Run `npm ci` and `npm run build:react` in the molsketch repository. Install the resulting package in a React 18 or 19 app.

Run `npm run test:react` after building to check that a saved drawing fits when the packaged editor mounts in a short pane.

```sh
npm install /absolute/path/to/molsketch-cljs/target/react
```

```jsx
import {MolsketchEditor} from 'molsketch-cljs'
import 'molsketch-cljs/style.css'

export function DrawingPane({drawing, saveDrawing}) {
  return (
    <div style={{height: '38rem'}}>
      <MolsketchEditor
        ariaLabel="Reaction drawing"
        initialDocument={drawing}
        onChange={saveDrawing}
      />
    </div>
  )
}
```

Give the containing element a height and place it outside any enclosing HTML form. Use a bundler that serves assets referenced through `new URL(…, import.meta.url)` so the browser can fetch the packaged RDKit WebAssembly file.

PDF import loads its worker and WebAssembly on demand. Serve the packaged `pdf/` directory alongside the editor entry, including its `runtime/` subtree. If your bundler serves it at a separate path, import `configurePdfWorker` from `molsketch-cljs` and call it with the same-origin worker URL, such as `/assets/molsketch-pdf/worker.mjs`.

- **`initialDocument`** accepts text from a `.molsketch` file or a previous `onChange`. The component reads it on mount. Change the React `key` to open a different drawing.
- **`onChange`** receives `.molsketch` text after a document change, including Undo and Redo. Selection, navigation, and previews leave the saved document alone.
- **`storageKey`** optionally saves the drawing and custom templates in the browser. Use a distinct key for each document. When supplied, `initialDocument` takes precedence over saved browser state at mount. Without a key, state lasts for the lifetime of the component.
- **`ariaLabel`** distinguishes the canvases when several editors share a page.

The package also exports `renderSvg(drawing)` for previews and `importKet(source)` for migrating Ketcher drawings. KET import supports small-molecule graphs, styled captions, straight reaction arrows and pluses. It throws if it encounters unsupported chemistry or drawing objects. The headless agent also accepts `--input drawing.ket`.

Each mount has its own drawing, selection, history, and templates. Click or Tab to the canvas to use the drawing shortcuts. Read [the standalone editor’s README](https://github.com/hessammehr/molsketch-cljs#drawing) for shortcuts and supported formats.

To try two embedded instances locally, serve the repository with a static file server after building the package and open `test/react/`. The host page exposes each editor’s change count and can remount the second editor with a blank or saved drawing.
