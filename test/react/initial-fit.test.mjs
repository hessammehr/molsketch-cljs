import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { createServer } from "node:http";
import { test } from "node:test";
import { fileURLToPath } from "node:url";
import { build } from "esbuild";
import { chromium, webkit } from "playwright";

test("fit a saved drawing when the React editor mounts in a short pane", async t => {
  const root = new URL("../../", import.meta.url);
  const entry = fileURLToPath(new URL("target/react/index.js", root));
  const [drawing, css] = await Promise.all([
    readFile(new URL("test/fixtures/transfer/aromatic-roundtrip.molsketch", root), "utf8"),
    readFile(new URL("target/react/style.css", root)),
  ]);
  const { outputFiles: [bundle] } = await build({
    stdin: {
      contents: `import { createElement } from 'react';
        import { createRoot } from 'react-dom/client';
        import { MolsketchEditor } from ${JSON.stringify(entry)};
        window.drawingChanges = 0;
        createRoot(document.querySelector('main')).render(createElement(MolsketchEditor, {
          initialDocument: ${JSON.stringify(drawing)}, onChange: () => window.drawingChanges++,
        }));`,
      resolveDir: fileURLToPath(root),
    },
    bundle: true, write: false, format: "esm", logLevel: "error",
  });
  const html = `<!doctype html><meta charset="utf-8"><link rel="stylesheet" href="/style.css">
    <main style="width:280px;height:184px"></main><script type="module" src="/editor.js"></script>`;
  const routes = new Map([
    ["/", ["text/html", html]], ["/style.css", ["text/css", css]],
    ["/editor.js", ["application/javascript", bundle.contents]],
  ]);
  const server = createServer((request, response) => {
    const route = routes.get(request.url);
    if (route) response.writeHead(200, { "Content-Type": route[0] }).end(route[1]);
    else response.writeHead(404).end();
  });
  t.after(() => server.close());
  await new Promise(ready => server.listen(0, "127.0.0.1", ready));
  const browser = await (process.env.MOLSKETCH_BROWSER_ENGINE === "webkit" ? webkit : chromium).launch();
  t.after(() => browser.close());
  const page = await browser.newPage();
  await page.goto(`http://127.0.0.1:${server.address().port}/`);
  const canvas = page.getByRole("application", { name: "Chemical structure editor" });
  const layer = canvas.locator("[data-canvas-layer]");
  await page.waitForFunction(() => {
    const editor = document.querySelector(".molsketch-editor[data-short-pane]");
    const layer = editor?.querySelector("[data-canvas-layer]");
    const matrix = layer?.getScreenCTM();
    return matrix && matrix.a !== 2.5 && layer.querySelectorAll("[data-bond]").length === 32;
  });
  const fitted = await layer.getAttribute("transform");
  const drawingWidth = await layer.evaluate(element => element.getBoundingClientRect().width);
  assert.ok(drawingWidth > 70, "The first fit should make the structures large enough to inspect");
  await canvas.press("f");
  assert.equal(await layer.getAttribute("transform"), fitted);
  assert.equal(await page.evaluate(() => window.drawingChanges), 0);
});
