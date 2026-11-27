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
        const initialDocument = location.pathname === '/blank' ? undefined : ${JSON.stringify(drawing)};
        createRoot(document.querySelector('main')).render(createElement(MolsketchEditor, {
          initialDocument, onChange: () => window.drawingChanges++,
        }));`,
      resolveDir: fileURLToPath(root),
    },
    bundle: true, write: false, format: "esm", logLevel: "error",
  });
  const html = `<!doctype html><link rel="stylesheet" href="/style.css">
    <main style="width:280px;height:184px"></main><script type="module" src="/editor.js"></script>`;
  const routes = new Map([
    ["/", ["text/html; charset=utf-8", html]], ["/blank", ["text/html; charset=utf-8", html]],
    ["/legacy", ["text/html; charset=windows-1252", html]],
    ["/style.css", ["text/css", css]],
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
  for (const [path, encoding] of [["/", "UTF-8"], ["/legacy", "windows-1252"]]) {
    await t.test(`use the compact toolbar in a ${encoding} host`, async t => {
      const page = await browser.newPage();
      t.after(() => page.close());
      await page.goto(`http://127.0.0.1:${server.address().port}${path}`);
      assert.equal(await page.evaluate(() => document.characterSet), encoding);
      const canvas = page.getByRole("application", { name: "Chemical structure editor" });
      const layer = canvas.locator("[data-canvas-layer]");
      const tools = page.getByRole("navigation", { name: "Drawing tools" });
      await page.waitForFunction(() => {
        const editor = document.querySelector(".molsketch-editor[data-short-pane]");
        const layer = editor?.querySelector("[data-canvas-layer]");
        const matrix = layer?.getScreenCTM();
        return matrix && matrix.a !== 2.5 && layer.querySelectorAll("[data-bond]").length === 32;
      });
      assert.equal((await tools.boundingBox()).height, 67);
      assert.equal(await canvas.evaluate(svg => svg.clientHeight), 93);
      const cleanup = tools.getByRole("button", { name: "Clean geometry", exact: true });
      await cleanup.locator("svg.tool-icon").waitFor();
      assert.equal(await cleanup.isEnabled(), true);
      const fitted = await layer.getAttribute("transform");
      const drawingWidth = await layer.evaluate(element => element.getBoundingClientRect().width);
      assert.ok(drawingWidth > 70, "The first fit should make the structures large enough to inspect");
      await canvas.press("f");
      assert.equal(await layer.getAttribute("transform"), fitted);

      await tools.getByLabel("Ring options", { exact: true }).click();
      const alternating = tools.getByRole("switch", { name: "Alternating double bonds", exact: true });
      const marker = () => alternating.evaluate(element => getComputedStyle(element, "::before").content);
      assert.equal(await marker(), '"○"');
      await alternating.click();
      await tools.getByRole("switch", { name: "Alternating double bonds", exact: true, checked: true }).waitFor();
      assert.equal(await marker(), '"✓"');
      await alternating.press("Escape");
      await alternating.waitFor({ state: "hidden" });

      await page.locator("main").evaluate(host => { host.style.width = "320px"; });
      await tools.getByLabel("Chain options", { exact: true }).click();
      await tools.getByRole("button", { name: "Fixed count and elements", exact: true }).waitFor();
      assert.equal((await tools.boundingBox()).height, 73);
      assert.equal(await page.evaluate(() => window.drawingChanges), 0);
    });
  }
  await t.test("start a drawing in the compact host", async t => {
    const page = await browser.newPage();
    t.after(() => page.close());
    await page.goto(`http://127.0.0.1:${server.address().port}/blank`);
    const canvas = page.getByRole("application", { name: "Chemical structure editor" });
    const footer = page.locator("main footer");
    const start = footer.getByRole("button", { name: "Draw a bond" });
    await start.waitFor();
    assert.equal(await canvas.evaluate(svg => svg.clientHeight), 93);
    await footer.getByRole("button", { name: "Insert structure", exact: true }).click();
    const dialog = page.getByRole("dialog", { name: "Insert a structure" });
    const insideHost = await dialog.evaluate(form => {
      const box = form.getBoundingClientRect();
      const host = form.closest("main").getBoundingClientRect();
      return box.left >= host.left && box.right <= host.right && box.top >= host.top && box.bottom <= host.bottom;
    });
    assert.ok(insideHost);
    await dialog.getByRole("button", { name: "Cancel", exact: true }).click();
    assert.equal(await page.evaluate(() => window.drawingChanges), 0);
    await start.click();
    await canvas.click({ position: { x: 75, y: 50 } });
    await canvas.locator("[data-bond]").waitFor();
    await page.waitForFunction(() => window.drawingChanges === 1);
    await start.waitFor({ state: "detached" });
    assert.equal(await canvas.evaluate(svg => svg.clientHeight), 93);
  });
});
