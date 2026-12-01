import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { createServer } from "node:http";
import { test } from "node:test";
import { fileURLToPath } from "node:url";
import { build } from "esbuild";
import { chromium, webkit } from "playwright";

test("use the packaged React editor in a host application", async t => {
  const root = new URL("../../", import.meta.url);
  const entry = fileURLToPath(new URL("target/react/index.js", root));
  const [drawing, css, toolkit] = await Promise.all([
    readFile(new URL("test/fixtures/transfer/aromatic-roundtrip.molsketch", root), "utf8"),
    readFile(new URL("target/react/style.css", root)),
    readFile(new URL("target/react/RDKit_minimal.wasm", root)),
  ]);
  const { outputFiles: [bundle] } = await build({
    stdin: {
      contents: `import { createElement } from 'react';
        import { createRoot } from 'react-dom/client';
        import { MolsketchEditor } from ${JSON.stringify(entry)};
        window.drawingChanges = 0;
        const initialDocument = ['/', '/legacy'].includes(location.pathname) ? ${JSON.stringify(drawing)} : undefined;
        let draft = initialDocument;
        document.getElementById('save')?.addEventListener('click', () => { window.savedDrawing = draft; });
        createRoot(document.querySelector('main')).render(createElement(MolsketchEditor, {
          initialDocument, onChange: drawing => { draft = drawing; window.drawingChanges++; },
        }));`,
      resolveDir: fileURLToPath(root),
    },
    bundle: true, write: false, format: "esm", logLevel: "error",
  });
  const html = `<!doctype html><link rel="stylesheet" href="/style.css">
    <main style="width:280px;height:184px"></main><script type="module" src="/editor.js"></script>`;
  const cleanupHost = `<!doctype html><link rel="stylesheet" href="/style.css">
    <button id="save">Save to entry</button><main style="width:960px;height:540px;line-height:1.55"></main>
    <script type="module" src="/editor.js"></script>`;
  const routes = new Map([
    ["/cleanup", ["text/html; charset=utf-8", cleanupHost]], ["/RDKit_minimal.wasm", ["application/wasm", toolkit]],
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
      await tools.getByRole("button", { name: "Bond", exact: true }).press("ArrowDown");
      const bondOptions = tools.getByRole("group", { name: "Bond and chain styles" });
      const bridge = bondOptions.getByRole("button", { name: "Fixed count and elements", exact: true });
      await bridge.waitFor();
      assert.equal(await bondOptions.evaluate(picker => picker.clientHeight === picker.scrollHeight), true);
      await bridge.press("Escape");
      await bondOptions.waitFor({ state: "hidden" });
      const fitted = await layer.getAttribute("transform");
      const drawingWidth = await layer.evaluate(element => element.getBoundingClientRect().width);
      assert.ok(drawingWidth > 70, "The first fit should make the structures large enough to inspect");
      await canvas.press("f");
      assert.equal(await layer.getAttribute("transform"), fitted);
      const fitDrawing = page.getByRole("button", { name: "Fit drawing in canvas", exact: true });
      await fitDrawing.locator("svg.tool-icon").waitFor();
      assert.equal(await fitDrawing.isEnabled(), true);
      const zoomAway = async chord => {
        await canvas.press(chord);
        await page.waitForFunction(view => document.querySelector("[data-canvas-layer]").getAttribute("transform") !== view,
          fitted);
      };
      await zoomAway("ControlOrMeta+=");
      await canvas.press("ControlOrMeta+0");
      assert.equal(await layer.getAttribute("transform"), fitted);
      await zoomAway("ControlOrMeta+-");
      await fitDrawing.click();
      assert.equal(await layer.getAttribute("transform"), fitted);
      assert.equal(await canvas.evaluate(svg => svg.clientHeight), 93);

      await tools.getByLabel("Ring options", { exact: true }).click();
      await tools.getByRole("group", { name: "Ring sizes and templates" }).getByRole("button", { name: "Templates…", exact: true }).click();
      const library = page.getByRole("dialog", { name: "Drawing templates" });
      const templateSearch = library.getByRole("searchbox");
      await templateSearch.fill("Decalin");
      const filtered = library.getByRole("group", { name: "Template search results" });
      assert.ok(await filtered.getByRole("button", { name: "Decalin", exact: true }).evaluate(button => {
        const tile = button.getBoundingClientRect();
        const results = button.closest(".template-library-results").getBoundingClientRect();
        return tile.top >= results.top && tile.bottom <= results.bottom;
      }));
      await templateSearch.press("Escape");
      await library.waitFor({ state: "detached" });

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
    const tools = page.getByRole("navigation", { name: "Drawing tools" });
    const footer = page.locator("main footer");
    const start = tools.getByRole("button", { name: "Bond", exact: true });
    await start.waitFor();
    const height = () => canvas.evaluate(svg => svg.clientHeight);
    const blankHeight = await height();
    assert.ok(blankHeight >= 90);
    const statusControls = () => footer.locator("button, summary, input, select").evaluateAll(nodes =>
      nodes.map(node => node.getAttribute("aria-label")));
    assert.deepEqual(await statusControls(), ["Fit drawing in canvas"]);
    await tools.getByLabel("File", { exact: true }).click();
    await tools.getByRole("button", { name: "Insert structure…", exact: true }).click();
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
    assert.deepEqual(await statusControls(), ["Fit drawing in canvas"]);
    assert.equal(await height(), blankHeight);
  });
  await t.test("use the visible canvas and toolbar without scrolling the host page", async t => {
    const page = await browser.newPage({ viewport: { width: 1040, height: 650 } });
    t.after(() => page.close());
    await page.goto(`http://127.0.0.1:${server.address().port}/blank`);
    const canvas = page.getByRole("application", { name: "Chemical structure editor" });
    const tools = page.getByRole("navigation", { name: "Drawing tools" });
    const bond = tools.getByRole("button", { name: "Bond", exact: true });
    await bond.waitFor();
    await page.locator("main").evaluate(host => {
      document.body.style.minHeight = "1600px";
      host.style.cssText = "width:960px;height:530px;margin-top:530px";
      window.scrollTo(0, 0);
    });
    const clickVisible = async control => {
      const box = await control.boundingBox();
      const point = { x: box.x + box.width / 2, y: box.y + box.height / 2 };
      assert.ok(point.y >= 0 && point.y < 650, "The control should already be in the viewport");
      await page.mouse.click(point.x, point.y);
    };
    const focusedCanvas = canvas.and(page.locator(":focus"));
    const scrollTop = () => page.evaluate(() => window.scrollY);

    await clickVisible(bond);
    await bond.and(page.locator('[aria-pressed="true"]')).waitFor();
    await focusedCanvas.waitFor();
    assert.equal(await scrollTop(), 0);

    await page.keyboard.press("2");
    const double = tools.getByRole("button", { name: "Double bond", exact: true });
    await double.and(page.locator('[aria-pressed="true"]')).waitFor();
    const box = await canvas.boundingBox();
    await page.mouse.click(box.x + 105, box.y + 32);
    const drawn = canvas.locator("[data-bond]");
    await drawn.locator("line").nth(1).waitFor();
    assert.equal(await scrollTop(), 0);

    await clickVisible(tools.getByLabel("Tools", { exact: true }));
    await clickVisible(tools.getByRole("button", { name: "Undo", exact: true }));
    await drawn.waitFor({ state: "detached" });
    await focusedCanvas.waitFor();
    assert.equal(await scrollTop(), 0);
  });
  await t.test("save the visible geometry cleanup from the host button", async t => {
    const page = await browser.newPage();
    t.after(() => page.close());
    await page.goto(`http://127.0.0.1:${server.address().port}/cleanup`);
    const tools = page.getByRole("navigation", { name: "Drawing tools" });
    const canvas = page.getByRole("application", { name: "Chemical structure editor" });
    const save = page.getByRole("button", { name: "Save to entry", exact: true });
    const currentSave = () => page.evaluate(() => window.savedDrawing);
    const changes = () => page.evaluate(() => window.drawingChanges);
    const geometry = () => canvas.locator("[data-bond] line, [data-canvas-layer] path[fill='none']").evaluateAll(strokes =>
      strokes.map(stroke => ["x1", "y1", "x2", "y2", "d"].map(key => stroke.getAttribute(key))));
    const panel = page.getByRole("region", { name: "Geometry cleanup preview" });
    const before = panel.getByRole("button", { name: "Before", exact: true });
    const after = panel.getByRole("button", { name: "After", exact: true });
    async function preview() {
      const canvasTop = (await canvas.boundingBox()).y;
      await tools.getByLabel("Tools", { exact: true }).click();
      await tools.getByRole("button", { name: "Preview geometry cleanup…", exact: true }).click();
      await panel.getByRole("button", { name: "After", exact: true, pressed: true }).waitFor();
      assert.equal((await canvas.boundingBox()).y, canvasTop);
      await after.focus();
    }
    await tools.getByLabel("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(fileURLToPath(new URL("test/fixtures/transfer/distorted-ketone.cdxml", root)));
    await page.getByRole("status").getByText("Opened distorted-ketone.cdxml", { exact: false }).waitFor();
    await save.click();
    const original = await currentSave();
    const distorted = await geometry();
    const edits = await changes();
    assert.ok(original && distorted.length > 4);

    const host = page.locator("main");
    const narrowTools = tools.and(host.locator(".toolbox-narrow"));
    await host.evaluate(element => { element.style.width = "280px"; });
    await narrowTools.waitFor();
    await preview();
    await canvas.press("Escape");
    await panel.waitFor({ state: "detached" });
    await host.evaluate(element => { element.style.width = "960px"; });
    await narrowTools.waitFor({ state: "detached" });

    await preview();
    const cleaned = await geometry();
    assert.notDeepEqual(cleaned, distorted);
    await before.click();
    await save.click();
    await panel.waitFor({ state: "detached" });
    assert.equal(await currentSave(), original);
    assert.equal(await changes(), edits);

    async function clickHostSave() {
      await after.evaluate(button => button.blur());
      assert.equal(await after.getAttribute("aria-pressed"), "true");
      await save.click();
    }
    let savedCleanup;
    for (const saveFromHost of [clickHostSave, () => save.press("Enter")]) {
      await preview();
      const beforeSave = await changes();
      await saveFromHost();
      await panel.waitFor({ state: "detached" });
      assert.deepEqual(await geometry(), cleaned);
      const source = await currentSave();
      assert.notEqual(source, original);
      if (savedCleanup) assert.equal(source, savedCleanup);
      savedCleanup = source;
      assert.equal(await changes(), beforeSave + 1);
      await canvas.press("ControlOrMeta+z");
      await page.getByRole("status").getByText("Undone", { exact: true }).waitFor();
      assert.deepEqual(await geometry(), distorted);
    }

    await tools.getByLabel("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({
      name: "cleaned-entry.molsketch", mimeType: "application/octet-stream", buffer: Buffer.from(savedCleanup),
    });
    await page.getByRole("status").getByText("Opened cleaned-entry.molsketch", { exact: false }).waitFor();
    assert.deepEqual(await geometry(), cleaned);
  });
  await t.test("publish a keyboard-saved transform to the React host once", async t => {
    const page = await browser.newPage();
    t.after(() => page.close());
    page.setDefaultTimeout(2500);
    await page.goto(`http://127.0.0.1:${server.address().port}/`);
    const canvas = page.getByRole("application", { name: "Chemical structure editor" });
    await canvas.locator("[data-bond]").nth(31).waitFor({ state: "attached" });
    const countChanges = () => page.evaluate(() => window.drawingChanges);
    const status = page.getByRole("status");
    await canvas.press("ControlOrMeta+a");
    await canvas.press("Shift+d");
    const editor = page.getByRole("dialog", { name: "Transform selection", exact: true });
    const scale = editor.getByRole("spinbutton", { name: "Scale (%)", exact: true });
    await scale.fill("0");
    await scale.press("ControlOrMeta+s");
    await editor.getByRole("alert").getByText(/scale greater than 0/).waitFor();
    assert.equal(await countChanges(), 0);

    await scale.fill("125");
    await editor.getByRole("button", { name: "Apply", exact: true, disabled: false }).waitFor();
    assert.equal(await countChanges(), 0);
    const [download] = await Promise.all([
      page.waitForEvent("download", { timeout: 2500 }),
      scale.press("ControlOrMeta+s"),
    ]);
    assert.match(download.suggestedFilename(), /\.molsketch$/);
    await editor.waitFor({ state: "detached" });
    await status.getByText("Drawing exported", { exact: true }).waitFor();
    assert.equal(await countChanges(), 1);
    await canvas.press("ControlOrMeta+z");
    await status.getByText("Undone", { exact: true }).waitFor();
    assert.equal(await countChanges(), 2);
  });
  await t.test("save drawing style to the file and React host together", async t => {
    const page = await browser.newPage();
    t.after(() => page.close());
    page.setDefaultTimeout(2500);
    await page.goto(`http://127.0.0.1:${server.address().port}/cleanup`);
    const canvas = page.getByRole("application", { name: "Chemical structure editor" });
    await canvas.waitFor();
    await canvas.press("Shift+m");
    const style = page.getByRole("dialog", { name: "Drawing style", exact: true });
    const width = style.getByLabel("Line width (pt)", { exact: true });
    await width.fill("1.5");
    assert.equal(await page.evaluate(() => window.drawingChanges), 0);
    const [download] = await Promise.all([
      page.waitForEvent("download", { timeout: 2500 }),
      width.press("ControlOrMeta+s"),
    ]);
    assert.match(download.suggestedFilename(), /\.molsketch$/);
    await style.waitFor({ state: "detached" });
    await page.getByRole("button", { name: "Save to entry", exact: true }).click();
    assert.equal(await page.evaluate(() => window.drawingChanges), 1);
    const source = await readFile(await download.path(), "utf8");
    assert.match(source, /:line-width 1\.5/);
    assert.equal(await page.evaluate(() => window.savedDrawing), source);
  });
});
