import assert from "node:assert/strict";
import { createReadStream } from "node:fs";
import { readFile, writeFile } from "node:fs/promises";
import { createServer } from "node:http";
import { extname, resolve, sep } from "node:path";
import { after, before, test } from "node:test";
import { DOMParser, XMLSerializer } from "@xmldom/xmldom";
import { chromium } from "playwright";

const publicRoot = resolve(import.meta.dirname, "../../resources/public");
const mime = { ".html": "text/html", ".js": "text/javascript", ".css": "text/css", ".wasm": "application/wasm" };
let server, browser, url;

before(async () => {
  url = process.env.MOLSKETCH_BROWSER_URL;
  if (!url) {
    server = createServer((request, response) => {
      const { pathname } = new URL(request.url, "http://localhost");
      const file = resolve(publicRoot, pathname === "/" ? "index.html" : "." + pathname);
      if (!file.startsWith(publicRoot + sep)) {
        response.writeHead(404).end();
        return;
      }
      const stream = createReadStream(file);
      stream.once("error", () => response.writeHead(404).end());
      stream.once("open", () => {
        response.setHeader("Content-Type", mime[extname(file)] ?? "application/octet-stream");
        stream.pipe(response);
      });
    });
    await new Promise(resolveListen => server.listen(0, "127.0.0.1", resolveListen));
    url = `http://127.0.0.1:${server.address().port}/`;
  }
  browser = await chromium.launch();
});

after(async () => {
  await browser?.close();
  server?.close();
});

async function drawing(t, contextOptions = {}) {
  const context = await browser.newContext({ viewport: { width: 1280, height: 850 }, acceptDownloads: true, ...contextOptions });
  t.after(() => context.close());
  const page = await context.newPage();
  page.setDefaultTimeout(2500);
  await page.goto(url);
  const canvas = page.getByRole("application", { name: "Chemical structure editor" });
  const tools = page.getByRole("navigation", { name: "Drawing tools" });
  await canvas.waitFor();
  async function point([x, y]) {
    const box = await canvas.boundingBox();
    return [box.x + x, box.y + y];
  }
  return {
    page, canvas, tools, point,
    tool: name => tools.getByRole("button", { name, exact: true }).click(),
    click: (x, y) => canvas.click({ position: { x, y } }),
    async drag(from, to) {
      await page.mouse.move(...await point(from));
      await page.mouse.down();
      await page.mouse.move(...await point(to), { steps: 4 });
      await page.mouse.up();
    },
    countBonds: count => page.waitForFunction(n => document.querySelectorAll("svg.canvas [data-bond]").length === n, count),
  };
}

async function arrowStyle(tools, name) {
  await tools.getByLabel("Arrow styles", { exact: true }).click();
  await tools.locator(".arrow-picker").getByRole("button", { name, exact: true }).click();
}

function emfRecords(buffer) {
  assert.equal(buffer.readUInt32LE(40), 0x464d4520);
  assert.equal(buffer.readUInt32LE(48), buffer.length);
  const records = [];
  for (let offset = 0; offset < buffer.length;) {
    const length = buffer.readUInt32LE(offset + 4);
    assert.ok(length >= 8 && length % 4 === 0 && offset + length <= buffer.length);
    records.push({ kind: buffer.readUInt32LE(offset), bytes: buffer.subarray(offset, offset + length) });
    offset += length;
  }
  assert.equal(records.length, buffer.readUInt32LE(52));
  return records;
}

async function openColours(tools, label) {
  await tools.locator(`summary[aria-label="${label}"]`).click();
  return tools.getByRole("group", { name: label, exact: true });
}

async function fillColour(tools, value) {
  const palette = await openColours(tools, "Ring fill colours");
  await palette.getByRole("button", { name: value, exact: true }).click();
}

async function textSettings(scope) {
  const settings = scope.getByRole("button", { name: "Text settings", exact: true });
  if (await settings.getAttribute("aria-expanded") !== "true") await settings.click();
}

async function screenshot(page, name) {
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await page.screenshot({ path: resolve(folder, name) });
}

async function paintedBondLabelOverlap(page, source, { bondSelector, labelText }) {
  return page.evaluate(async ({ source, bondSelector, labelText }) => {
    const root = new DOMParser().parseFromString(source, "image/svg+xml").documentElement;
    const bond = root.querySelector(bondSelector);
    const label = Array.from(root.querySelectorAll("text")).find(text => text.textContent.trim() === labelText);
    const [, , width, height] = root.getAttribute("viewBox").split(/\s+/).map(Number);
    const surface = document.createElement("canvas");
    surface.width = Math.ceil(width * 24);
    surface.height = Math.ceil(height * 24);
    const context = surface.getContext("2d");
    const raster = async layer => {
      const layerSvg = root.cloneNode(false);
      layerSvg.setAttribute("width", surface.width);
      layerSvg.setAttribute("height", surface.height);
      layerSvg.append(layer.cloneNode(true));
      const image = new Image();
      image.src = "data:image/svg+xml;charset=utf-8," + encodeURIComponent(new XMLSerializer().serializeToString(layerSvg));
      await image.decode();
      context.clearRect(0, 0, surface.width, surface.height);
      context.drawImage(image, 0, 0);
      return context.getImageData(0, 0, surface.width, surface.height).data;
    };
    const labelInk = await raster(label);
    const bondInk = await raster(bond);
    let paintedOverlap = 0;
    for (let i = 3; i < labelInk.length; i += 4) {
      if (labelInk[i] > 127 && bondInk[i] > 127) paintedOverlap++;
    }
    return paintedOverlap;
  }, { source, bondSelector, labelText });
}

function pathPoints(data) {
  return data.match(/-?\d+(?:\.\d+)?(?:e[+-]?\d+)?/gi).map(Number)
    .reduce((points, value, index, all) => index % 2 ? points : [...points, [value, all[index + 1]]], []);
}

async function lineGeometry(canvas) {
  return canvas.locator("[data-bond] line").evaluateAll(lines => lines.map(line =>
    ["x1", "y1", "x2", "y2"].map(key => line[key].baseVal.value)));
}

async function lineEnd(canvas, index, end) {
  return canvas.locator("[data-bond] line").nth(index).evaluate((line, end) => {
    const p = new DOMPoint(line[`x${end}`].baseVal.value, line[`y${end}`].baseVal.value)
      .matrixTransform(line.getScreenCTM());
    return [p.x, p.y];
  }, end);
}

const bondLength = ([x1, y1, x2, y2]) => Math.hypot(x2 - x1, y2 - y1);
const near = (actual, expected, tolerance = 1e-5) =>
  assert.ok(Math.abs(actual - expected) <= tolerance, `expected ${actual} within ${tolerance} of ${expected}`);

test("pinch and pan a drawing on touch without committing either finger as an edit", async t => {
  const { page, canvas, tools, point, countBonds } = await drawing(t, {
    hasTouch: true, isMobile: true, viewport: { width: 480, height: 740 },
  });
  const tapTool = name => tools.getByRole("button", { name, exact: true }).tap();
  const cdp = await page.context().newCDPSession(page);
  const touch = (type, ...positions) => cdp.send("Input.dispatchTouchEvent", {
    type, touchPoints: positions.map(([x, y], id) => ({ x, y, id })),
  });
  const layer = canvas.locator("[data-canvas-layer]");
  const pose = () => layer.evaluate(el => {
    const { a, e, f } = el.getCTM();
    return { zoom: a, offset: [e, f] };
  });
  const benzene = [220, 270];
  await tapTool("Benzene");
  await page.touchscreen.tap(...await point(benzene));
  await countBonds(6);
  const original = await lineGeometry(canvas);
  const view = await pose();
  const start = await point([130, 240]);
  const end = await point([310, 240]);
  const pinchOut = [[start[0] - 45, start[1] + 30], [end[0] + 45, end[1] + 30]];
  await tapTool("Bond");
  await touch("touchStart", await point([95, 240]));
  await touch("touchMove", start);
  await countBonds(7);
  await touch("touchStart", start, end);
  await countBonds(6);
  await touch("touchMove", ...pinchOut);
  await touch("touchEnd");
  const zoomed = await pose();
  near(zoomed.zoom, view.zoom * 1.5, 0.02);
  const offset = [220, 240].map((centre, i) =>
    centre - 1.5 * (centre - view.offset[i]) + (i === 1 ? 30 : 0));
  zoomed.offset.forEach((value, i) => near(value, offset[i], 1));
  assert.deepEqual(await lineGeometry(canvas), original);

  // The element brush commits a tap, so let the second finger take over
  // before a first touch on an atom can relabel it.
  await tapTool("Nitrogen (N)");
  const atom = await lineEnd(canvas, 0, 1);
  const second = await point([360, 360]);
  await touch("touchStart", atom);
  await touch("touchStart", atom, second);
  await touch("touchMove", [atom[0] + 24, atom[1] + 15], [second[0] + 24, second[1] + 15]);
  await touch("touchEnd");
  const panned = await pose();
  near(panned.zoom, zoomed.zoom, 0.02);
  near(panned.offset[0] - zoomed.offset[0], 24, 1);
  near(panned.offset[1] - zoomed.offset[1], 15, 1);
  assert.deepEqual(await lineGeometry(canvas), original);
  assert.equal(await canvas.getByText("N", { exact: true }).count(), 0);

  await page.touchscreen.tap(...await lineEnd(canvas, 0, 1));
  await canvas.getByText("N", { exact: true }).waitFor();
  await canvas.press("ControlOrMeta+z");
  await canvas.getByText("N", { exact: true }).waitFor({ state: "detached" });
  assert.deepEqual(await lineGeometry(canvas), original);

  // Touch cancellation discards a preview and releases the canvas for a
  // subsequent contact. Then fuse a ring at the visible, zoomed edge.
  await tapTool("Bond");
  await touch("touchStart", await point([134, 451]));
  await touch("touchMove", await point([177, 451]));
  await countBonds(7);
  await touch("touchCancel");
  await countBonds(6);
  const midpoint = await canvas.locator("[data-bond] line").first().evaluate(line => {
    const p = line.getPointAtLength(line.getTotalLength() / 2).matrixTransform(line.getScreenCTM());
    return [p.x, p.y];
  });
  await tapTool("5-ring");
  await page.touchscreen.tap(...midpoint);
  await countBonds(10);

  await tapTool("Select");
  await canvas.press("ControlOrMeta+a");
  const frame = canvas.locator("[data-transform-frame]");
  await frame.waitFor();
  const fused = await lineGeometry(canvas);
  const contacts = [await point([140, 215]), await point([310, 215])];
  await touch("touchStart", ...contacts);
  await touch("touchMove", ...contacts.map(([x, y]) => [x, y - 16]));
  await touch("touchEnd");
  await frame.waitFor();
  assert.deepEqual(await lineGeometry(canvas), fused);
  await screenshot(page, "touch-fused-indane.png");

  const file = tools.getByText("File", { exact: true });
  for (const format of ["smiles", "cdxml", "cdx"]) {
    await file.tap();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tapTool(`Save ${format.toUpperCase()}`)]);
    const buffer = await readFile(await download.path());
    if (format === "smiles") {
      assert.equal(buffer.toString().trim(), "c1ccc2c(c1)CCC2");
    } else {
      await file.tap();
      await tapTool("New drawing");
      await countBonds(0);
      await file.tap();
      await tools.locator('input[type="file"]').setInputFiles({
        name: `touch-indane.${format}`, mimeType: "application/octet-stream", buffer,
      });
      await countBonds(10);
    }
  }
});

test("drop plain SVG as vector artwork and save it beside editable chemistry", async t => {
  const { page, canvas, tools, tool, drag, point, countBonds } = await drawing(t);
  const svg = await readFile(new URL("../fixtures/transfer/inkscape-stereo-artwork.svg", import.meta.url), "utf8");
  const art = canvas.locator("[data-svg-artwork]");
  await tool("Bond");
  await drag([300, 225], [336, 225]);
  await countBonds(1);
  const stationary = await lineGeometry(canvas);
  const [clientX, clientY] = await point([650, 370]);
  const dataTransfer = await page.evaluateHandle(source => {
    const transfer = new DataTransfer();
    transfer.items.add(new File([source], "inkscape-stereo-artwork.svg", { type: "image/svg+xml" }));
    return transfer;
  }, svg);
  const preview = () => canvas.dispatchEvent("drop", { dataTransfer, clientX, clientY, shiftKey: true });
  await preview();
  await art.getByText("(Z)", { exact: true }).waitFor();
  await page.keyboard.press("Escape");
  await art.waitFor({ state: "detached" });
  await preview();
  await art.getByText("(S)", { exact: true }).waitFor();
  await page.keyboard.press("Enter");
  await tools.getByRole("button", { name: "Select", exact: true, pressed: true }).waitFor();
  const bounds = () => art.locator("svg").boundingBox();
  const before = await bounds();
  const viewport = () => art.evaluate(element => {
    const { a, b, c, d } = element.getScreenCTM();
    const svg = element.firstElementChild;
    return [Math.hypot(a, b) * svg.width.baseVal.value, Math.hypot(c, d) * svg.height.baseVal.value];
  });
  const [width, height] = await viewport();
  near(width, 59.588732205810544 * 2.5, 0.05);
  near(height, 46.42156982421875 * 2.5, 0.05);
  await page.mouse.move(before.x + before.width / 2, before.y + before.height / 2);
  await page.mouse.down();
  await page.mouse.move(before.x + before.width / 2 + 72, before.y + before.height / 2 + 26, { steps: 5 });
  await page.mouse.up();
  near((await bounds()).x - before.x, 72, 0.7);
  assert.deepEqual(await lineGeometry(canvas).then(lines => lines.slice(0, 1)), stationary);
  await page.keyboard.press("ControlOrMeta+z");
  const waitAt = x => page.waitForFunction(expected =>
    Math.abs(document.querySelector("[data-svg-artwork] svg").getBoundingClientRect().x - expected) < 0.7, x);
  await waitAt(before.x);
  await page.keyboard.press("ControlOrMeta+Shift+z");
  await waitAt(before.x + 72);
  const placed = await bounds();
  await page.mouse.click(placed.x + placed.width / 2, placed.y + placed.height / 2);
  const corner = canvas.locator('[data-transform-handle="2"]');
  const handle = await corner.boundingBox();
  await page.mouse.move(handle.x + handle.width / 2, handle.y + handle.height / 2);
  await page.mouse.down();
  await page.mouse.move(handle.x + handle.width / 2 + 34, handle.y + handle.height / 2 + 26, { steps: 4 });
  await page.mouse.up();
  const [wider, taller] = await viewport();
  assert.ok(wider > width + 20 && taller > height + 15);
  await screenshot(page, "plain-svg-placement.png");

  const file = tools.getByText("File", { exact: true });
  await file.click();
  const [download] = await Promise.all([page.waitForEvent("download"), tool("Save SVG")]);
  const buffer = await readFile(await download.path());
  if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) {
    await download.saveAs(resolve(process.env.MOLSKETCH_BROWSER_ARTIFACTS, "plain-svg-placement.svg"));
  }
  const exported = new DOMParser().parseFromString(buffer.toString(), "image/svg+xml");
  assert.equal(exported.getElementsByTagName("image").length, 0);
  assert.equal(exported.getElementsByTagName("text").length, 5);
  assert.ok(exported.getElementsByTagName("line").length > 5);
  await file.click();
  await tools.getByLabel("Export format").selectOption("emf");
  const [emf] = await Promise.all([page.waitForEvent("download"), tool("Save EMF")]);
  const packets = emfRecords(await readFile(await emf.path()));
  assert.equal(packets.filter(({ kind }) => kind === 84).length, 5);
  assert.ok(packets.some(({ kind }) => kind === 35));
  await page.getByRole("status").getByText("Drawing exported", { exact: true }).waitFor();
  await file.click();
  await tool("New drawing");
  await file.click();
  await tools.locator("input[type=file]").setInputFiles({ name: "composite.svg", mimeType: "image/svg+xml", buffer });
  await art.getByText("OH", { exact: true }).waitFor();
  await page.waitForFunction(() => document.querySelectorAll("svg.canvas > g [data-bond]").length === 1);
});

test("save transparent ChemDraw artwork beside editable chemistry", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const source = await readFile(new URL("../fixtures/native/custom-ring-crown.svg", import.meta.url), "utf8");
  const artwork = canvas.locator("[data-svg-artwork]");
  await tool("Benzene");
  await click(285, 315);
  await countBonds(6);
  const [clientX, clientY] = await point([630, 315]);
  const dataTransfer = await page.evaluateHandle(svg => {
    const transfer = new DataTransfer();
    transfer.items.add(new File([svg], "custom-ring-crown.svg", { type: "image/svg+xml" }));
    return transfer;
  }, source);
  await canvas.dispatchEvent("drop", { dataTransfer, clientX, clientY });
  await artwork.locator("path[fill='#e7eee1']").waitFor();
  assert.equal(await artwork.locator("text[font-size='200px'][font-family=\"'Helvetica'\"]").count(), 6);
  await click(970, 580);

  const saved = await saveChainFixture(page, tools, "chemdraw-crown-artwork", "svg");
  const svg = new DOMParser().parseFromString(saved.buffer.toString(), "image/svg+xml");
  const [interior, outline] = Array.from(svg.getElementsByTagName("path"));
  assert.equal(interior.getAttribute("fill"), "#e7eee1");
  assert.equal(interior.getAttribute("stroke"), "none");
  assert.equal(outline.getAttribute("fill"), "none");
  assert.equal(outline.getAttribute("stroke"), "#e7eee1");
  assert.equal(svg.getElementsByTagName("image").length, 0);
  const oxygen = Array.from(svg.getElementsByTagName("text"));
  assert.equal(oxygen.length, 6);
  assert.ok(oxygen.every(text => text.getAttribute("font-size") === "200px"));

  const file = tools.getByText("File", { exact: true });
  await file.click();
  await tool("New drawing");
  await countBonds(0);
  await file.click();
  await tools.locator('input[type="file"]').setInputFiles(saved);
  await countBonds(6);
  await artwork.locator("path[fill='transparent']").waitFor();
  assert.equal(await artwork.locator("text").count(), 6);
});

test("rotate an imported diagram and edit a reaction arrow through the clear corner", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  for (const [name, x] of [["Benzene", 190], ["Ring", 572], ["5-ring", 950]]) {
    await tool(name);
    await click(x, 350);
  }
  await countBonds(17);
  const chemistry = await lineGeometry(canvas);
  await tool("Arrow");
  await drag([255, 350], [508, 350]);
  await page.getByRole("status").getByText("Reaction step linked", { exact: true }).waitFor();
  await drag([636, 350], [884, 350]);
  await page.getByRole("status").getByText("Reaction step linked", { exact: true }).waitFor();
  await tool("Select");

  const source = '<svg xmlns="http://www.w3.org/2000/svg" width="112" height="26"><rect width="112" height="26" rx="3" fill="#DDECE9"/><path d="M6 20 L25 16 46 18 76 10 106 5" fill="none" stroke="#3B7E88" stroke-width="1.5"/></svg>';
  const dataTransfer = await page.evaluateHandle(svg => {
    const transfer = new DataTransfer();
    transfer.items.add(new File([svg], "yield.svg", { type: "image/svg+xml" }));
    return transfer;
  }, source);
  const [clientX, clientY] = await point([400, 350]);
  await canvas.dispatchEvent("drop", { dataTransfer, clientX, clientY });
  const diagram = canvas.locator("[data-svg-artwork]");
  const rotate = canvas.locator('[data-transform-handle="rotate"]');
  const frame = canvas.locator("[data-transform-frame] polygon");
  await diagram.waitFor();
  await rotate.waitFor();
  const corners = () => diagram.evaluate(element => {
    const { width, height } = element.firstElementChild;
    const w = width.baseVal.value, h = height.baseVal.value;
    return [[0, 0], [w, 0], [w, h], [0, h]].map(([x, y]) => {
      const p = new DOMPoint(x, y).matrixTransform(element.getScreenCTM());
      return [p.x, p.y];
    });
  });
  const [a, , c] = await corners();
  const [cx, cy] = a.map((value, i) => (value + c[i]) / 2);
  const grip = await rotate.boundingBox();
  const start = [grip.x + grip.width / 2, grip.y + grip.height / 2];
  const radius = cy - start[1];
  await page.mouse.move(...start);
  await page.mouse.down();
  await page.mouse.move(cx + radius / Math.sqrt(2), cy - radius / Math.sqrt(2), { steps: 5 });
  await page.mouse.up();

  const blankCorner = await point([318, 344]);
  const bounds = await diagram.locator("svg").boundingBox();
  assert.ok(bounds.x < blankCorner[0] && blankCorner[0] < bounds.x + bounds.width);
  assert.ok(bounds.y < blankCorner[1] && blankCorner[1] < bounds.y + bounds.height);
  await page.mouse.click(...blankCorner);
  await canvas.locator("[data-arrow-handle]").first().waitFor();
  const shaftSelector = 'svg.canvas path[fill="none"][stroke-width]:not([data-svg-artwork] *)';
  const shaft = page.locator(shaftSelector).first();
  const path = await shaft.getAttribute("d");
  await drag([318, 344], [318, 316]);
  await page.waitForFunction(([selector, previous]) =>
    document.querySelector(selector)?.getAttribute("d") !== previous, [shaftSelector, path]);
  await canvas.press("ControlOrMeta+z");
  await page.waitForFunction(([selector, previous]) =>
    document.querySelector(selector)?.getAttribute("d") === previous, [shaftSelector, path]);
  assert.deepEqual(await lineGeometry(canvas), chemistry);

  await click(1090, 480);
  const imageCorners = await corners();
  const imageCentre = imageCorners[0].map((value, i) => (value + imageCorners[2][i]) / 2);
  const polygon = imageCorners.map(p => p.map((value, i) => value + (value - imageCentre[i]) * 0.5));
  await canvas.press("u");
  await page.mouse.move(...polygon[0]);
  await page.mouse.down();
  for (const vertex of [...polygon.slice(1), polygon[0]]) {
    await page.mouse.move(...vertex, { steps: 4 });
  }
  await page.mouse.up();
  const checkFrame = () => frame.evaluate(polygon => {
    const a = polygon.points.getItem(0);
    const b = polygon.points.getItem(1);
    return (b.y - a.y) / (b.x - a.x);
  });
  await frame.waitFor();
  near(await checkFrame(), 1, 0.01);
  await screenshot(page, "rotated-diagram-lasso.png");

  const cornerGrip = await canvas.locator('[data-transform-handle="2"]').boundingBox();
  const gripPoint = [cornerGrip.x + cornerGrip.width / 2, cornerGrip.y + cornerGrip.height / 2];
  const originalTransform = await diagram.getAttribute("transform");
  const fixed = imageCorners[0];
  await page.mouse.move(...gripPoint);
  await page.mouse.down();
  await page.mouse.move(...gripPoint.map((value, i) => value + (value - fixed[i]) * 0.2), { steps: 4 });
  await page.mouse.up();
  const resized = await corners();
  fixed.forEach((value, i) => near(resized[0][i], value, 0.25));
  near(Math.hypot(...resized[2].map((value, i) => value - resized[0][i])) /
       Math.hypot(...imageCorners[2].map((value, i) => value - fixed[i])), 1.2, 0.01);
  const resizedTransform = await diagram.getAttribute("transform");
  const waitForTransform = transform => page.waitForFunction(expected =>
    document.querySelector("svg.canvas [data-svg-artwork]")?.getAttribute("transform") === expected, transform);
  await canvas.press("ControlOrMeta+z");
  await waitForTransform(originalTransform);
  await canvas.press("ControlOrMeta+Shift+z");
  await waitForTransform(resizedTransform);

  await click(1090, 480);
  const file = tools.getByText("File", { exact: true });
  await file.click();
  const [saved] = await Promise.all([page.waitForEvent("download"), tool("Save SVG")]);
  const buffer = await readFile(await saved.path());
  await file.click();
  await tool("New drawing");
  await countBonds(0);
  await file.click();
  await tools.locator("input[type=file]").setInputFiles({ name: "route-and-diagram.svg", mimeType: "image/svg+xml", buffer });
  await countBonds(17);
  const reopened = await corners();
  const interior = reopened[0].map((value, i) => 0.25 * value + 0.75 * reopened[2][i]);
  await page.mouse.click(...interior);
  await frame.waitFor();
  near(await checkFrame(), 1, 0.01);
  await click(1100, 480);
  await file.click();
  await tools.getByLabel("Export format").selectOption("smiles");
  const [smiles] = await Promise.all([page.waitForEvent("download"), tool("Save SMILES")]);
  assert.equal((await readFile(await smiles.path(), "utf8")).trim(), "c1ccccc1>>C1CCCCC1\nC1CCCCC1>>C1CCCC1");
});

test("pick front artwork and drag a selected rear diagram from their overlap", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  await tool("Benzene");
  await click(188, 350);
  await tool("Ring");
  await click(770, 350);
  await countBonds(12);
  const chemistry = await lineGeometry(canvas);
  await tool("Arrow");
  await drag([253, 350], [707, 350]);
  await page.getByRole("status").getByText("Reaction step linked", { exact: true }).waitFor();
  await tool("Select");

  const diagrams = canvas.locator("[data-svg-artwork]");
  for (const [name, fill, x] of [["Reactant trace", "#DDECE9", 470], ["Product trace", "#F3DFBE", 550]]) {
    const transfer = await page.evaluateHandle(({ name, fill }) => {
      const svg = '<svg xmlns="http://www.w3.org/2000/svg" width="100" height="60">' +
        '<rect width="100" height="60" rx="3" fill="' + fill + '"/>' +
        '<text x="6" y="17" font-size="10">' + name + '</text>' +
        '<path d="M6 46 L23 37 37 46 67 28 94 38" fill="none" stroke="#303D42" stroke-width="1.2"/></svg>';
      const data = new DataTransfer();
      data.items.add(new File([svg], "trace.svg", { type: "image/svg+xml" }));
      return data;
    }, { name, fill });
    const [clientX, clientY] = await point([x, 260]);
    await canvas.dispatchEvent("drop", { dataTransfer: transfer, clientX, clientY });
    await diagrams.getByText(name, { exact: true }).waitFor();
  }
  const rear = diagrams.filter({ hasText: "Reactant trace" });
  const front = diagrams.filter({ hasText: "Product trace" });
  const [rearId, frontId] = await Promise.all([rear.getAttribute("data-svg-artwork"), front.getAttribute("data-svg-artwork")]);
  const overlap = [510, 260];
  const selectedAt = id => page.waitForFunction(id => {
    const artwork = document.querySelector('svg.canvas [data-svg-artwork="' + id + '"] svg');
    const frame = document.querySelector("svg.canvas [data-transform-frame] polygon");
    if (!artwork || !frame) return false;
    const a = artwork.getBoundingClientRect(), b = frame.getBoundingClientRect();
    return Math.abs(a.x + a.width / 2 - b.x - b.width / 2) < 0.5 &&
           Math.abs(a.y + a.height / 2 - b.y - b.height / 2) < 0.5;
  }, id);
  await click(1040, 470);
  await click(...overlap);
  await selectedAt(frontId);

  const chooseRear = async () => {
    await page.mouse.click(...await point(overlap), { button: "right" });
    const menu = page.getByRole("menu", { name: "Drawing object options" });
    const choices = menu.getByRole("menuitemradio", { name: "SVG artwork" });
    await choices.nth(1).waitFor();
    assert.deepEqual(await choices.evaluateAll(buttons => buttons.map(button => button.dataset.targetId)), [frontId, rearId]);
    await choices.nth(1).click();
    await menu.getByRole("menuitem", { name: "Select this item" }).click();
    await selectedAt(rearId);
  };
  await chooseRear();
  await click(...overlap);
  await selectedAt(frontId);
  await chooseRear();
  const original = await rear.getAttribute("transform");
  const stationary = await front.getAttribute("transform");
  await drag(overlap, [409, 191]);
  await page.waitForFunction(([id, before]) =>
    document.querySelector('[data-svg-artwork="' + id + '"]')?.getAttribute("transform") !== before, [rearId, original]);
  const moved = await rear.getAttribute("transform");
  assert.notEqual(moved, original);
  assert.equal(await front.getAttribute("transform"), stationary);
  assert.deepEqual(await lineGeometry(canvas), chemistry);
  const waitForDiagram = transform => page.waitForFunction(([id, expected]) =>
    document.querySelector('[data-svg-artwork="' + id + '"]')?.getAttribute("transform") === expected, [rearId, transform]);
  await canvas.press("ControlOrMeta+z");
  await waitForDiagram(original);
  await canvas.press("ControlOrMeta+Shift+z");
  await waitForDiagram(moved);
  await click(1040, 470);
  await screenshot(page, "rearranged-reaction-diagrams.png");

  const file = tools.getByText("File", { exact: true });
  await file.click();
  const [saved] = await Promise.all([page.waitForEvent("download"), tool("Save SVG")]);
  const buffer = await readFile(await saved.path());
  await file.click();
  await tool("New drawing");
  await countBonds(0);
  await file.click();
  await tools.locator("input[type=file]").setInputFiles({ name: "reaction-diagrams.svg", mimeType: "image/svg+xml", buffer });
  await countBonds(12);
  await waitForDiagram(moved);
  assert.equal(await front.getAttribute("transform"), stationary);
  await file.click();
  await tools.getByLabel("Export format").selectOption("smiles");
  const [smiles] = await Promise.all([page.waitForEvent("download"), tool("Save SMILES")]);
  assert.equal((await readFile(await smiles.path(), "utf8")).trim(), "c1ccccc1>>C1CCCCC1");
});

test("send a backdrop behind a filled fused ring and reopen its layer", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  await tool("Benzene");
  await click(400, 350);
  await tool("5-ring");
  await drag([410, 319], [410, 286]);
  await countBonds(10);
  const chemistry = await lineGeometry(canvas);
  await tool("Ring fill");
  await fillColour(tools, "#E1ECF3");
  await click(400, 350);
  await canvas.locator("[data-ring-fill]").first().waitFor();
  await tool("Select");

  const transfer = await page.evaluateHandle(() => {
    const svg = '<svg xmlns="http://www.w3.org/2000/svg" width="142" height="95"><rect width="142" height="95" rx="4" fill="#F6EACF"/></svg>';
    const data = new DataTransfer();
    data.items.add(new File([svg], "panel.svg", { type: "image/svg+xml" }));
    return data;
  });
  const [clientX, clientY] = await point([400, 325]);
  await canvas.dispatchEvent("drop", { dataTransfer: transfer, clientX, clientY });
  const panel = canvas.locator("[data-svg-artwork]");
  await panel.waitFor();

  const checkLayer = (behind, selector = "[data-svg-artwork]") => page.waitForFunction(([behind, selector]) => {
    const root = document.querySelector('svg.canvas [shape-rendering="geometricPrecision"]');
    const backdrop = root?.querySelector(selector);
    const fill = root?.querySelector("[data-ring-fill]");
    const bond = root?.querySelector("[data-bond]");
    if (!backdrop || !fill || !bond) return false;
    const follows = Node.DOCUMENT_POSITION_FOLLOWING;
    return Boolean(backdrop.compareDocumentPosition(fill) & follows) === behind &&
           Boolean(backdrop.compareDocumentPosition(bond) & follows) === behind;
  }, [behind, selector]);
  await checkLayer(false);
  const paintedHover = canvas.locator("[data-painted-ring-hover]");
  await page.mouse.move(...await point([400, 350]));
  assert.equal(await paintedHover.count(), 0);

  const moveLayer = async label => {
    await page.mouse.click(...await point([499, 361]), { button: "right" });
    const menu = page.getByRole("menu", { name: "Drawing object options" });
    await menu.getByRole("menuitem", { name: label, exact: true }).click();
  };
  await moveLayer("Send to back");
  await checkLayer(true);
  await page.mouse.move(...await point([400, 350]));
  await paintedHover.waitFor();
  await canvas.press("ControlOrMeta+z");
  await checkLayer(false);
  await canvas.press("ControlOrMeta+Shift+z");
  await checkLayer(true);
  await moveLayer("Bring to front");
  await checkLayer(false);
  await canvas.press("ControlOrMeta+z");
  await checkLayer(true);
  await click(790, 480);
  const bond = canvas.locator("[data-bond] line").first();
  const midpoint = await bond.evaluate(line => {
    const point = line.getPointAtLength(line.getTotalLength() / 2).matrixTransform(line.getScreenCTM());
    return [point.x, point.y];
  });
  await page.mouse.move(...midpoint);
  await canvas.press("Enter");
  const bondEditor = page.getByRole("dialog", { name: "Edit bond", exact: true });
  await bondEditor.waitFor();
  await page.keyboard.press("Escape");
  await bondEditor.waitFor({ state: "detached" });
  assert.deepEqual(await lineGeometry(canvas), chemistry);
  await click(900, 480);

  await canvas.press("ControlOrMeta+a");
  await canvas.press("ControlOrMeta+g");
  const group = canvas.locator('g[data-group-id]').filter({ has: page.locator("[data-svg-artwork]") });
  await group.waitFor();
  await checkLayer(true);
  await group.locator("[data-ring-fill]").waitFor();
  const panelBefore = await panel.getAttribute("transform");
  const panelOrigin = () => panel.evaluate(node => {
    const { e, f } = node.transform.baseVal.getItem(0).matrix;
    return [e, f];
  });
  const origin = await panelOrigin();
  const move = [88, 68];
  await drag([499, 361], [499 + move[0], 361 + move[1]]);
  await page.waitForFunction(before =>
    document.querySelector("svg.canvas [data-svg-artwork]")?.getAttribute("transform") !== before, panelBefore);
  await checkLayer(true);
  const translated = await lineGeometry(canvas);
  const zoomedOffset = [translated[0][0] - chemistry[0][0], translated[0][1] - chemistry[0][1]];
  const panelOffset = (await panelOrigin()).map((value, axis) => value - origin[axis]);
  assert.ok(zoomedOffset[0] > 10 && zoomedOffset[1] > 10);
  for (const axis of [0, 1]) near(panelOffset[axis], zoomedOffset[axis], 0.01);
  for (let i = 0; i < chemistry.length; i++) {
    translated[i].forEach((value, axis) => near(value - chemistry[i][axis], zoomedOffset[axis % 2], 0.01));
  }
  await canvas.press("ControlOrMeta+z");
  await page.waitForFunction(before =>
    document.querySelector("svg.canvas [data-svg-artwork]")?.getAttribute("transform") === before, panelBefore);
  await checkLayer(true);
  await group.locator("[data-ring-fill]").waitFor();
  await click(900, 480);
  await screenshot(page, "filled-fused-ring-with-backdrop.png");

  const file = tools.getByText("File", { exact: true });
  for (const [format, label, selector] of [["svg", "SVG", "[data-svg-artwork]"],
                                           ["cdxml", "CDXML", "[data-shape]"],
                                           ["cdx", "CDX", "[data-shape]"]]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [saved] = await Promise.all([page.waitForEvent("download"), tool("Save " + label)]);
    const name = "fused-ring-backdrop." + format;
    const buffer = await readFile(await saved.path());
    const artifacts = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (artifacts) await saved.saveAs(resolve(artifacts, name));
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(10);
    await checkLayer(true, selector);
    await canvas.locator('g[data-group-id]').filter({ has: page.locator(selector) })
      .locator("[data-ring-fill]").waitFor();
  }
});

async function checkVectorClipExport(t, { fixture, filename, sourceSelector, clipCount, fillColours, minimumColours = 0 }) {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const source = await readFile(new URL(`../fixtures/transfer/${fixture}`, import.meta.url), "utf8");
  await tool("Benzene");
  await click(290, 320);
  await countBonds(6);
  const drawn = await lineGeometry(canvas);
  await tool("Select");
  const [clientX, clientY] = await point([600, 320]);
  const dataTransfer = await page.evaluateHandle(({ source, fixture }) => {
    const transfer = new DataTransfer();
    transfer.items.add(new File([source], fixture, { type: "image/svg+xml" }));
    return transfer;
  }, { source, fixture });
  await canvas.dispatchEvent("drop", { dataTransfer, clientX, clientY });
  const figure = canvas.locator("[data-svg-artwork]");
  await figure.locator(sourceSelector).first().waitFor({ state: "attached" });
  assert.deepEqual(await lineGeometry(canvas), drawn);
  await click(950, 600);
  const file = tools.getByText("File", { exact: true });
  const save = async format => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    await page.getByRole("status").getByText("Drawing exported", { exact: true }).waitFor();
    const artifacts = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (artifacts) await download.saveAs(resolve(artifacts, `${filename}.${format}`));
    return readFile(await download.path());
  };
  const emf = emfRecords(await save("emf"));
  assert.equal(emf.filter(record => record.kind === 67).length, clipCount);
  const colours = emf.filter(record => record.kind === 39).map(record => record.bytes.readUInt32LE(16));
  assert.ok(fillColours.every(colour => colours.includes(colour)), "Cropped fills remain vector brushes");
  assert.ok(new Set(colours).size >= minimumColours);
  assert.equal(emf.filter(record => [81, 114].includes(record.kind)).length, 0);
  const buffer = await save("svg");
  await file.click();
  await tool("New drawing");
  await countBonds(0);
  await file.click();
  await tools.locator("input[type=file]").setInputFiles({ name: "clipped.svg", mimeType: "image/svg+xml", buffer });
  await countBonds(6);
  await figure.locator(sourceSelector).first().waitFor({ state: "attached" });
}

test("export object-relative clipping as vectors beside editable chemistry", t => checkVectorClipExport(t, {
  fixture: "bounds-clipped-svg.svg", filename: "Benzene with a clipped vector figure",
  sourceSelector: "clipPath[clipPathUnits=objectBoundingBox]", clipCount: 3, fillColours: [0x887d40, 0x247cad],
}));

test("export reused and nested clipping outlines as vectors beside editable chemistry", t => checkVectorClipExport(t, {
  fixture: "reused-clip.svg", filename: "Benzene with a reused vector clip",
  sourceSelector: "clipPath[clip-path] use[clip-path]", clipCount: 2, fillColours: [0x887d40],
}));

test("export clipped linear gradients as vector fills beside editable chemistry", t => checkVectorClipExport(t, {
  fixture: "linear-gradient-artwork.svg", filename: "Benzene with gradient artwork",
  sourceSelector: "linearGradient[href]", clipCount: 2, fillColours: [0x887d40], minimumColours: 35,
}));

test("retain a dropped SVG stylesheet’s appearance in editable SVG and EMF", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const name = "stylesheet-chart";
  const original = await readFile(new URL(`../fixtures/transfer/${name}.svg`, import.meta.url), "utf8");
  await tool("Benzene");
  await click(285, 315);
  await countBonds(6);
  await tool("Select");
  const [clientX, clientY] = await point([630, 315]);
  const dataTransfer = await page.evaluateHandle(({ name, original }) => {
    const transfer = new DataTransfer();
    transfer.items.add(new File([original], `${name}.svg`, { type: "image/svg+xml" }));
    return transfer;
  }, { name, original });
  await canvas.dispatchEvent("drop", { dataTransfer, clientX, clientY });
  const artwork = canvas.locator("[data-svg-artwork] svg");
  await artwork.waitFor();
  assert.equal(await artwork.locator("style, [class]").count(), 0);
  assert.equal(await artwork.locator("path[stroke='#21773f']").count(), 1);
  const portable = await artwork.evaluate(element => new XMLSerializer().serializeToString(element));
  const changed = await page.evaluate(async ([source, portable]) => {
    async function pixels(svg) {
      const image = new Image();
      image.src = "data:image/svg+xml;charset=utf-8," + encodeURIComponent(svg);
      await image.decode();
      const surface = document.createElement("canvas");
      surface.width = 496;
      surface.height = 288;
      const ctx = surface.getContext("2d");
      ctx.drawImage(image, 0, 0, surface.width, surface.height);
      return ctx.getImageData(0, 0, surface.width, surface.height).data;
    }
    const [before, after] = await Promise.all([pixels(source), pixels(portable)]);
    return before.reduce((count, value, index) => count + Number(value !== after[index]), 0);
  }, [original, portable]);
  assert.equal(changed, 0);
  await click(970, 580);

  const file = tools.getByText("File", { exact: true });
  async function save(format) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    await page.getByRole("status").getByText("Drawing exported", { exact: true }).waitFor();
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `${name}.${format}`));
    return readFile(await download.path());
  }
  const emf = emfRecords(await save("emf"));
  const brushes = emf.filter(record => record.kind === 39).map(record => record.bytes.readUInt32LE(16));
  assert.ok(brushes.includes(0xf3ece1) && brushes.includes(0x3844e5));
  assert.ok(new Set(brushes).size > 20, "The gradient remains vector artwork");
  assert.equal(emf.filter(record => [81, 114].includes(record.kind)).length, 0);
  const buffer = await save("svg");
  await file.click();
  await tool("New drawing");
  await countBonds(0);
  await file.click();
  await tools.locator("input[type=file]").setInputFiles({ name: "styled-chart.svg", mimeType: "image/svg+xml", buffer });
  await countBonds(6);
  await artwork.locator("path[stroke='#21773f']").waitFor({ state: "attached" });
  assert.equal(await artwork.locator("linearGradient stop[stop-color]").count(), 2);
});

test("preserve a sliced image crop when saving and copying an editable SVG", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const source = await readFile(new URL("../fixtures/transfer/clipped-raster-artwork.svg", import.meta.url), "utf8");
  await tool("Benzene");
  await click(270, 290);
  await countBonds(6);
  const bonds = await lineGeometry(canvas);
  const [clientX, clientY] = await point([510, 300]);
  const dataTransfer = await page.evaluateHandle(source => {
    const transfer = new DataTransfer();
    transfer.items.add(new File([source], "clipped-raster-artwork.svg", { type: "image/svg+xml" }));
    return transfer;
  }, source);
  await tool("Select");
  await canvas.dispatchEvent("drop", { dataTransfer, clientX, clientY });
  const nested = canvas.locator("[data-svg-artwork]");
  await nested.locator("image[clip-path]").waitFor();
  await click(950, 600);
  assert.deepEqual(await lineGeometry(canvas), bonds);

  const file = tools.getByText("File", { exact: true });
  await file.click();
  const [download] = await Promise.all([page.waitForEvent("download"), tool("Save SVG")]);
  const buffer = await readFile(await download.path());
  const filename = "Clipped diagram and benzene.svg";
  const artifacts = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (artifacts) await download.saveAs(resolve(artifacts, filename));
  const check = data => {
    const svg = new DOMParser().parseFromString(data, "image/svg+xml");
    const image = svg.getElementsByTagName("image").item(0);
    assert.equal(image.getAttribute("preserveAspectRatio"), "xMidYMid slice");
    assert.equal(image.hasAttribute("clip-path"), false);
    assert.equal(image.parentNode.nodeName, "g");
    assert.match(image.parentNode.getAttribute("clip-path"), /^url\(#.+\)$/);
    assert.match(image.getAttribute("xlink:href"), /^data:image\/png;base64,/);
    assert.ok(svg.getElementsByTagName("line").length >= 6);
    assert.equal(svg.getElementsByTagName("path").length, 1);
  };
  check(buffer.toString());
  const pixels = await page.evaluate(async source => {
    const doc = new DOMParser().parseFromString(source, "image/svg+xml");
    doc.querySelector("metadata").remove();
    const render = async () => {
      const encoded = new XMLSerializer().serializeToString(doc);
      const image = new Image();
      image.src = "data:image/svg+xml;charset=utf-8," + encodeURIComponent(encoded);
      await image.decode();
      const surface = document.createElement("canvas");
      surface.width = 780;
      surface.height = 360;
      const ctx = surface.getContext("2d");
      ctx.drawImage(image, 0, 0, surface.width, surface.height);
      return ctx.getImageData(0, 0, surface.width, surface.height).data;
    };
    const exported = await render();
    const wrapper = doc.querySelector("g[clip-path]");
    const image = wrapper.firstElementChild;
    image.setAttribute("clip-path", wrapper.getAttribute("clip-path"));
    wrapper.replaceWith(image);
    const original = await render();
    let differing = 0;
    let painted = 0;
    for (let offset = 0; offset < original.length; offset += 4) {
      if (original[offset + 3] > 0) painted++;
      if ([0, 1, 2, 3].some(channel => original[offset + channel] !== exported[offset + channel])) differing++;
    }
    return { painted, differing };
  }, buffer.toString());
  assert.ok(pixels.painted > 2000);
  assert.equal(pixels.differing, 0);

  await page.context().grantPermissions(["clipboard-read", "clipboard-write"]);
  await file.click();
  await tool("Copy vector artwork");
  await page.getByRole("status").getByText(/SVG (artwork|link) copied/).waitFor();
  const copied = await page.evaluate(() => navigator.clipboard.readText());
  assert.match(copied, /^data:image\/svg\+xml;base64,/);
  assert.deepEqual(Buffer.from(copied.split(",")[1], "base64"), buffer);
  await file.click();
  await tool("New drawing");
  await countBonds(0);
  await file.click();
  await tools.locator("input[type=file]").setInputFiles({ name: filename, mimeType: "image/svg+xml", buffer });
  await countBonds(6);
  await nested.locator("image[clip-path]").waitFor();
  await file.click();
  await tool("New drawing");
  await countBonds(0);
  await canvas.evaluate((element, text) => {
    const clipboardData = new DataTransfer();
    clipboardData.setData("text/plain", text);
    element.dispatchEvent(new ClipboardEvent("paste", { clipboardData, bubbles: true, cancelable: true }));
  }, copied);
  await countBonds(6);
  await nested.locator("image[clip-path]").waitFor();
});

test("paste SVG clipboard representations and retain independent files in a drop", async t => {
  const { page, canvas, point } = await drawing(t);
  const svg = '<svg xmlns="http://www.w3.org/2000/svg" width="36" height="25"><rect width="32" height="20" fill="#3b7e88"/></svg>';
  const png = [...await readFile(new URL("../fixtures/transfer/transparent-artwork.png", import.meta.url))];
  const vector = canvas.locator("[data-svg-artwork]");
  const raster = canvas.locator("[data-raster-artwork]");
  const count = async (selector, expected) => page.waitForFunction(({ selector, expected }) =>
    document.querySelectorAll("svg.canvas " + selector).length === expected, { selector, expected });
  const paste = async formats => canvas.evaluate((element, { formats, png }) => {
    const clipboardData = new DataTransfer();
    for (const [type, text] of Object.entries(formats)) clipboardData.setData(type, text);
    clipboardData.items.add(new File([new Uint8Array(png)], "preview.png", { type: "image/png" }));
    element.dispatchEvent(new ClipboardEvent("paste", { clipboardData, bubbles: true, cancelable: true }));
  }, { formats, png });
  for (const [index, formats] of [
    { "image/svg+xml": svg },
    { "text/html": '<p>Chart</p><img src="/unused-clipboard-image.svg">' + svg, "text/plain": "Chart" },
    { "text/html": `<p><img src="data:image/svg+xml;charset=utf-8,${encodeURIComponent(svg)}"></p>` },
  ].entries()) {
    await paste(formats);
    await count("[data-svg-artwork]", index + 1);
    assert.equal(await raster.count(), 0);
  }
  assert.deepEqual(await vector.locator("rect").evaluateAll(rects => rects.map(rect => rect.getAttribute("fill"))),
    ["#3b7e88", "#3b7e88", "#3b7e88"]);
  assert.ok(!(await page.evaluate(() => performance.getEntriesByType("resource")
    .some(entry => entry.name.endsWith("/unused-clipboard-image.svg")))));
  await paste({ "text/plain": "data:image/svg+xml;base64,%%%invalid%%%" });
  await count("[data-raster-artwork]", 1);
  await page.getByRole("status").getByText(/Could not read the SVG/).waitFor();
  assert.equal(await vector.count(), 3);

  const [clientX, clientY] = await point([440, 340]);
  await canvas.evaluate((element, { svg, png, clientX, clientY }) => {
    const dataTransfer = new DataTransfer();
    dataTransfer.setData("text/plain", svg);
    dataTransfer.items.add(new File([svg], "chart.svg", { type: "image/svg+xml" }));
    dataTransfer.items.add(new File([new Uint8Array(png)], "picture.png", { type: "image/png" }));
    element.dispatchEvent(new DragEvent("drop", { dataTransfer, bubbles: true, cancelable: true, clientX, clientY }));
  }, { svg, png, clientX, clientY });
  await count("[data-svg-artwork]", 4);
  await count("[data-raster-artwork]", 2);
});

test("a mixed file import keeps the readable files together and reports the skipped names", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const status = page.getByRole("status");
  const vector = canvas.locator("[data-svg-artwork]");
  const raster = canvas.locator("[data-raster-artwork]");
  const molecule = { name: "paused-ethanol.smi", mimeType: "text/plain", buffer: Buffer.from("CCO\n") };
  const bad = { name: "broken.png", mimeType: "image/png", buffer: Buffer.from("not a PNG") };
  const brokenXML = { name: "truncated.cdxml", mimeType: "application/xml", buffer: Buffer.from("<CDXML><page") };
  const chart = { name: "chart.svg", mimeType: "image/svg+xml",
    buffer: Buffer.from('<svg xmlns="http://www.w3.org/2000/svg" width="36" height="25"><rect width="32" height="20" fill="#3b7e88"/></svg>') };
  const photo = { name: "picture.png", mimeType: "image/png",
    buffer: await readFile(new URL("../fixtures/transfer/transparent-artwork.png", import.meta.url)) };
  const drop = async files => {
    const [clientX, clientY] = await point([825, 385]);
    await canvas.evaluate((element, { files, clientX, clientY }) => {
      const dataTransfer = new DataTransfer();
      for (const { name, mimeType, bytes } of files) {
        dataTransfer.items.add(new File([new Uint8Array(bytes)], name, { type: mimeType }));
      }
      element.dispatchEvent(new DragEvent("drop", { dataTransfer, bubbles: true, cancelable: true, clientX, clientY }));
    }, { files: files.map(({ name, mimeType, buffer }) => ({ name, mimeType, bytes: [...buffer] })), clientX, clientY });
  };
  await tool("Benzene");
  await click(245, 235);
  await countBonds(6);
  const startingBonds = await lineGeometry(canvas);
  const { pending, finish } = await pauseFileReads(page);
  await drop([molecule, bad, brokenXML, chart, photo]);
  await pending(molecule.name);
  assert.equal(await vector.count() + await raster.count(), 0);
  assert.deepEqual(await lineGeometry(canvas), startingBonds);
  await finish(molecule.name);
  const completion = status.getByText(/Structure inserted|Could not drop drawing/);
  await completion.waitFor();
  assert.match(await completion.textContent(), /Structure inserted · Skipped broken\.png, truncated\.cdxml/);

  const check = async () => {
    await countBonds(8);
    await vector.waitFor();
    await raster.waitFor();
    const label = canvas.getByText(/^(OH|HO)$/, { exact: true });
    await label.waitFor();
    const [a, b, c] = await Promise.all([label.boundingBox(), vector.boundingBox(), raster.boundingBox()]);
    assert.ok(a.x + a.width < b.x && b.x + b.width < c.x, "Readable files retain their drop order");
  };
  await check();
  await screenshot(page, "mixed-file-drop.png");
  const placedBonds = await lineGeometry(canvas);
  assert.deepEqual(placedBonds.slice(0, startingBonds.length), startingBonds);
  await drop([bad, brokenXML]);
  await status.getByText(/Could not drop drawing.*broken\.png.*truncated\.cdxml/).waitFor();
  assert.deepEqual(await lineGeometry(canvas), placedBonds);
  await canvas.press("ControlOrMeta+z");
  await countBonds(6);
  assert.equal(await vector.count() + await raster.count(), 0);
  await canvas.press("ControlOrMeta+Shift+z");
  await check();

  const file = tools.getByText("File", { exact: true });
  const previewImport = async () => {
    await file.click();
    const [chooser] = await Promise.all([page.waitForEvent("filechooser"), tool("Import…")]);
    await chooser.setFiles([bad, chart]);
    await status.getByText(/Click or press Enter to place.*Skipped broken\.png/).waitFor();
    await page.waitForFunction(() => document.querySelectorAll("svg.canvas [data-svg-artwork]").length === 2);
  };
  await previewImport();
  await canvas.press("Escape");
  await vector.nth(1).waitFor({ state: "detached" });
  await check();
  await previewImport();
  await canvas.press("Enter");
  await status.getByText(/Placed imported drawing.*Skipped broken\.png/).waitFor();
  assert.equal(await vector.count(), 2);
  await canvas.press("ControlOrMeta+z");
  await vector.nth(1).waitFor({ state: "detached" });
  await check();

  const save = format => saveChainFixture(page, tools, "mixed-import", format);
  assert.deepEqual((await save("smiles")).buffer.toString().trim().split(".").sort(), ["CCO", "c1ccccc1"]);
  const svg = await save("svg");
  const exported = new DOMParser().parseFromString(svg.buffer.toString(), "image/svg+xml");
  assert.equal(exported.getElementsByTagName("image").length, 1);
  assert.ok(Array.from(exported.getElementsByTagName("rect")).some(rect => rect.getAttribute("fill") === "#3b7e88"));

  await file.click();
  const [download] = await Promise.all([page.waitForEvent("download"), tool("Save editable drawing")]);
  const saved = await readFile(await download.path());
  assert.ok(!saved.toString().includes("broken.png"));
  assert.ok(!saved.toString().includes("truncated.cdxml"));
  for (const input of [{ name: "mixed-import.molsketch", mimeType: "text/plain", buffer: saved }, svg]) {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(input);
    await status.getByText(`Opened ${input.name}`, { exact: false }).waitFor();
    await check();
  }
});

test("paste native ChemDraw text ahead of its graphics previews", async t => {
  const { page, canvas, tools, tool, countBonds } = await drawing(t);
  const route = await readFile(new URL("../fixtures/native/clipboard-route.cdxml", import.meta.url), "utf8");
  const png = [...await readFile(new URL("../fixtures/transfer/transparent-artwork.png", import.meta.url))];
  const preview = '<svg xmlns="http://www.w3.org/2000/svg" width="40" height="25"><rect width="38" height="23" fill="#3b7e88"/></svg>';
  const raster = canvas.locator("[data-raster-artwork]");
  const vector = canvas.locator("[data-svg-artwork]");
  const paste = async (text, svgFile = false) => canvas.evaluate((element, { text, preview, png, svgFile }) => {
    const clipboardData = new DataTransfer();
    clipboardData.setData("text/plain", text);
    clipboardData.setData("text/html", preview);
    clipboardData.items.add(new File([new Uint8Array(png)], "preview.png", { type: "image/png" }));
    if (svgFile) clipboardData.items.add(new File([preview], "preview.svg", { type: "image/svg+xml" }));
    element.dispatchEvent(new ClipboardEvent("paste", { clipboardData, bubbles: true, cancelable: true }));
  }, { text, preview, png, svgFile });
  const identity = [
    "C1CCCCC1>>O=C1CCCCC1",
    "O=C1CCCCC1>>OC1CCCCC1",
    "OC1CCCCC1>>C1=CCCCC1",
    "C1=CCCCC1>>O=C1CCCCC1",
    "C1=[CH:1]CCCC1>>Br[CH:1]1CCCCC1",
  ].join("\n");
  const save = format => saveChainFixture(page, tools, "pasted-native-reaction", format);
  const check = async () => {
    await countBonds(33);
    for (const caption of ["Ring reduction", "Side product", "Starting material"]) {
      await canvas.getByText(caption, { exact: true }).waitFor();
    }
    assert.equal(await raster.count() + await vector.count(), 0);
    assert.equal((await save("smiles")).buffer.toString().trim(), identity);
    const strokes = await canvas.locator("[data-bond] line").evaluateAll(lines =>
      lines.map(line => Number(line.getAttribute("stroke-width"))));
    assert.ok(strokes.some(width => Math.abs(width - 1.45) < 0.001));
    assert.ok(strokes.some(width => Math.abs(width - 1.7) < 0.001));
  };

  await paste(route, true);
  await check();
  await canvas.press("ControlOrMeta+z");
  await countBonds(0);
  await canvas.press("ControlOrMeta+Shift+z");
  await check();
  const cdxml = await save("cdxml");
  const tree = new DOMParser().parseFromString(cdxml.buffer.toString(), "application/xml");
  const steps = Array.from(tree.getElementsByTagName("scheme"))
    .flatMap(scheme => Array.from(scheme.getElementsByTagName("step")));
  assert.equal(steps.length, 5);
  const maps = steps.filter(step => step.hasAttribute("ReactionStepAtomMap"));
  assert.equal(maps.length, 1);
  assert.equal(maps[0].getAttribute("ReactionStepAtomMap").trim().split(/\s+/).length, 2);
  const file = tools.getByText("File", { exact: true });
  for (const download of [cdxml, await save("cdx")]) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(download);
    await check();
  }

  await paste("<CDXML><page");
  await vector.waitFor();
  await page.getByRole("status").getByText(/Could not read the CDXML/).waitFor();
  assert.equal(await raster.count(), 0);
  await countBonds(33);
});

test("embed images from Import, drop and paste and retain them in SVG", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const images = canvas.locator("image[data-raster-artwork]");
  const file = tools.getByText("File", { exact: true });
  const asset = name => readFile(new URL("../fixtures/transfer/" + name, import.meta.url));
  const payload = async (name, mimeType) => ({ name, mimeType, buffer: await asset(name) });
  const [png, webp, jpeg, gif] = await Promise.all([
    payload("transparent-artwork.png", "image/png"),
    payload("transparent-artwork.webp", "image/webp"),
    payload("placed-artwork.jpg", "image/jpeg"),
    payload("offset-animation.gif", "image/gif"),
  ]);
  const asTransfer = async ({ name, mimeType, buffer }) => page.evaluateHandle(({ name, mimeType, bytes }) => {
    const transfer = new DataTransfer();
    transfer.items.add(new File([new Uint8Array(bytes)], name, { type: mimeType }));
    return transfer;
  }, { name, mimeType, bytes: [...buffer] });
  await tool("Benzene");
  await click(300, 280);
  await countBonds(6);
  const bonds = await lineGeometry(canvas);
  await file.click();
  const [chooser] = await Promise.all([page.waitForEvent("filechooser"), tool("Import…")]);
  assert.equal(chooser.isMultiple(), true);
  await chooser.setFiles(png);
  await images.first().waitFor();
  await page.keyboard.press("Escape");
  await images.first().waitFor({ state: "detached" });
  assert.deepEqual(await lineGeometry(canvas), bonds);
  await file.click();
  const [again] = await Promise.all([page.waitForEvent("filechooser"), tool("Import…")]);
  await again.setFiles(png);
  await images.first().waitFor();
  await click(550, 245);
  await tools.getByRole("button", { name: "Select", exact: true, pressed: true }).waitFor();
  const artwork = async (index, { mimeType, buffer }, [width, height] = [64, 41]) => {
    const image = images.nth(index);
    await image.waitFor();
    assert.equal(await image.getAttribute("width"), String(width));
    assert.equal(await image.getAttribute("height"), String(height));
    assert.equal(await image.getAttribute("xlink:href"), `data:${mimeType};base64,${buffer.toString("base64")}`);
  };
  await artwork(0, png);

  const dropped = await asTransfer(webp);
  const [clientX, clientY] = await point([730, 245]);
  await canvas.dispatchEvent("drop", { dataTransfer: dropped, clientX, clientY });
  await artwork(1, webp);
  await page.mouse.move(...await point([900, 245]));
  const pasted = await asTransfer(jpeg);
  await canvas.evaluate((element, clipboardData) =>
    element.dispatchEvent(new ClipboardEvent("paste", { clipboardData, bubbles: true, cancelable: true })), pasted);
  await artwork(2, jpeg);
  await page.keyboard.press("ControlOrMeta+z");
  await images.nth(2).waitFor({ state: "detached" });
  await page.keyboard.press("ControlOrMeta+Shift+z");
  await artwork(2, jpeg);
  const gifTransfer = await asTransfer(gif);
  const [gifX, gifY] = await point([1090, 245]);
  await canvas.dispatchEvent("drop", { dataTransfer: gifTransfer, clientX: gifX, clientY: gifY });
  await artwork(3, gif, [20, 18]);
  const initialTransform = await images.first().getAttribute("transform");
  await click(550, 245);
  await canvas.press("BracketLeft");
  await page.waitForFunction(transform =>
    document.querySelector("svg.canvas image[data-raster-artwork]")?.getAttribute("transform") !== transform, initialTransform);
  assert.deepEqual(await lineGeometry(canvas), bonds);
  await screenshot(page, "raster-imports.png");

  const save = async name => {
    await file.click();
    const [download] = await Promise.all([page.waitForEvent("download"), tool(name)]);
    if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) {
      await download.saveAs(resolve(process.env.MOLSKETCH_BROWSER_ARTIFACTS, "embedded-" + download.suggestedFilename()));
    }
    return readFile(await download.path());
  };
  const svg = await save("Save SVG");
  const source = new DOMParser().parseFromString(svg.toString(), "image/svg+xml");
  assert.equal(source.getElementsByTagName("image").length, 4);
  assert.equal(source.getElementsByTagName("line").length, 9);
  const imgUrls = Array.from(source.getElementsByTagName("image"), img => img.getAttribute("xlink:href"));
  assert.equal(imgUrls.filter(url => url.startsWith("data:image/png;base64,")).length, 2);
  assert.ok(!imgUrls.some(url => url.startsWith("data:image/webp;base64,")));
  assert.ok(imgUrls.includes(`data:image/gif;base64,${gif.buffer.toString("base64")}`));
  await click(730, 245);
  await page.context().grantPermissions(["clipboard-read", "clipboard-write"]);
  await file.click();
  await tool("Copy vector artwork");
  await page.getByRole("status").getByText(/SVG (artwork|link) copied/).waitFor();
  const link = await page.evaluate(() => navigator.clipboard.readText());
  assert.match(link, /^data:image\/svg\+xml;base64,/);
  const copy = new DOMParser().parseFromString(Buffer.from(link.split(",")[1], "base64").toString(), "image/svg+xml");
  const copiedImages = copy.getElementsByTagName("image");
  assert.equal(copiedImages.length, 1);
  assert.match(copiedImages[0].getAttribute("xlink:href"), /^data:image\/png;base64,/);
  assert.equal(copy.getElementsByTagName("line").length, 0);
  assert.ok(copy.getElementById("molsketch").textContent.includes(webp.buffer.toString("base64")));
  const nativeDrawing = await save("Save editable drawing");
  await file.click();
  await tools.getByLabel("Export format").selectOption("emf");
  const [emf] = await Promise.all([page.waitForEvent("download"), tool("Save EMF")]);
  const emfPackets = emfRecords(await readFile(await emf.path()));
  assert.ok(emfPackets.some(({ kind }) => kind === 64));
  const blended = emfPackets.filter(({ kind }) => kind === 114);
  assert.equal(blended.length, 3);
  assert.equal(emfPackets.filter(({ kind }) => kind === 81).length, 1);
  assert.ok(blended.some(({ bytes }) => bytes.readUInt32LE(100) > 64 && bytes.readUInt32LE(104) > 41));
  const animation = blended.find(({ bytes }) => bytes.readUInt32LE(100) === 20 && bytes.readUInt32LE(104) === 18);
  assert.ok(animation);
  const animationPixel = animation.bytes.readUInt32LE(92) + 4 * (6 + (17 - 7) * 20);
  assert.deepEqual([...animation.bytes.subarray(animationPixel, animationPixel + 4)], [0, 0, 255, 255]);
  await page.getByRole("status").getByText("Drawing exported", { exact: true }).waitFor();
  if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) {
    await emf.saveAs(resolve(process.env.MOLSKETCH_BROWSER_ARTIFACTS, "embedded-structure.emf"));
  }
  await file.click();
  await tools.getByLabel("Export format").selectOption("cdxml");
  const [download] = await Promise.all([page.waitForEvent("download"), tool("Save CDXML")]);
  if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) {
    await download.saveAs(resolve(process.env.MOLSKETCH_BROWSER_ARTIFACTS, "embedded-structure.cdxml"));
  }
  await page.getByRole("status").getByText(/embedded artwork as dashed frames/).waitFor();
  const cdxml = new DOMParser().parseFromString(await readFile(await download.path(), "utf8"), "application/xml");
  assert.equal(Array.from(cdxml.getElementsByTagName("graphic")).filter(g =>
    g.getAttribute("GraphicType") === "Rectangle" && g.getAttribute("RectangleType").includes("Dashed")).length, 4);

  for (const [name, buffer] of [["embedded.molsketch", nativeDrawing], ["embedded.svg", svg]]) {
    await file.click();
    await tool("New drawing");
    await file.click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await artwork(0, png);
    await artwork(1, webp);
    await artwork(2, jpeg);
    await artwork(3, gif, [20, 18]);
    await countBonds(6);
  }
});

test("place, edit and export a vector math formula beside a molecule", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const formula = canvas.locator("[data-math-formula]");
  const latex = page.getByRole("textbox", { name: "LaTeX" });
  const initial = String.raw`k = \frac{k_{\mathrm B}T}{h}\exp\!\left(-\frac{\Delta G^{\ddagger}}{RT}\right)`;
  const changed = String.raw`\begin{aligned}\Delta G &= -RT\ln K \\ k &= \sqrt{k_1k_2}\end{aligned}`;
  const requests = [];
  page.on("request", request => {
    if (request.url().includes("formula-renderer.js")) requests.push(request.url());
  });
  await tool("Benzene");
  await click(325, 300);
  await countBonds(6);
  const bonds = await lineGeometry(canvas);
  assert.deepEqual(requests, []);

  await tools.getByLabel("More text tools").click();
  await tool("Math formula");
  await click(570, 300);
  await page.getByRole("dialog", { name: "Place math formula" }).waitFor();
  const panel = await latex.boundingBox();
  const [x, y] = await point([570, 300]);
  assert.ok(Math.abs(panel.x + panel.width / 2 - x) < 100);
  assert.ok(Math.abs(panel.y - y) < 60);
  await latex.fill(initial);
  await formula.waitFor({ timeout: 10000 });
  assert.ok(await formula.locator("path").count() > 12);
  assert.equal(requests.length, 1);
  await latex.press("Enter");
  await latex.waitFor({ state: "detached" });
  await page.keyboard.press("ControlOrMeta+z");
  await formula.waitFor({ state: "detached" });
  await page.keyboard.press("ControlOrMeta+Shift+z");
  await formula.waitFor();

  const before = await formula.boundingBox();
  await formula.dblclick({ force: true });
  assert.equal(await latex.inputValue(), initial);
  await latex.fill(String.raw`\unknownCommand`);
  await page.getByRole("alert").getByText(/undefined control sequence/i).waitFor();
  assert.equal(await formula.getAttribute("aria-label"), initial);
  await latex.press("Escape");
  await latex.waitFor({ state: "detached" });
  await formula.dblclick({ force: true });
  await latex.fill(changed);
  await page.getByRole("button", { name: "Apply", exact: true }).waitFor();
  await page.waitForFunction(tex => document.querySelector("[data-math-formula]")?.getAttribute("aria-label") === tex, changed);
  await page.mouse.click(...await point([840, 540]));
  await latex.waitFor({ state: "detached" });
  const after = await formula.boundingBox();
  assert.ok(Math.abs((before.x + before.width / 2) - (after.x + after.width / 2)) < 3);
  assert.deepEqual(await lineGeometry(canvas), bonds);

  const save = async (format, label) => {
    await file.click();
    if (format) await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(label)]);
    if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) {
      await download.saveAs(resolve(process.env.MOLSKETCH_BROWSER_ARTIFACTS, "formula-" + download.suggestedFilename()));
    }
    return readFile(await download.path());
  };
  await screenshot(page, "math-formula.png");
  const svg = await save(null, "Save SVG");
  const source = new DOMParser().parseFromString(svg.toString(), "image/svg+xml");
  assert.equal(source.getElementsByTagName("image").length, 0);
  assert.ok(source.getElementsByTagName("path").length > 10);
  const editable = await save(null, "Save editable drawing");
  const emf = emfRecords(await save("emf", "Save EMF"));
  assert.ok(emf.filter(({ kind }) => kind === 5).length > 50);
  assert.ok(emf.some(({ kind }) => kind === 62));
  assert.ok(!emf.some(({ kind }) => kind === 81 || kind === 114));
  const xml = await save("cdxml", "Save CDXML");
  await page.getByRole("status").getByText(/embedded artwork as dashed frames/).waitFor();
  assert.match(xml.toString(), /RectangleType="Dashed"/);
  for (const [name, buffer] of [["math.molsketch", editable], ["math.svg", svg]]) {
    await file.click();
    await tool("New drawing");
    await file.click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await formula.waitFor();
    await countBonds(6);
    await formula.dblclick({ force: true });
    assert.equal(await latex.inputValue(), changed);
    await latex.press("Escape");
  }
  await page.keyboard.press("ControlOrMeta+Shift+k");
  const commands = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = JSON.parse(await commands.getByLabel("Drawing snapshot").inputValue());
  const { id, tex } = snapshot.objects.find(object => object.kind === "math-formula");
  assert.equal(tex, changed);
  await commands.getByLabel("Command plan").fill(JSON.stringify({
    version: 1, base: snapshot.revision, commands: [{ op: "set-math-formula", id, tex: initial }],
  }));
  await commands.getByRole("button", { name: "Preview commands" }).click();
  await commands.getByRole("img", { name: "After commands" }).waitFor();
  await commands.getByRole("button", { name: "Apply commands" }).click();
  await commands.getByRole("button", { name: "Close drawing commands" }).click();
  assert.equal(await formula.getAttribute("aria-label"), initial);
  assert.equal(requests.length, 1);
});

test("a terminal atom pivots and an internal atom moves the molecule", async t => {
  const { page, canvas, tools, tool, point, countBonds } = await drawing(t);
  await tool("Bond");
  await page.mouse.move(...await point([235, 200]));
  await page.mouse.down();
  await page.mouse.move(...await point([271, 200]), { steps: 4 });
  await page.mouse.up();
  await countBonds(1);
  const [first] = await lineGeometry(canvas);
  await tool("Select");
  const [x, y] = await lineEnd(canvas, 0, 2);
  await page.mouse.move(x, y);
  await page.mouse.down();
  await page.mouse.move(x + 68, y + 54, { steps: 5 });
  await page.getByText("Bond length locked", { exact: false }).waitFor();
  const [pivoted] = await lineGeometry(canvas);
  near(bondLength(pivoted), bondLength(first));
  assert.deepEqual(pivoted.slice(0, 2), first.slice(0, 2));
  assert.ok(pivoted[3] > first[3]);
  await page.keyboard.down("Control");
  await page.mouse.move(x + 68, y + 60);
  await page.waitForFunction(y => document.querySelector("svg.canvas [data-bond] line").y2.baseVal.value !== y, pivoted[3]);
  near(bondLength((await lineGeometry(canvas))[0]), bondLength(first));
  await page.keyboard.up("Control");
  await page.keyboard.down("Alt");
  await page.waitForFunction(length => {
    const line = document.querySelector("svg.canvas [data-bond] line");
    return Math.hypot(line.x2.baseVal.value - line.x1.baseVal.value,
                      line.y2.baseVal.value - line.y1.baseVal.value) > 2 * length;
  }, bondLength(first));
  await page.keyboard.up("Alt");
  await page.getByText("Bond length locked", { exact: false }).waitFor();
  await screenshot(page, "bond-length-locked.png");
  await page.mouse.up();
  await tools.getByText("Edit", { exact: true }).click();
  await tools.getByRole("button", { name: "Undo", exact: true }).click();
  await page.waitForFunction(y => document.querySelector("svg.canvas [data-bond] line").y2.baseVal.value === y, first[3]);
  assert.deepEqual(await lineGeometry(canvas), [first]);

  await tool("Bond");
  const [mx, my] = await lineEnd(canvas, 0, 2);
  await page.mouse.move(mx, my);
  await page.mouse.down();
  await page.mouse.move(mx + 18, my - 31, { steps: 4 });
  await page.mouse.up();
  await countBonds(2);
  const before = await lineGeometry(canvas);
  await tool("Select");
  await page.mouse.move(mx, my);
  await page.mouse.down();
  await page.mouse.move(mx + 50, my + 40, { steps: 5 });
  await page.getByText("Moving the molecule", { exact: false }).waitFor();
  const moved = await lineGeometry(canvas);
  const [dx, dy] = [moved[0][0] - before[0][0], moved[0][1] - before[0][1]];
  assert.ok(dx > 0 && dy > 0);
  moved.forEach((line, i) => {
    near(bondLength(line), bondLength(before[i]));
    line.forEach((value, axis) => near(value - before[i][axis], axis % 2 ? dy : dx));
  });
  await page.mouse.up();
  await canvas.locator("[data-transform-frame]").waitFor();
});

test("drag a single bond locally and double-click to move its whole molecule", async t => {
  const { page, canvas, tool, click, drag, countBonds } = await drawing(t);
  const screenOffset = [24, -18];
  const grab = async (index, gesture) => {
    const [a, b] = await Promise.all([lineEnd(canvas, index, 1), lineEnd(canvas, index, 2)]);
    return gesture(a.map((value, i) => (value + b[i]) / 2));
  };
  const move = async index => grab(index, async ([x, y]) => {
    await page.mouse.move(x, y);
    await page.mouse.down();
    await page.mouse.move(x + screenOffset[0], y + screenOffset[1], { steps: 4 });
    await page.mouse.up();
  });
  const undo = async expected => {
    await canvas.press("Control+z");
    await page.waitForFunction(lines => {
      const actual = [...document.querySelectorAll("svg.canvas [data-bond] line")];
      return actual.length === lines.length && actual.every((line, i) =>
        ["x1", "y1", "x2", "y2"].every((key, j) => line[key].baseVal.value === lines[i][j]));
    }, expected);
  };
  await tool("Bond");
  await drag([220, 240], [256, 240]);
  await drag([256, 240], [287, 222]);
  await drag([287, 222], [318, 240]);
  await tool("Ring");
  await click(505, 270);
  await countBonds(9);
  const before = await lineGeometry(canvas);
  const drawingOffset = await canvas.locator("[data-bond] line").first().evaluate((line, [dx, dy]) => {
    const offset = new DOMPoint(dx, dy, 0, 0).matrixTransform(line.getScreenCTM().inverse());
    return [offset.x, offset.y];
  }, screenOffset);
  const checkShift = async movedCoordinates => {
    const after = await lineGeometry(canvas);
    before.forEach((line, index) => line.forEach((value, coordinate) => {
      const delta = movedCoordinates[index]?.includes(coordinate) ? drawingOffset[coordinate % 2] : 0;
      near(after[index][coordinate] - value, delta, 0.00005);
    }));
  };
  const both = [0, 1, 2, 3];
  const firstEnd = [0, 1];
  const secondEnd = [2, 3];

  await tool("Select");
  await move(0);
  await checkShift({ 0: both, 1: firstEnd });
  await undo(before);
  await click(680, 500);
  await move(1);
  await checkShift({ 0: secondEnd, 1: both, 2: firstEnd });
  await undo(before);

  await tool("Lasso");
  await grab(4, ([x, y]) => page.mouse.click(x, y));
  await move(4);
  await checkShift({ 3: secondEnd, 4: both, 5: firstEnd });
  await undo(before);
  await grab(4, ([x, y]) => page.mouse.dblclick(x, y));
  await canvas.locator("[data-transform-frame]").waitFor();
  await move(4);
  await checkShift({ 3: both, 4: both, 5: both, 6: both, 7: both, 8: both });
  await undo(before);
});

test("pivot terminal substituents without losing alkene or wedge stereochemistry", async t => {
  const { page, canvas, tools, tool, point, drag, click, countBonds } = await drawing(t);
  const mark = async (coordinate, key) => {
    await page.mouse.move(...await point(coordinate));
    await canvas.press(key);
  };
  await tool("Double bond");
  await drag([310, 290], [346, 290]);
  await countBonds(1);
  await tool("Bond");
  await drag([310, 290], [292, 259]);
  await drag([346, 290], [364, 321]);
  await drag([292, 259], [256, 259]);
  await drag([292, 259], [310, 228]);
  await countBonds(5);
  await tool("Select");
  await mark([256, 259], "Shift+c");
  await mark([310, 228], "o");
  await mark([364, 321], "f");
  await mark([301, 244], "w");
  await canvas.getByText("F", { exact: true }).waitFor();
  const save = async (format, name) => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && name) await download.saveAs(resolve(folder, name));
    return readFile(await download.path());
  };
  const identity = async () => (await save("smiles")).toString().trim();
  const before = await identity();
  assert.equal(before, "O[C@H](Cl)/C=C/F");
  const geometry = buffer => {
    const xml = new DOMParser().parseFromString(buffer.toString(), "application/xml");
    return {
      atoms: Array.from(xml.getElementsByTagName("n"), node => ({
        id: node.getAttribute("id"), element: Number(node.getAttribute("Element")),
        position: node.getAttribute("p").split(" ").map(Number),
      })),
      bonds: Array.from(xml.getElementsByTagName("b"), bond => [bond.getAttribute("B"), bond.getAttribute("E")]),
    };
  };
  const compare = (before, after, element) => {
    const distance = ([x, y], [u, v]) => Math.hypot(x - u, y - v);
    for (const [i, atom] of before.atoms.entries()) {
      assert.equal(after.atoms[i].id, atom.id);
      const moved = distance(atom.position, after.atoms[i].position);
      if (atom.element === element) assert.ok(moved > 2);
      else near(moved, 0, 0.00003);
    }
    assert.deepEqual(after.bonds, before.bonds);
    const atom = (drawing, id) => drawing.atoms.find(atom => atom.id === id).position;
    for (const [a, b] of before.bonds) {
      near(distance(atom(before, a), atom(before, b)), distance(atom(after, a), atom(after, b)), 0.00003);
    }
  };
  const original = geometry(await save("cdxml", "terminal-stereo-before.cdxml"));
  await screenshot(page, "terminal-stereo-before.png");
  const lip = page.getByText("Rotation limited by stereochemistry · Alt to reshape", { exact: true });
  await page.mouse.move(...await point([364, 321]));
  await page.mouse.down();
  await page.mouse.move(...await point([372, 264]), { steps: 4 });
  await lip.waitFor();
  const guarded = await lineGeometry(canvas);
  await page.keyboard.down("Alt");
  await page.getByText("Moving atom freely", { exact: true }).waitFor();
  assert.notDeepEqual(await lineGeometry(canvas), guarded);
  await page.keyboard.up("Alt");
  await lip.waitFor();
  assert.deepEqual(await lineGeometry(canvas), guarded);
  await page.mouse.up();
  assert.equal(await identity(), before, "dragging fluorine must preserve the alkene configuration");
  const fluorineMoved = geometry(await save("cdxml"));
  compare(original, fluorineMoved, 9);
  await canvas.press("Control+z");
  assert.deepEqual(geometry(await save("cdxml")), original);
  await canvas.press("Control+Shift+z");
  assert.equal(await identity(), before);
  await drag([256, 259], [326, 252]);
  assert.equal(await identity(), before, "dragging chlorine must preserve the adjacent stereocentre");
  compare(fluorineMoved, geometry(await save("cdxml")), 17);
  await click(730, 420);
  await screenshot(page, "terminal-stereo-after.png");
  const files = [];
  for (const format of ["cdxml", "cdx"]) {
    const name = `terminal-stereo.${format}`;
    files.push({ name, mimeType: "application/octet-stream", buffer: await save(format, name) });
  }
  for (const file of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(5);
    assert.equal(await identity(), before);
  }
});

test("preview and flip one alkene while preserving a neighbouring stereocentre", async t => {
  const { page, canvas, tools, countBonds } = await drawing(t);
  const fileMenu = tools.getByText("File", { exact: true });
  const open = async (name, buffer) => {
    await fileMenu.click();
    await tools.locator('input[type="file"]').setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(5);
  };
  const save = async (format, name) => {
    await fileMenu.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [file] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && name) await file.saveAs(resolve(folder, name));
    return readFile(await file.path());
  };
  const identity = async () => (await save("smiles")).toString().trim();
  const original = "O[C@H](Cl)/C=C/F", flipped = "O[C@H](Cl)/C=C\\F";
  await open("terminal-stereo.cdxml", await readFile(new URL("../fixtures/transfer/terminal-stereo.cdxml", import.meta.url)));
  assert.equal(await identity(), original);
  const controls = page.getByRole("group", { name: "Flip alkene geometry", exact: true });
  const start = async () => {
    const from = await lineEnd(canvas, 0, 1);
    const to = await lineEnd(canvas, 0, 2);
    await page.mouse.click(...from.map((value, i) => (value + to[i]) / 2), { button: "right" });
    await page.getByRole("menuitem", { name: "Flip alkene geometry…", exact: true }).click();
    await canvas.locator('[data-branch-moving="2"]').waitFor();
  };
  await start();
  await canvas.press("Escape");
  await controls.waitFor({ state: "detached" });
  assert.equal(await identity(), original);
  await start();
  await canvas.press("Enter");
  await controls.waitFor({ state: "detached" });
  assert.equal(await identity(), flipped);
  await canvas.press("Control+z");
  assert.equal(await identity(), original);
  const parse = buffer => new DOMParser().parseFromString(buffer.toString(), "application/xml");
  const position = (xml, id) => xml.getElementById(id).getAttribute("p").split(" ").map(Number);
  const distance = ([x, y], [a, b]) => Math.hypot(x - a, y - b);
  const before = parse(await save("cdxml"));
  await start();
  await controls.getByRole("button", { name: "Switch end" }).click();
  await canvas.locator('[data-branch-moving="1"]').waitFor();
  await screenshot(page, "alkene-flip-preview.png");
  await controls.getByRole("button", { name: "Apply", exact: true }).click();
  await controls.waitFor({ state: "detached" });
  assert.equal(await identity(), flipped);
  const cdxml = await save("cdxml", "flipped-alkene.cdxml");
  const after = parse(cdxml);
  for (const id of ["1", "2", "6"]) assert.deepEqual(position(after, id), position(before, id));
  for (const id of ["4", "8", "10"]) assert.ok(distance(position(after, id), position(before, id)) > 2);
  for (const bond of Array.from(before.getElementsByTagName("b"))) {
    const [a, b] = [bond.getAttribute("B"), bond.getAttribute("E")];
    near(distance(position(after, a), position(after, b)), distance(position(before, a), position(before, b)), 0.00003);
  }
  assert.equal(after.getElementById("11").getAttribute("Display"), "WedgedHashBegin");
  await canvas.press("Control+z");
  assert.equal(await identity(), original);
  await canvas.press("Control+Shift+z");
  assert.equal(await identity(), flipped);
  const cdx = await save("cdx", "flipped-alkene.cdx");
  for (const [name, buffer] of [["flipped-alkene.cdxml", cdxml], ["flipped-alkene.cdx", cdx]]) {
    await fileMenu.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await open(name, buffer);
    assert.equal(await identity(), flipped);
  }
  await fileMenu.click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  const native = await readFile(new URL("../fixtures/native/flipped-alkene.cdxml", import.meta.url));
  await open("native-flipped-alkene.cdxml", native);
  await tools.getByText("Tools", { exact: true }).click();
  await tools.getByRole("button", { name: "Commands…" }).click();
  const panel = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = JSON.parse(await panel.getByRole("textbox", { name: "Drawing snapshot" }).inputValue());
  const bond = snapshot.bonds.find(bond => bond.order === 2);
  await panel.getByRole("textbox", { name: "Command plan" }).fill(JSON.stringify({
    version: 1, base: snapshot.revision, commands: [{ op: "flip-alkene", bond: bond.id, fixed: bond.ends[1] }],
  }));
  await panel.getByRole("button", { name: "Preview commands" }).click();
  await panel.getByRole("img", { name: "After commands" }).waitFor();
  await panel.getByRole("button", { name: "Apply commands" }).click();
  await panel.getByRole("button", { name: "Close drawing commands" }).click();
  assert.equal(await identity(), original);
  const returned = parse(await save("cdxml", "reversed-native-alkene.cdxml"));
  assert.equal(returned.getElementById(String(bond.id)).hasAttribute("BS"), false);
});

test("show R/S and E/Z at the canvas and update the labels while editing", async t => {
  const { page, canvas, tools, countBonds } = await drawing(t);
  const fileMenu = tools.getByText("File", { exact: true });
  const editMenu = tools.getByText("Edit", { exact: true });
  const labels = canvas.locator("[data-cip-label]");
  const atomLabel = labels.and(canvas.locator('[data-cip-label^="nodes-"]'));
  const bondLabel = labels.and(canvas.locator('[data-cip-label^="bonds-"]'));
  const label = (item, text) => item.filter({ hasText: text }).waitFor();
  const moveToBond = async () => {
    const from = await lineEnd(canvas, 0, 1), to = await lineEnd(canvas, 0, 2);
    await page.mouse.click(...from.map((value, i) => (value + to[i]) / 2), { button: "right" });
  };
  const open = async (name, buffer) => {
    await fileMenu.click();
    await tools.locator('input[type="file"]').setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(5);
  };
  const save = async format => {
    await fileMenu.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [file] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await file.saveAs(resolve(folder, `stereo-descriptors.${format}`));
    return readFile(await file.path());
  };
  await open("terminal-stereo.cdxml", await readFile(new URL("../fixtures/transfer/terminal-stereo.cdxml", import.meta.url)));
  await moveToBond();
  await page.getByRole("menuitem", { name: "Show stereochemistry", exact: true }).click();
  await label(bondLabel, "(E)");
  assert.equal(await atomLabel.count(), 0);
  await canvas.press("ControlOrMeta+z");
  await labels.waitFor({ state: "detached" });
  await canvas.press("ControlOrMeta+a");
  await editMenu.click();
  await tools.getByRole("button", { name: "Show stereochemistry", exact: true }).click();
  await atomLabel.waitFor();
  await label(bondLabel, "(E)");
  const configuration = await atomLabel.textContent();
  const opposite = configuration === "(R)" ? "(S)" : "(R)";
  assert.ok(["(R)", "(S)"].includes(configuration));
  await moveToBond();
  await page.getByRole("menuitem", { name: "Flip alkene geometry…", exact: true }).click();
  await label(bondLabel, "(Z)");
  await label(atomLabel, configuration);
  await canvas.press("Escape");
  await label(bondLabel, "(E)");
  await moveToBond();
  await page.getByRole("menuitem", { name: "Flip alkene geometry…", exact: true }).click();
  await label(bondLabel, "(Z)");
  await canvas.press("Enter");
  await page.getByRole("group", { name: "Flip alkene geometry" }).waitFor({ state: "detached" });
  const annotation = await atomLabel.boundingBox();
  await page.mouse.click(annotation.x + annotation.width / 2, annotation.y + annotation.height / 2, { button: "right" });
  await page.getByRole("menuitem", { name: "Invert stereocentre", exact: true }).click();
  await label(atomLabel, opposite);
  await label(bondLabel, "(Z)");
  await canvas.press("ControlOrMeta+z");
  await label(atomLabel, configuration);
  await canvas.press("ControlOrMeta+Shift+z");
  await label(atomLabel, opposite);
  await screenshot(page, "stereo-descriptors.png");
  const files = [];
  for (const format of ["cdx", "cdxml", "svg"]) files.push([`stereo-descriptors.${format}`, await save(format)]);
  for (const format of ["cdx", "cdxml"]) files.push([`native-stereo-descriptors.${format}`,
    await readFile(new URL(`../fixtures/native/stereo-descriptors.${format}`, import.meta.url))]);
  for (const [name, buffer] of files) {
    await fileMenu.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await open(name, buffer);
    await label(atomLabel, opposite);
    await label(bondLabel, "(Z)");
  }
  assert.equal((await save("smiles")).toString().trim(), "O[C@@H](Cl)/C=C\\F");
  await canvas.press("ControlOrMeta+a");
  await editMenu.click();
  await tools.getByRole("button", { name: "Hide stereochemistry", exact: true }).click();
  await labels.first().waitFor({ state: "detached" });
  await canvas.press("ControlOrMeta+z");
  await label(atomLabel, opposite);
  await label(bondLabel, "(Z)");
  await canvas.press("ControlOrMeta+Shift+k");
  const commands = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = JSON.parse(await commands.getByRole("textbox", { name: "Drawing snapshot" }).inputValue());
  assert.deepEqual(snapshot.stereochemistry.map(x => x.value), ["Z", "S"]);
  await commands.getByRole("textbox", { name: "Command plan" }).fill(JSON.stringify({
    version: 1, base: snapshot.revision, commands: [{
      op: "stereochemistry", items: [snapshot.stereochemistry[0].item], show: false,
    }],
  }));
  await commands.getByRole("button", { name: "Preview commands" }).click();
  await commands.getByRole("button", { name: "Apply commands" }).click();
  await commands.getByRole("button", { name: "Close drawing commands" }).click();
  await bondLabel.waitFor({ state: "detached" });
  await label(atomLabel, opposite);
});

test("edit stereochemical groups directly from wedges and their visible labels", async t => {
  const { page, canvas, tools, tool, point, drag, click, countBonds } = await drawing(t);
  const chooseAt = async (coordinate, name) => {
    await page.mouse.click(...await point(coordinate), { button: "right" });
    await page.getByRole("menuitem", { name, exact: true }).click();
  };
  await tool("Bond");
  await drag([260, 245], [296, 245]);
  await drag([296, 245], [314, 214]);
  await drag([314, 214], [350, 214]);
  await drag([350, 214], [368, 183]);
  await drag([296, 245], [314, 276]);
  await drag([314, 214], [296, 183]);
  await drag([530, 251], [566, 251]);
  await drag([566, 251], [584, 220]);
  await drag([566, 251], [584, 282]);
  await countBonds(9);
  await tool("Select");
  await chooseAt([314, 276], "Bromine");
  await chooseAt([296, 183], "Chlorine");
  await chooseAt([584, 220], "Oxygen");
  await chooseAt([584, 282], "Chlorine");
  await chooseAt([305, 261], "Wedge");
  await chooseAt([305, 199], "Hashed wedge");
  await chooseAt([575, 267], "Wedge");
  await click(700, 320);
  const dialog = page.getByRole("dialog", { name: "Stereo groups" });
  const chooseGroup = async (type, number, centres) => {
    await dialog.getByText(centres, { exact: true }).waitFor();
    await dialog.getByLabel("Group", { exact: true }).selectOption(type);
    await dialog.getByLabel("Group number", { exact: true }).fill(number);
    await dialog.getByLabel("Label visibility", { exact: true }).selectOption("show");
    await dialog.getByRole("button", { name: "Apply", exact: true }).click();
    await dialog.waitFor({ state: "detached" });
  };
  await click(296, 245);
  await page.keyboard.down("Shift");
  await click(314, 214);
  await page.keyboard.up("Shift");
  await chooseAt([314, 214], "Stereo groups…");
  await chooseGroup("or", "7", "2 centres");
  await click(700, 320);
  await chooseAt([575, 267], "Stereo groups…");
  await chooseGroup("and", "4", "1 centre");
  const markers = canvas.locator("[data-stereo-label]");
  const relative = markers.filter({ hasText: /^or7$/ });
  const mixture = markers.filter({ hasText: /^&4$/ });
  await relative.nth(1).waitFor();
  await mixture.waitFor();
  const markerPoint = locator => locator.evaluate(text => {
    const box = text.getBBox();
    const p = new DOMPoint(box.x + box.width / 2, box.y + box.height / 2).matrixTransform(text.getScreenCTM());
    return [p.x, p.y];
  });
  await click(700, 320);
  const where = await markerPoint(relative.first());
  await page.mouse.move(...where);
  await canvas.locator("[data-stereo-highlight]").waitFor();
  await page.mouse.dblclick(...where);
  await dialog.getByText("1 centre", { exact: true }).waitFor();
  assert.equal(await dialog.getByLabel("Group number").inputValue(), "7");
  await dialog.getByLabel("Label visibility", { exact: true }).selectOption("hide");
  await dialog.getByRole("button", { name: "Apply", exact: true }).click();
  await relative.nth(1).waitFor({ state: "detached" });
  await mixture.waitFor();
  await tools.getByText("Edit", { exact: true }).click();
  await tools.getByRole("button", { name: "Undo", exact: true }).click();
  await relative.nth(1).waitFor();
  await click(700, 320);
  await screenshot(page, "authored-stereo-groups.png");
  const save = async (format, name) => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && name) await download.saveAs(resolve(folder, name));
    return readFile(await download.path());
  };
  const identity = (await save("smiles")).toString().trim();
  assert.equal(identity, "CC[C@@H](Cl)[C@H](C)Br.C[C@H](O)Cl |o1:2,4,&1:8|");
  const files = [];
  for (const format of ["cdx", "cdxml", "svg"]) {
    const name = `authored-stereo-groups.${format}`;
    files.push({ name, mimeType: "application/octet-stream", buffer: await save(format, name) });
  }
  for (const file of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(9);
    await relative.nth(1).waitFor();
    await mixture.waitFor();
    assert.equal((await save("smiles")).toString().trim(), identity);
  }
});

test("drag a selected ethyl branch without stretching its attachment", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  await tool("Ring");
  await click(365, 250);
  await countBonds(6);
  await tool("Bond");
  await drag([401, 250], [437, 250]);
  await drag([437, 250], [468, 232]);
  await countBonds(8);
  await tool("Select");
  const before = await lineGeometry(canvas);
  await drag([423, 209], [497, 270]);
  const frame = canvas.locator("[data-transform-frame]");
  const pivot = canvas.locator("[data-branch-pivot]");
  await frame.waitFor();
  const pickup = await point([452, 241]);
  const destination = await point([476, 329]);
  const moveBranch = async () => {
    await page.mouse.move(...pickup);
    await page.mouse.down();
    await page.mouse.move(...destination, { steps: 5 });
  };
  await page.keyboard.down("Alt");
  await moveBranch();
  await countBonds(9);
  await page.keyboard.up("Alt");
  await pivot.waitFor();
  await countBonds(8);
  await page.keyboard.press("Escape");
  await pivot.waitFor({ state: "detached" });
  await frame.waitFor();
  assert.deepEqual(await lineGeometry(canvas), before);
  await page.mouse.up();

  await moveBranch();
  await pivot.waitFor();
  const free = await lineGeometry(canvas);
  await page.keyboard.down("Alt");
  await countBonds(9);
  await pivot.waitFor({ state: "detached" });
  await page.keyboard.up("Alt");
  await pivot.waitFor();
  await countBonds(8);
  assert.deepEqual(await lineGeometry(canvas), free);
  await page.keyboard.down("Shift");
  await page.waitForFunction(() => {
    const line = document.querySelectorAll("svg.canvas [data-bond] line")[6];
    const dx = line.x2.baseVal.value - line.x1.baseVal.value;
    const dy = line.y2.baseVal.value - line.y1.baseVal.value;
    return Math.abs(Math.atan2(dy, dx) * 180 / Math.PI - 60) < 0.001;
  });
  const angle = lines => {
    const [ax, ay, bx, by] = lines[6];
    return Math.atan2(by - ay, bx - ax) * 180 / Math.PI;
  };
  near(angle(await lineGeometry(canvas)), 60);
  assert.ok(Math.abs(angle(free) - 60) > 1);
  await screenshot(page, "direct-branch-rotation.png");
  await page.mouse.up();
  await page.keyboard.up("Shift");
  await pivot.waitFor({ state: "detached" });
  const after = await lineGeometry(canvas);
  assert.deepEqual(after.slice(0, 6), before.slice(0, 6));
  assert.deepEqual(after[6].slice(0, 2), before[6].slice(0, 2));
  assert.notDeepEqual(after[7], before[7]);
  near(angle(after), 60);
  after.forEach((line, index) => near(bondLength(line), bondLength(before[index])));
  const waitForAttachment = lines => page.waitForFunction(([x, y]) => {
    const line = document.querySelectorAll("svg.canvas [data-bond] line")[6];
    return line.x2.baseVal.value === x && line.y2.baseVal.value === y;
  }, lines[6].slice(2));
  await canvas.press("Control+z");
  await waitForAttachment(before);
  assert.deepEqual(await lineGeometry(canvas), before);
  await canvas.press("Control+Shift+z");
  await waitForAttachment(after);
  assert.deepEqual(await lineGeometry(canvas), after);

  await click(725, 415);
  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption("cdx");
  const [download] = await Promise.all([
    page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save CDX", exact: true }).click(),
  ]);
  const name = "direct-branch-rotation.cdx";
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await download.saveAs(resolve(folder, name));
  const buffer = await readFile(await download.path());
  await tools.getByText("File", { exact: true }).click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
  await countBonds(8);
  (await lineGeometry(canvas)).forEach((line, index) =>
    line.forEach((value, axis) => near(value, after[index][axis], 0.0001)));
});

test("drag a painted pyrrolidine onto a cyclohexane edge to fuse the two rings", async t => {
  const { page, canvas, tools, tool, click, countBonds } = await drawing(t);
  await tool("Ring");
  await click(320, 263);
  await countBonds(6);
  await tool("5-ring");
  await click(565, 263);
  await countBonds(11);
  const ends = await Promise.all(Array.from({ length: 11 }, async (_, i) =>
    Promise.all([lineEnd(canvas, i, 1), lineEnd(canvas, i, 2)])));
  const midpoints = ends.map(([[x, y], [u, v]]) => [(x + u) / 2, (y + v) / 2]);
  const rightmost = ([x], [u]) => u - x;
  const target = midpoints.slice(0, 6).sort(rightmost)[0];
  const source = midpoints.slice(6).sort(rightmost).at(-1);
  const IDs = await canvas.locator("[data-bond]").evaluateAll(bonds => bonds.map(bond => Number(bond.dataset.bond)));
  const nitrogen = ends.slice(6).flat().sort(rightmost)[0];
  await tool("Select");
  await page.mouse.move(...nitrogen);
  await canvas.press("n");
  await canvas.getByText("N", { exact: true }).waitFor();
  await tool("Ring fill");
  await fillColour(tools, "#E1ECF3");
  await click(565, 263);
  const fill = canvas.locator('[data-ring-fill][fill="#E1ECF3" i]');
  await fill.waitFor();
  const originalFill = await fill.getAttribute("points");
  await tool("Select");
  await page.mouse.dblclick(...source);
  const frame = canvas.locator("[data-transform-frame]");
  await frame.waitFor();
  const before = await lineGeometry(canvas);
  const seam = canvas.locator('[data-ring-join="ready"]');
  const dragEdges = async () => {
    await page.mouse.move(...source);
    await page.mouse.down();
    await page.mouse.move(...target, { steps: 7 });
  };
  await dragEdges();
  await seam.waitFor();
  await countBonds(10);
  assert.notEqual(await fill.getAttribute("points"), originalFill);
  await page.keyboard.down("Shift");
  await seam.waitFor({ state: "detached" });
  await countBonds(11);
  await page.keyboard.up("Shift");
  await seam.waitFor();
  await page.keyboard.press("Escape");
  await seam.waitFor({ state: "detached" });
  await frame.waitFor();
  assert.deepEqual(await lineGeometry(canvas), before);
  assert.equal(await fill.getAttribute("points"), originalFill);
  await page.mouse.up();

  await dragEdges();
  await seam.waitFor();
  await screenshot(page, "drag-fuse-preview.png");
  await page.mouse.up();
  await page.getByText("Rings fused", { exact: true }).waitFor();
  await countBonds(10);
  assert.deepEqual((await lineGeometry(canvas)).slice(0, 6), before.slice(0, 6));
  await canvas.press("Control+z");
  await countBonds(11);
  assert.deepEqual(await lineGeometry(canvas), before);
  await canvas.press("Control+Shift+z");
  await countBonds(10);
  const fused = await lineGeometry(canvas);
  await click(720, 429);
  await screenshot(page, "drag-fused-azabicycle.png");

  await canvas.press("Control+z");
  await countBonds(11);
  await tools.getByText("Tools", { exact: true }).click();
  await tools.getByRole("button", { name: "Commands…" }).click();
  const panel = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = JSON.parse(await panel.getByRole("textbox", { name: "Drawing snapshot" }).inputValue());
  await panel.getByRole("textbox", { name: "Command plan" }).fill(JSON.stringify({
    version: 1, base: snapshot.revision,
    commands: [{ op: "fuse-rings", from: IDs[midpoints.indexOf(source)], to: IDs[midpoints.indexOf(target)] }],
  }));
  await panel.getByRole("button", { name: "Preview commands" }).click();
  await panel.getByRole("img", { name: "After commands" }).waitFor();
  assert.deepEqual(await lineGeometry(canvas), before);
  await panel.getByRole("button", { name: "Apply commands" }).click();
  await countBonds(10);
  assert.deepEqual(await lineGeometry(canvas), fused);
  await panel.getByRole("button", { name: "Close drawing commands" }).click();
  await click(720, 429);

  const download = async format => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [file] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `drag-fused-azabicycle.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await file.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await file.path()) };
  };
  const smiles = (await download("smiles")).buffer.toString().trim();
  assert.equal(smiles, "C1CCC2CNCC2C1");
  for (const format of ["cdx", "cdxml"]) {
    const file = await download(format);
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(10);
    await fill.waitFor();
    assert.equal((await download("smiles")).buffer.toString().trim(), smiles);
  }
});

test("insert an ether oxygen into a branch and keep its reaction step editable", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  await tool("Ring");
  await click(365, 250);
  await countBonds(6);
  await tool("Bond");
  await drag([401, 250], [437, 250]);
  await drag([437, 250], [468, 232]);
  await countBonds(8);
  await tool("Benzene");
  await click(790, 250);
  await countBonds(14);
  await tool("Arrow");
  await drag([365, 250], [790, 250]);
  await page.getByRole("status").getByText("Reaction step linked").waitFor();

  const file = tools.getByText("File", { exact: true });
  const save = async (format, name) => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && name) await download.saveAs(resolve(folder, name));
    return readFile(await download.path());
  };
  const original = await lineGeometry(canvas);
  const attachment = Number(await canvas.locator("[data-bond]").nth(6).getAttribute("data-bond"));
  await save("cdxml", "before-bond-insertion.cdxml");
  await tool("Select");
  const menu = page.getByRole("menu", { name: "Bond options" });
  const action = menu.getByRole("menuitem", { name: "Insert atom…", exact: true });
  const controls = page.getByRole("region", { name: "Insert atom preview", exact: true });
  const showMenu = (x, y) => canvas.click({ button: "right", position: { x, y } });
  const oxygen = canvas.getByText("O", { exact: true });
  const waitGeometry = (points, equal = true) => page.waitForFunction(({ points, equal }) => {
    const drawn = [...document.querySelectorAll("svg.canvas [data-bond] line")].map(line =>
      ["x1", "y1", "x2", "y2"].map(key => line[key].baseVal.value));
    return (JSON.stringify(drawn.slice(0, points.length)) === JSON.stringify(points)) === equal;
  }, { points, equal });
  const open = async () => {
    await showMenu(419, 250);
    await action.click();
    await controls.waitFor();
    await countBonds(15);
  };
  await showMenu(790, 281);
  await menu.waitFor();
  assert.equal(await action.count(), 0);
  await canvas.press("Escape");
  await open();
  await controls.getByRole("button", { name: "O", exact: true }).click();
  await oxygen.waitFor();
  const ether = await lineGeometry(canvas);
  assert.deepEqual(ether.slice(0, 6), original.slice(0, 6));
  await controls.getByRole("button", { name: "Before", exact: true }).click();
  await countBonds(14);
  assert.deepEqual(await lineGeometry(canvas), original);
  await controls.getByRole("button", { name: "After", exact: true }).click();
  await oxygen.waitFor();
  await controls.getByRole("button", { name: "Flip bend", exact: true }).click();
  await waitGeometry(ether, false);
  await canvas.press("ArrowRight");
  await waitGeometry(ether);
  await controls.getByRole("button", { name: "Swap fixed end", exact: true }).click();
  await waitGeometry(original.slice(0, 6), false);
  await canvas.press("Escape");
  await countBonds(14);
  assert.deepEqual(await lineGeometry(canvas), original);

  await open();
  await canvas.press("o");
  await oxygen.waitFor();
  await canvas.press("Enter");
  await controls.waitFor({ state: "detached" });
  await countBonds(15);
  assert.deepEqual(await lineGeometry(canvas), ether);
  await canvas.press("ControlOrMeta+z");
  await countBonds(14);
  assert.deepEqual(await lineGeometry(canvas), original);
  await canvas.press("ControlOrMeta+Shift+z");
  await countBonds(15);
  assert.deepEqual(await lineGeometry(canvas), ether);
  await screenshot(page, "bond-insertion-ether.png");
  await canvas.press("ControlOrMeta+z");
  await countBonds(14);
  await tools.getByText("Tools", { exact: true }).click();
  await tool("Commands…");
  const panel = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = JSON.parse(await panel.getByRole("textbox", { name: "Drawing snapshot" }).inputValue());
  await panel.getByRole("textbox", { name: "Command plan" }).fill(JSON.stringify({
    version: 1, base: snapshot.revision,
    commands: [{ op: "insert-bond-atom", bond: attachment, element: "O", id: "ether" }],
  }));
  await panel.getByRole("button", { name: "Preview commands" }).click();
  await panel.getByRole("img", { name: "After commands" }).waitFor();
  assert.deepEqual(await lineGeometry(canvas), original);
  await panel.getByRole("button", { name: "Apply commands" }).click();
  await countBonds(15);
  assert.deepEqual(await lineGeometry(canvas), ether);
  await panel.getByRole("button", { name: "Close drawing commands" }).click();

  const identity = "CCOC1CCCCC1>>c1ccccc1";
  assert.equal((await save("smiles")).toString().trim(), identity);
  await save("cdxml", "before-chain-shortening.cdxml");
  const removeMenu = page.getByRole("menu", { name: "Atom options" });
  const remove = removeMenu.getByRole("menuitem", { name: "Remove atom and reconnect…", exact: true });
  const removal = page.getByRole("region", { name: "Remove atom and reconnect preview", exact: true });
  await oxygen.click({ button: "right" });
  await remove.click();
  await removal.waitFor();
  await countBonds(14);
  assert.deepEqual(await lineGeometry(canvas), original);
  await removal.getByRole("button", { name: "Swap fixed end", exact: true }).click();
  await waitGeometry(original.slice(0, 6), false);
  await canvas.press("ArrowLeft");
  await waitGeometry(original);
  await canvas.press("Enter");
  await removal.waitFor({ state: "detached" });
  assert.equal((await save("smiles")).toString().trim(), "CCC1CCCCC1>>c1ccccc1");
  await canvas.press("ControlOrMeta+z");
  await countBonds(15);
  assert.deepEqual(await lineGeometry(canvas), ether);
  for (const format of ["cdx", "cdxml"]) {
    const name = `bond-insertion-ether.${format}`;
    const buffer = await save(format, name);
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator('input[type="file"]').setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(15);
    await oxygen.waitFor();
    assert.equal((await save("smiles")).toString().trim(), identity);
  }
});

test("expand a filled cyclohexanone to a substituted lactone from a ring bond", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  await tool("Ring");
  await click(365, 250);
  await countBonds(6);
  await tool("Double bond");
  await drag([401, 250], [437, 250]);
  await countBonds(7);
  await page.mouse.move(...await point([437, 250]));
  await canvas.press("o");
  const oxygen = canvas.getByText("O", { exact: true });
  await oxygen.waitFor();
  await tool("Wedge bond");
  await drag([383, 281], [399, 312]);
  await countBonds(8);

  await tool("Ring fill");
  await click(365, 250);
  const fill = canvas.locator("[data-ring-fill]");
  await fill.waitFor();
  const fillColour = await fill.getAttribute("fill");
  const oldFace = await fill.getAttribute("points");
  const geometry = await lineGeometry(canvas);
  const edge = Number(await canvas.locator("[data-bond]").nth(3).getAttribute("data-bond"));
  const file = tools.getByText("File", { exact: true });
  const save = async (format, base = "expanded-lactone") => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const name = `${base}.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  };
  await save("cdxml", "before-ring-expansion");
  await tool("Select");

  const menu = page.getByRole("menu", { name: "Bond options" });
  const action = menu.getByRole("menuitem", { name: "Insert atom…", exact: true });
  const controls = page.getByRole("region", { name: "Insert atom preview", exact: true });
  const showMenu = () => canvas.click({ button: "right", position: { x: 392, y: 235 } });
  await showMenu();
  await action.click();
  await controls.waitFor();
  await page.getByRole("status").getByText(/7-membered ring/).waitFor();
  await countBonds(9);
  assert.equal(await controls.getByRole("button", { name: "Flip bend" }).count(), 0);
  await controls.getByRole("button", { name: "O", exact: true }).click();
  await oxygen.nth(1).waitFor();
  assert.equal(await fill.getAttribute("fill"), fillColour);
  const newFace = await fill.getAttribute("points");
  assert.notEqual(newFace, oldFace);
  await controls.getByRole("button", { name: "Before", exact: true }).click();
  await countBonds(8);
  assert.equal(await fill.getAttribute("points"), oldFace);
  assert.deepEqual(await lineGeometry(canvas), geometry);
  await controls.getByRole("button", { name: "After", exact: true }).click();
  await countBonds(9);
  assert.equal(await fill.getAttribute("points"), newFace);
  await canvas.press("Escape");
  await countBonds(8);
  assert.deepEqual(await lineGeometry(canvas), geometry);

  await showMenu();
  await action.click();
  await controls.waitFor();
  await canvas.press("o");
  await oxygen.nth(1).waitFor();
  await canvas.press("Enter");
  await controls.waitFor({ state: "detached" });
  await countBonds(9);
  const lactone = await lineGeometry(canvas);
  await canvas.press("ControlOrMeta+z");
  await countBonds(8);
  assert.equal(await fill.getAttribute("points"), oldFace);
  await canvas.press("ControlOrMeta+Shift+z");
  await countBonds(9);
  assert.deepEqual(await lineGeometry(canvas), lactone);
  assert.equal(await fill.getAttribute("points"), newFace);
  await screenshot(page, "expanded-lactone.png");

  await canvas.press("ControlOrMeta+z");
  await countBonds(8);
  await tools.getByText("Tools", { exact: true }).click();
  await tool("Commands…");
  const panel = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = JSON.parse(await panel.getByRole("textbox", { name: "Drawing snapshot" }).inputValue());
  await panel.getByRole("textbox", { name: "Command plan" }).fill(JSON.stringify({
    version: 1, base: snapshot.revision,
    commands: [{ op: "insert-bond-atom", bond: edge, element: "O" }],
  }));
  await panel.getByRole("button", { name: "Preview commands" }).click();
  await panel.getByRole("img", { name: "After commands" }).waitFor();
  assert.equal(await fill.getAttribute("points"), oldFace);
  await panel.getByRole("button", { name: "Apply commands" }).click();
  await countBonds(9);
  assert.deepEqual(await lineGeometry(canvas), lactone);
  await panel.getByRole("button", { name: "Close drawing commands" }).click();

  const identity = "C[C@H]1CCCCOC1=O";
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  for (const format of ["cdx", "cdxml"]) {
    const payload = await save(format);
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator('input[type="file"]').setInputFiles(payload);
    await countBonds(9);
    await oxygen.nth(1).waitFor();
    await fill.waitFor();
    assert.equal((await fill.getAttribute("fill")).toLowerCase(), fillColour.toLowerCase());
    assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  }
});

test("contract a filled seven-membered lactone and keep its nearby wedge", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  await tool("Ring");
  await click(365, 250);
  await countBonds(6);
  await tool("Double bond");
  await drag([401, 250], [437, 250]);
  await page.mouse.move(...await point([437, 250]));
  await canvas.press("o");
  await tool("Wedge bond");
  await drag([383, 281], [399, 312]);
  await countBonds(8);
  await tool("Ring fill");
  await click(365, 250);
  const fill = canvas.locator("[data-ring-fill]");
  await fill.waitFor();
  const sixMembered = await lineGeometry(canvas);
  const fillColour = await fill.getAttribute("fill");

  await tool("Select");
  await canvas.click({ button: "right", position: { x: 392, y: 235 } });
  await page.getByRole("menuitem", { name: "Insert atom…", exact: true }).click();
  await canvas.press("o");
  await canvas.press("Enter");
  await countBonds(9);
  const caption = page.getByRole("status");
  const lactone = await lineGeometry(canvas);
  const expanded = await fill.getAttribute("points");
  const oxygens = canvas.getByText("O", { exact: true });
  const file = tools.getByText("File", { exact: true });
  const save = async (format, base = "contracted-lactone") => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const name = `${base}.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  };
  await save("cdxml", "before-ring-contraction");
  const menu = page.getByRole("menu", { name: "Atom options" });
  const action = menu.getByRole("menuitem", { name: "Remove atom and reconnect…", exact: true });
  const preview = page.getByRole("region", { name: "Remove atom and reconnect preview", exact: true });
  await oxygens.first().click({ button: "right" });
  await menu.waitFor();
  assert.equal(await action.count(), 0, "terminal carbonyl oxygen");
  await canvas.press("Escape");
  const open = async () => {
    await oxygens.nth(1).click({ button: "right" });
    await action.click();
    await preview.waitFor();
    await caption.getByText(/6-membered ring/).waitFor();
    await countBonds(8);
  };
  await open();
  assert.deepEqual(await lineGeometry(canvas), sixMembered);
  assert.equal(await fill.getAttribute("fill"), fillColour);
  const contracted = await fill.getAttribute("points");
  assert.notEqual(contracted, expanded);
  assert.equal(await preview.getByRole("button", { name: "Swap fixed end", exact: true }).count(), 0);
  await preview.getByRole("button", { name: "Before", exact: true }).click();
  await countBonds(9);
  assert.equal(await fill.getAttribute("points"), expanded);
  await preview.getByRole("button", { name: "After", exact: true }).click();
  await countBonds(8);
  await canvas.press("Escape");
  await countBonds(9);
  assert.deepEqual(await lineGeometry(canvas), lactone);
  await open();
  await preview.getByRole("button", { name: "Remove", exact: true }).click();
  await preview.waitFor({ state: "detached" });
  await canvas.press("ControlOrMeta+z");
  await countBonds(9);
  await canvas.press("ControlOrMeta+Shift+z");
  await countBonds(8);
  assert.equal(await fill.getAttribute("points"), contracted);
  assert.deepEqual(await lineGeometry(canvas), sixMembered);
  await screenshot(page, "contracted-lactone.png");

  await canvas.press("ControlOrMeta+z");
  await countBonds(9);
  await tools.getByText("Tools", { exact: true }).click();
  await tool("Commands…");
  const panel = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = JSON.parse(await panel.getByRole("textbox", { name: "Drawing snapshot" }).inputValue());
  const attachmentCount = id => snapshot.bonds.filter(bond => bond.ends.includes(id)).length;
  const linker = snapshot.nodes.find(node => node.elem === "O" && attachmentCount(node.id) === 2);
  await panel.getByRole("textbox", { name: "Command plan" }).fill(JSON.stringify({
    version: 1, base: snapshot.revision,
    commands: [{ op: "remove-linker", atom: linker.id, id: "new-edge" }],
  }));
  await panel.getByRole("button", { name: "Preview commands" }).click();
  await panel.getByRole("img", { name: "After commands" }).waitFor();
  assert.deepEqual(await lineGeometry(canvas), lactone);
  await panel.getByRole("button", { name: "Apply commands" }).click();
  await countBonds(8);
  assert.deepEqual(await lineGeometry(canvas), sixMembered);
  await panel.getByRole("button", { name: "Close drawing commands" }).click();

  const identity = "C[C@H]1CCCCC1=O";
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  for (const format of ["cdx", "cdxml"]) {
    const payload = await save(format);
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator('input[type="file"]').setInputFiles(payload);
    await countBonds(8);
    await oxygens.waitFor();
    await fill.waitFor();
    assert.equal((await fill.getAttribute("fill")).toLowerCase(), fillColour.toLowerCase());
    assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  }
});

test("edit a coloured outer ring without shifting the fused tricyclic core", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  await tool("Ring");
  await click(420, 240);
  await countBonds(6);
  await drag([420, 209], [420, 175]);
  await countBonds(11);
  await drag([420, 271], [420, 305]);
  await countBonds(16);
  await tool("Wedge bond");
  await drag([402, 209], [365, 209]);
  await countBonds(17);
  await tool("Ring fill");
  await click(420, 240);
  const paint = async (colour, x, y) => {
    const colours = await openColours(tools, "Ring fill colours");
    await colours.getByRole("button", { name: colour, exact: true }).click();
    await click(x, y);
  };
  await paint("#E7EEE1", 420, 302);
  await paint("#F4E4E8", 420, 178);
  const fill = colour => canvas.locator(`[data-ring-fill][fill="${colour}" i]`);
  const outer = fill("#F4E4E8");
  await outer.waitFor();
  const fixedFills = () => Promise.all(["#E1ECF3", "#E7EEE1"].map(colour => fill(colour).getAttribute("points")));
  const fixed = await fixedFills();
  const geometry = await lineGeometry(canvas);
  const face = await outer.getAttribute("points");
  const wedge = canvas.locator("[data-bond] polygon");
  // Joins are recomputed at the junction. The wide end and the tip stay put.
  const wedgeEnds = async () => (await wedge.getAttribute("points")).split(/\s+/).filter((_, index) => [0, 1, 3].includes(index));
  const stationaryWedge = await wedgeEnds();
  const outerBond = Number(await canvas.locator("[data-bond]").nth(8).getAttribute("data-bond"));

  const file = tools.getByText("File", { exact: true });
  const save = async (format, base = "expanded-fused-outer-ring") => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const name = `${base}.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  };
  await tool("Select");
  await save("cdxml", "before-fused-outer-ring-edit");
  const original = "C[C@@]12CCCCC1CC1CCCCC1C2";
  assert.equal((await save("smiles", "before-fused-outer-ring-edit")).buffer.toString().trim(), original);
  const menu = page.getByRole("menu", { name: "Bond options" });
  const insert = menu.getByRole("menuitem", { name: "Insert atom…", exact: true });
  const preview = page.getByRole("region", { name: "Insert atom preview", exact: true });
  const seam = (x, y) => canvas.click({ button: "right", position: { x, y } });
  for (const [x, y] of [[420, 209], [420, 271]]) {
    await seam(x, y);
    await menu.waitFor();
    assert.equal(await insert.count(), 0);
    await canvas.press("Escape");
  }
  await seam(420, 147);
  await insert.click();
  await preview.waitFor();
  await canvas.press("o");
  const oxygen = canvas.getByText("O", { exact: true });
  await oxygen.waitFor();
  await page.getByRole("status").getByText("7-membered ring · Shared edge stays fixed", { exact: true }).waitFor();
  await countBonds(18);
  assert.deepEqual(await fixedFills(), fixed);
  assert.deepEqual(await wedgeEnds(), stationaryWedge);
  assert.deepEqual((await lineGeometry(canvas)).slice(0, 6), geometry.slice(0, 6));
  const expanded = await outer.getAttribute("points");
  assert.notEqual(expanded, face);
  await preview.getByRole("button", { name: "Before", exact: true }).click();
  await countBonds(17);
  assert.equal(await outer.getAttribute("points"), face);
  await preview.getByRole("button", { name: "After", exact: true }).click();
  await countBonds(18);
  await canvas.press("Enter");
  await preview.waitFor({ state: "detached" });
  const manual = await lineGeometry(canvas);
  const identity = (await save("smiles")).buffer.toString().trim();
  assert.match(identity, /@/);
  assert.match(identity, /O/);
  await click(765, 430);
  await screenshot(page, "expanded-fused-outer-ring.png");

  await oxygen.click({ button: "right" });
  await page.getByRole("menuitem", { name: "Remove atom and reconnect…", exact: true }).click();
  const removal = page.getByRole("region", { name: "Remove atom and reconnect preview", exact: true });
  await removal.waitFor();
  await countBonds(17);
  await page.getByRole("status").getByText("6-membered ring · Shared edge stays fixed", { exact: true }).waitFor();
  assert.deepEqual(await fixedFills(), fixed);
  assert.deepEqual(await lineGeometry(canvas), geometry);
  await canvas.press("Escape");
  await countBonds(18);
  await oxygen.click({ button: "right" });
  await page.getByRole("menuitem", { name: "Remove atom and reconnect…", exact: true }).click();
  await removal.getByRole("button", { name: "Remove", exact: true }).click();
  await countBonds(17);
  assert.equal((await save("smiles", "contracted-fused-outer-ring")).buffer.toString().trim(), original);
  await canvas.press("ControlOrMeta+z");
  await countBonds(18);
  assert.equal(await outer.getAttribute("points"), expanded);
  await canvas.press("ControlOrMeta+Shift+z");
  await countBonds(17);
  await canvas.press("ControlOrMeta+z");
  await countBonds(18);

  await canvas.press("ControlOrMeta+z");
  await countBonds(17);
  await tools.getByText("Tools", { exact: true }).click();
  await tool("Commands…");
  const panel = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = JSON.parse(await panel.getByRole("textbox", { name: "Drawing snapshot" }).inputValue());
  await panel.getByRole("textbox", { name: "Command plan" }).fill(JSON.stringify({
    version: 1, base: snapshot.revision, commands: [{ op: "insert-bond-atom", bond: outerBond, element: "O" }],
  }));
  await panel.getByRole("button", { name: "Preview commands" }).click();
  await panel.getByRole("img", { name: "After commands" }).waitFor();
  await panel.getByRole("button", { name: "Apply commands" }).click();
  await countBonds(18);
  assert.deepEqual(await lineGeometry(canvas), manual);
  await panel.getByRole("button", { name: "Close drawing commands" }).click();

  for (const format of ["cdx", "cdxml"]) {
    const payload = await save(format);
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator('input[type="file"]').setInputFiles(payload);
    await countBonds(18);
    await oxygen.waitFor();
    await wedge.waitFor();
    await outer.waitFor();
    assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  }
});

test("resize one filled spiro ring and keep its neighbour fixed", async t => {
  const { page, canvas, tools, tool, click, countBonds } = await drawing(t);
  await tool("Ring");
  await click(400, 300);
  await countBonds(6);
  await tool("5-ring");
  await page.getByLabel("On an atom", { exact: true }).selectOption("share");
  await click(436, 300);
  await countBonds(11);
  await tool("Ring fill");
  await click(400, 300);
  await fillColour(tools, "#E7EEE1");
  await click(463, 300);
  await tool("Select");
  const core = canvas.locator('[data-ring-fill][fill="#E1ECF3" i]');
  const outer = canvas.locator('[data-ring-fill][fill="#E7EEE1" i]');
  const pinned = await core.getAttribute("points");
  const oldFace = await outer.getAttribute("points");
  const original = await lineGeometry(canvas);
  const insertion = await canvas.locator("[data-bond] line").evaluateAll(lines => {
    const midpoints = lines.slice(6).map(line => new DOMPoint(
      (line.x1.baseVal.value + line.x2.baseVal.value) / 2,
      (line.y1.baseVal.value + line.y2.baseVal.value) / 2).matrixTransform(line.getScreenCTM()));
    const [edge] = midpoints.sort((a, b) => b.x - a.x);
    return [edge.x, edge.y];
  });
  const openInsertion = async () => {
    await page.mouse.click(...insertion, { button: "right" });
    await page.getByRole("menuitem", { name: "Insert atom…", exact: true }).click();
    await page.getByRole("region", { name: "Insert atom preview", exact: true }).waitFor();
  };
  await openInsertion();
  await canvas.press("o");
  const oxygen = canvas.getByText("O", { exact: true });
  await oxygen.waitFor();
  await countBonds(12);
  assert.equal(await core.getAttribute("points"), pinned, "The other ring should stay in place during expansion");
  assert.deepEqual((await lineGeometry(canvas)).slice(0, 6), original.slice(0, 6));
  const expanded = await outer.getAttribute("points");
  assert.notEqual(expanded, oldFace);
  const status = page.getByRole("status");
  await status.getByText("6-membered ring · Shared atom stays fixed", { exact: true }).waitFor();
  await canvas.press("Enter");
  await page.getByRole("region", { name: "Insert atom preview", exact: true }).waitFor({ state: "detached" });
  await canvas.press("ControlOrMeta+z");
  await countBonds(11);
  assert.equal(await outer.getAttribute("points"), oldFace);
  await canvas.press("ControlOrMeta+Shift+z");
  await countBonds(12);
  assert.equal(await outer.getAttribute("points"), expanded);
  await click(900, 495);
  await screenshot(page, "expanded-spiro-ring.png");

  const file = tools.getByText("File", { exact: true });
  const save = format => saveChainFixture(page, tools, "expanded-spiro-ring", format);
  const identity = async () => (await save("smiles")).buffer.toString().trim();
  const expandedIdentity = "C1CCC2(CC1)CCOCC2";
  assert.equal(await identity(), expandedIdentity);
  const exports = [await save("cdx"), await save("cdxml"), await save("svg")];
  const previewRemoval = async () => {
    await oxygen.click({ button: "right" });
    await page.getByRole("menuitem", { name: "Remove atom and reconnect…", exact: true }).click();
    await status.getByText("5-membered ring · Shared atom stays fixed", { exact: true }).waitFor();
    await countBonds(11);
    assert.equal(await core.getAttribute("points"), pinned);
    const restored = pathPoints(await outer.getAttribute("points"));
    restored.flat().forEach((value, i) => near(value, pathPoints(oldFace).flat()[i], 0.01));
  };
  await previewRemoval();
  await canvas.press("Escape");
  await countBonds(12);
  assert.equal(await outer.getAttribute("points"), expanded);
  await previewRemoval();
  await canvas.press("Enter");
  await oxygen.waitFor({ state: "detached" });
  assert.equal(await identity(), "C1CCC2(CC1)CCCC2");
  await canvas.press("ControlOrMeta+z");
  await countBonds(12);
  assert.equal(await outer.getAttribute("points"), expanded);

  for (const drawingFile of exports) {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(drawingFile);
    await status.getByText(`Opened ${drawingFile.name}`, { exact: false }).waitFor();
    await countBonds(12);
    await oxygen.waitFor();
    const expected = pathPoints(pinned).flat();
    (pathPoints(await core.getAttribute("points")).flat()).forEach((value, i) => near(value, expected[i], 0.01));
    assert.equal(pathPoints(await outer.getAttribute("points")).length, 6);
    assert.equal(await identity(), expandedIdentity);
  }
});

test("resize a ring between two fixed spiro junctions", async t => {
  const { page, canvas, tools, tool, click, countBonds } = await drawing(t);
  await tool("Ring");
  await click(400, 320);
  await countBonds(6);
  await tool("5-ring");
  await page.getByLabel("On an atom", { exact: true }).selectOption("share");
  await click(364, 320);
  await countBonds(11);
  await click(436, 320);
  await countBonds(16);
  await tool("Ring fill");
  await click(400, 320);
  await fillColour(tools, "#E7EEE1");
  await click(337, 320);
  await fillColour(tools, "#F4E4E8");
  await click(463, 320);
  await tool("Select");
  const fill = colour => canvas.locator(`[data-ring-fill][fill="${colour}" i]`);
  const centre = fill("#E1ECF3");
  const neighbours = ["#E7EEE1", "#F4E4E8"].map(fill);
  const neighbourPoints = () => Promise.all(neighbours.map(ring => ring.getAttribute("points")));
  const pinned = await neighbourPoints();
  const before = await centre.getAttribute("points");
  const status = page.getByRole("status");
  const oxygen = canvas.getByText("O", { exact: true });
  const expansion = page.getByRole("region", { name: "Insert atom preview", exact: true });
  const insert = async () => {
    await canvas.click({ button: "right", position: { x: 400, y: 289 } });
    await page.getByRole("menuitem", { name: "Insert atom…", exact: true }).click();
    await expansion.waitFor();
    await canvas.press("o");
    await oxygen.waitFor();
    await status.getByText("7-membered ring · Both shared atoms stay fixed", { exact: true }).waitFor();
    await countBonds(17);
  };
  await insert();
  assert.deepEqual(await neighbourPoints(), pinned, "Both neighboring rings should stay fixed");
  const expanded = await centre.getAttribute("points");
  const oldVertices = pathPoints(before);
  const newVertices = pathPoints(expanded);
  assert.equal(newVertices.length, 7);
  const lengths = points => points.map(([ax, ay], i) => {
    const [bx, by] = points[(i + 1) % points.length];
    return Math.hypot(bx - ax, by - ay);
  });
  for (const length of lengths(newVertices)) near(length, lengths(oldVertices)[0], 0.0001);
  const middleY = (Math.min(...oldVertices.map(p => p[1])) + Math.max(...oldVertices.map(p => p[1]))) / 2;
  for (const [x, y] of oldVertices.filter(p => p[1] >= middleY - 1e-5)) {
    assert.ok(newVertices.some(([a, b]) => x === a && y === b), "The unedited arc should stay in place");
  }
  await canvas.press("Escape");
  await countBonds(16);
  assert.equal(await centre.getAttribute("points"), before);
  await insert();
  await canvas.press("Enter");
  await expansion.waitFor({ state: "detached" });
  await canvas.press("ControlOrMeta+z");
  await countBonds(16);
  assert.equal(await centre.getAttribute("points"), before);
  await canvas.press("ControlOrMeta+Shift+z");
  await countBonds(17);
  assert.equal(await centre.getAttribute("points"), expanded);
  await click(930, 505);
  await canvas.locator("[data-transform-frame]").waitFor({ state: "detached" });
  await screenshot(page, "expanded-double-spiro.png");

  const file = tools.getByText("File", { exact: true });
  const save = format => saveChainFixture(page, tools, "expanded-double-spiro", format);
  const identity = async () => (await save("smiles")).buffer.toString().trim();
  const expandedIdentity = "C1CCC2(C1)CCC1(CCCC1)COC2";
  assert.equal(await identity(), expandedIdentity);
  const exports = [await save("cdxml"), await save("cdx"), await save("svg")];
  await oxygen.click({ button: "right" });
  await page.getByRole("menuitem", { name: "Remove atom and reconnect…", exact: true }).click();
  await status.getByText("6-membered ring · Both shared atoms stay fixed", { exact: true }).waitFor();
  await countBonds(16);
  assert.deepEqual(await neighbourPoints(), pinned);
  pathPoints(await centre.getAttribute("points")).flat().forEach((value, i) => near(value, oldVertices.flat()[i], 0.001));
  await canvas.press("Enter");
  await oxygen.waitFor({ state: "detached" });
  assert.equal(await identity(), "C1CCC2(C1)CCC1(CCCC1)CC2");
  await canvas.press("ControlOrMeta+z");
  await countBonds(17);
  assert.equal(await centre.getAttribute("points"), expanded);

  for (const input of exports) {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(input);
    await status.getByText(`Opened ${input.name}`, { exact: false }).waitFor();
    await countBonds(17);
    await oxygen.waitFor();
    (await neighbourPoints()).forEach((points, ring) => {
      const expected = pathPoints(pinned[ring]).flat();
      pathPoints(points).flat().forEach((value, i) => near(value, expected[i], 0.01));
    });
    pathPoints(await centre.getAttribute("points")).flat().forEach((value, i) => near(value, newVertices.flat()[i], 0.01));
    assert.equal(await identity(), expandedIdentity);
  }
});

test("resize a central ring between two fixed fused edges", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  await tool("Ring");
  await click(420, 300);
  await countBonds(6);
  await drag([420, 269], [420, 235]);
  await countBonds(11);
  await drag([420, 331], [420, 365]);
  await countBonds(16);
  await tool("Ring fill");
  await click(420, 300);
  await fillColour(tools, "#E7EEE1");
  await click(420, 240);
  await fillColour(tools, "#F4E4E8");
  await click(420, 360);
  await tool("Select");
  const fill = colour => canvas.locator(`[data-ring-fill][fill="${colour}" i]`);
  const centre = fill("#E1ECF3");
  const neighbours = ["#E7EEE1", "#F4E4E8"].map(fill);
  const neighbourPoints = () => Promise.all(neighbours.map(ring => ring.getAttribute("points")));
  const pinned = await neighbourPoints();
  const before = await centre.getAttribute("points");

  const status = page.getByRole("status");
  const oxygen = canvas.getByText("O", { exact: true });
  const preview = page.getByRole("region", { name: "Insert atom preview", exact: true });
  const insert = async () => {
    await canvas.click({ button: "right", position: { x: 447, y: 284 } });
    await page.getByRole("menuitem", { name: "Insert atom…", exact: true }).click();
    await preview.waitFor();
    await canvas.press("o");
    await oxygen.waitFor();
    await status.getByText("7-membered ring · Shared edges stay fixed", { exact: true }).waitFor();
    await countBonds(17);
  };
  await insert();
  assert.deepEqual(await neighbourPoints(), pinned);
  const expanded = await centre.getAttribute("points");
  const oldPoints = pathPoints(before);
  const points = pathPoints(expanded);
  assert.equal(points.length, 7);
  const outmostX = Math.max(...oldPoints.map(([x]) => x));
  for (const [x, y] of oldPoints.filter(([x]) => x < outmostX)) {
    assert.ok(points.some(([a, b]) => a === x && b === y), "The five unedited vertices should stay put");
  }
  const equalLength = Math.hypot(oldPoints[1][0] - oldPoints[0][0], oldPoints[1][1] - oldPoints[0][1]);
  points.forEach(([x, y], i) => {
    const [a, b] = points[(i + 1) % points.length];
    near(Math.hypot(a - x, b - y), equalLength, 0.0001);
  });
  await canvas.press("Escape");
  await countBonds(16);
  assert.equal(await centre.getAttribute("points"), before);
  await insert();
  await canvas.press("Enter");
  await preview.waitFor({ state: "detached" });
  await canvas.press("ControlOrMeta+z");
  await countBonds(16);
  assert.equal(await centre.getAttribute("points"), before);
  await canvas.press("ControlOrMeta+Shift+z");
  await countBonds(17);
  assert.equal(await centre.getAttribute("points"), expanded);
  await click(930, 530);
  await canvas.locator("[data-transform-frame]").waitFor({ state: "detached" });
  await screenshot(page, "expanded-two-fusions.png");

  const file = tools.getByText("File", { exact: true });
  const save = format => saveChainFixture(page, tools, "expanded-two-fusions", format);
  const identity = async () => (await save("smiles")).buffer.toString().trim();
  const expected = "C1CCC2CC3CCCCC3OCC2C1";
  assert.equal(await identity(), expected);
  const exports = [await save("cdxml"), await save("cdx"), await save("svg")];
  await oxygen.click({ button: "right" });
  await page.getByRole("menuitem", { name: "Remove atom and reconnect…", exact: true }).click();
  await status.getByText("6-membered ring · Shared edges stay fixed", { exact: true }).waitFor();
  await countBonds(16);
  assert.deepEqual(await neighbourPoints(), pinned);
  const restored = pathPoints(await centre.getAttribute("points")).flat();
  restored.forEach((coordinate, i) => near(coordinate, oldPoints.flat()[i], 0.001));
  await canvas.press("Enter");
  await oxygen.waitFor({ state: "detached" });
  assert.equal(await identity(), "C1CCC2CC3CCCCC3CC2C1");
  await canvas.press("ControlOrMeta+z");
  await countBonds(17);
  assert.equal(await centre.getAttribute("points"), expanded);
  for (const source of exports) {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(source);
    await status.getByText(`Opened ${source.name}`, { exact: false }).waitFor();
    await countBonds(17);
    await oxygen.waitFor();
    (await neighbourPoints()).forEach((ring, i) => {
      const original = pathPoints(pinned[i]).flat();
      pathPoints(ring).flat().forEach((coordinate, j) => near(coordinate, original[j], 0.01));
    });
    pathPoints(await centre.getAttribute("points")).flat().forEach((coordinate, i) => near(coordinate, points.flat()[i], 0.01));
    assert.equal(await identity(), expected);
  }
});

test("resize a filled unsaturated ring fused to benzene and keep its double bond", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  await tool("Benzene");
  await click(420, 240);
  await countBonds(6);
  await tool("5-ring");
  await drag([420, 209], [420, 175]);
  await countBonds(10);
  const bond = index => canvas.locator("[data-bond]").nth(index);
  const centre = index => bond(index).locator("line").first().evaluate(line => {
    const x = (line.x1.baseVal.value + line.x2.baseVal.value) / 2;
    const y = (line.y1.baseVal.value + line.y2.baseVal.value) / 2;
    const p = new DOMPoint(x, y).matrixTransform(line.getScreenCTM());
    return [p.x, p.y];
  });
  const alkene = bond(7);
  const alkeneId = await alkene.getAttribute("data-bond");
  const insertion = await centre(8);
  const alkeneStroke = canvas.locator(`[data-bond="${alkeneId}"] line`).nth(1);
  await tool("Double bond");
  await page.mouse.click(...await centre(7));
  await alkeneStroke.waitFor();
  await tool("Ring fill");
  await click(420, 240);
  await fillColour(tools, "#E7EEE1");
  await click(420, 176);
  await tool("Select");
  const core = canvas.locator('[data-ring-fill][fill="#E1ECF3" i]');
  const outer = canvas.locator('[data-ring-fill][fill="#E7EEE1" i]');
  const pinned = await core.getAttribute("points");
  const oldFace = await outer.getAttribute("points");
  await page.mouse.move(...await point([420, 240]));
  await canvas.press("m");
  const circle = canvas.locator("circle[data-delocalized]");
  await circle.waitFor();
  const circleGeometry = await circle.getAttribute("r");

  const file = tools.getByText("File", { exact: true });
  async function save(format, base = "expanded-unsaturated-ring") {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const name = `${base}.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  const before = (await save("smiles", "before-unsaturated-ring-edit")).buffer.toString().trim();
  assert.equal(before, "C1=Cc2ccccc2C1");
  await save("cdxml", "before-unsaturated-ring-edit");
  const status = page.getByRole("status");
  const preview = page.getByRole("region", { name: "Insert atom preview", exact: true });
  await page.mouse.click(...insertion, { button: "right" });
  await page.getByRole("menuitem", { name: "Insert atom…", exact: true }).click();
  await status.getByText("6-membered ring · Shared edge stays fixed", { exact: true }).waitFor();
  await canvas.press("o");
  const oxygen = canvas.getByText("O", { exact: true });
  await oxygen.waitFor();
  await countBonds(11);
  assert.equal(await core.getAttribute("points"), pinned);
  assert.notEqual(await outer.getAttribute("points"), oldFace);
  assert.equal(await circle.getAttribute("r"), circleGeometry);
  await alkeneStroke.waitFor();
  await screenshot(page, "expand-unsaturated-ring-preview.png");
  await canvas.press("Enter");
  await preview.waitFor({ state: "detached" });
  await canvas.press("ControlOrMeta+z");
  await countBonds(10);
  assert.equal(await outer.getAttribute("points"), oldFace);
  await canvas.press("ControlOrMeta+Shift+z");
  await countBonds(11);
  await alkeneStroke.waitFor();

  const expected = "C1=Cc2ccccc2CO1";
  assert.equal((await save("smiles")).buffer.toString().trim(), expected);
  const exports = [await save("cdxml"), await save("cdx"), await save("svg")];
  await oxygen.click({ button: "right" });
  await page.getByRole("menuitem", { name: "Remove atom and reconnect…", exact: true }).click();
  await status.getByText("5-membered ring · Shared edge stays fixed", { exact: true }).waitFor();
  await canvas.press("Escape");
  await countBonds(11);
  await oxygen.click({ button: "right" });
  await page.getByRole("menuitem", { name: "Remove atom and reconnect…", exact: true }).click();
  await status.getByText("5-membered ring · Shared edge stays fixed", { exact: true }).waitFor();
  await canvas.press("Enter");
  await oxygen.waitFor({ state: "detached" });
  await countBonds(10);
  assert.equal(await core.getAttribute("points"), pinned);
  assert.equal(await circle.getAttribute("r"), circleGeometry);
  assert.equal((await save("smiles", "contracted-unsaturated-ring")).buffer.toString().trim(), before);
  for (const drawingFile of exports) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(drawingFile);
    await countBonds(11);
    await oxygen.waitFor();
    assert.equal(await outer.count(), 1);
    await circle.waitFor();
    assert.equal((await save("smiles")).buffer.toString().trim(), expected);
  }
});

test("rotate an ethyl branch without moving the ring or stretching a bond", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  await tool("Ring");
  await click(365, 250);
  await countBonds(6);
  await tool("Bond");
  await drag([401, 250], [437, 250]);
  await drag([437, 250], [468, 232]);
  await countBonds(8);
  await tool("Select");
  const before = await lineGeometry(canvas);
  const options = page.getByRole("menu", { name: "Bond options" });
  const rotate = options.getByRole("menuitem", { name: "Rotate branch…" });
  const controls = page.getByRole("group", { name: "Rotate branch" });
  const pivot = canvas.locator("[data-branch-pivot]");
  const waitForAngle = (angle, tolerance = 0.001) => page.waitForFunction(([angle, tolerance]) => {
    const line = document.querySelectorAll("svg.canvas [data-bond] line")[6];
    const dx = line.x2.baseVal.value - line.x1.baseVal.value;
    const dy = line.y2.baseVal.value - line.y1.baseVal.value;
    return Math.abs(Math.atan2(dy, dx) * 180 / Math.PI - angle) < tolerance;
  }, [angle, tolerance], { timeout: 2500 });
  const open = (x, y) => canvas.click({ button: "right", position: { x, y } });
  await open(365, 281);
  await options.waitFor();
  assert.equal(await rotate.count(), 0);
  await page.keyboard.press("Escape");
  await open(419, 250);
  await rotate.click();
  await controls.waitFor();
  const initialPivot = await pivot.getAttribute("data-branch-pivot");
  const aim = await point([481, 308]);
  await page.mouse.move(...aim);
  await waitForAngle(30);
  await page.keyboard.down("Alt");
  await waitForAngle(Math.atan2(58, 80) * 180 / Math.PI, 0.05);
  await page.keyboard.up("Alt");
  await waitForAngle(30);
  await screenshot(page, "rotate-ethyl-branch-preview.png");
  await controls.getByRole("button", { name: "Switch end" }).click();
  await canvas.locator(`[data-branch-moving="${initialPivot}"]`).waitFor();
  await canvas.press("ArrowLeft");
  await canvas.press("Alt+ArrowLeft");
  await waitForAngle(-31);
  await canvas.press("Escape");
  await controls.waitFor({ state: "detached" });
  assert.deepEqual(await lineGeometry(canvas), before);

  await open(419, 250);
  await rotate.click();
  await controls.waitFor();
  await page.mouse.move(...aim);
  await waitForAngle(30);
  await page.mouse.click(...aim);
  await controls.waitFor({ state: "detached" });
  await waitForAngle(30);
  const after = await lineGeometry(canvas);
  assert.deepEqual(after.slice(0, 6), before.slice(0, 6));
  assert.deepEqual(after[6].slice(0, 2), before[6].slice(0, 2));
  after.forEach((line, index) => near(bondLength(line), bondLength(before[index])));
  await canvas.press("Control+z");
  await waitForAngle(0);
  assert.deepEqual(await lineGeometry(canvas), before);
  await canvas.press("Control+Shift+z");
  await waitForAngle(30);
  assert.deepEqual(await lineGeometry(canvas), after);

  for (const format of ["cdxml", "cdx"]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `rotated-ethylcyclohexane.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    const buffer = await readFile(await download.path());
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(8);
    (await lineGeometry(canvas)).forEach((line, i) => line.forEach((value, j) => near(value, after[i][j], 0.006)));
  }
});

test("preview and apply a side-chain command plan to a live ecdysteroid", async t => {
  const { page, canvas, tools, click, countBonds } = await drawing(t);
  const buffer = await readFile(new URL("../fixtures/transfer/standalone-ecdysteroid.cdxml", import.meta.url));
  const commands = JSON.parse(await readFile(new URL("../fixtures/plans/ecdysteroid-tail-edit.json", import.meta.url), "utf8"));
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({ name: "standalone-ecdysteroid.cdxml",
    mimeType: "application/xml", buffer });
  await countBonds(37);
  const source = new DOMParser().parseFromString(buffer.toString(), "application/xml");
  const endpoint = Array.from(source.getElementsByTagName("n")).find(node => node.getAttribute("id") === "64");
  const location = endpoint.getAttribute("p").split(" ").map(Number);
  const layer = canvas.locator("[data-canvas-layer]");
  const screen = await layer.evaluate((element, [x, y]) => {
    const point = new DOMPoint(x, y).matrixTransform(element.getScreenCTM());
    return [point.x, point.y];
  }, location);
  await page.mouse.click(...screen);
  const artwork = canvas.locator("g[shape-rendering]");
  const beforeArtwork = await artwork.innerHTML();
  const ion = canvas.locator("text").filter({ hasText: /^O-$/ });
  await tools.getByText("Tools", { exact: true }).click();
  await tools.getByRole("button", { name: "Commands…" }).click();
  const panel = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = panel.getByRole("textbox", { name: "Drawing snapshot" });
  const before = JSON.parse(await snapshot.inputValue());
  assert.deepEqual(before.selection, [["nodes", 64]]);
  await panel.getByRole("textbox", { name: "Command plan" }).fill(JSON.stringify({
    version: 1, base: before.revision, commands,
  }));
  await panel.getByRole("button", { name: "Preview commands" }).click();
  const afterImage = panel.getByRole("img", { name: "After commands" });
  await afterImage.waitFor();
  const frame = await afterImage.getAttribute("viewBox");
  await panel.getByText("Preview snapshot", { exact: true }).click();
  const preview = JSON.parse(await panel.getByRole("textbox", { name: "Preview snapshot" }).inputValue());
  assert.deepEqual(preview.selection, before.selection);
  assert.deepEqual(preview.bonds, before.bonds);
  const changed = preview.nodes.filter((node, i) => node.pos.some((value, j) => value !== before.nodes[i].pos[j]));
  assert.deepEqual(changed.map(node => node.id), [58, 60, 62, 64, 66, 68]);
  const oxygen = changed.find(node => node.id === 64);
  assert.equal(oxygen.charge, -1);
  assert.equal(oxygen["hydrogen-count"], 0);
  assert.equal(await artwork.innerHTML(), beforeArtwork);
  await screenshot(page, "ecdysteroid-tail-agent-preview.png");
  await panel.getByRole("button", { name: "Before", exact: true }).click();
  assert.equal(await panel.getByRole("img", { name: "Before commands" }).getAttribute("viewBox"), frame);
  await panel.getByRole("button", { name: "Apply commands" }).click();
  await ion.waitFor();
  assert.deepEqual(JSON.parse(await snapshot.inputValue()).selection, before.selection);
  await panel.getByRole("button", { name: "Close drawing commands" }).click();

  // Finish the edit with the keyboard, using the atom the plan left selected.
  await canvas.press("Equal");
  await ion.waitFor({ state: "detached" });
  await canvas.press("Control+z");
  await ion.waitFor();
  await canvas.press("Control+z");
  await ion.waitFor({ state: "detached" });
  assert.equal(await artwork.innerHTML(), beforeArtwork);
  await canvas.press("Control+Shift+z");
  await ion.waitFor();
  await click(1100, 672);
  await screenshot(page, "ecdysteroid-tail-agent-result.png");

  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `ecdysteroid-tail-agent.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, buffer: await readFile(await download.path()) };
  }
  for (const format of ["cdxml", "cdx"]) {
    const { name, buffer } = await save(format);
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(37);
    await ion.waitFor();
  }
  assert.equal((await save("smiles")).buffer.toString().trim(),
    "CC(C)([O-])CC[C@@H](O)[C@](C)(O)[C@H]1CC[C@@]2(O)C3=CC(=O)[C@@H]4C[C@@H](O)[C@@H](O)C[C@]4(C)[C@H]3CC[C@]12C");
});

test("draw and reverse a coordinate bond and preserve the donor through chemistry exports", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const donor = [296, 240];
  const acceptor = [395, 240];
  await tool("Bond");
  await drag([260, 240], donor);
  await countBonds(1);
  await tool("Nitrogen (N)");
  await click(...donor);
  await click(...acceptor);
  const setLabel = async (position, label) => {
    await page.mouse.move(...await point(position));
    await canvas.press("t");
    const formula = page.getByRole("textbox", { name: "Atom or label" });
    await formula.fill(label);
    await formula.press("Enter");
    await formula.waitFor({ state: "detached" });
  };
  await setLabel(donor, "NH₂");
  await setLabel(acceptor, "Cu⁺");
  const amine = canvas.locator("text").filter({ hasText: /^(NH2|H2N)$/ });
  await amine.waitFor();

  await tools.getByLabel("Bond options", { exact: true }).click();
  const brush = tools.getByRole("button", { name: "Coordinate bond", exact: true });
  assert.equal(await brush.locator("svg polygon").count(), 1);
  await brush.click();
  await drag(donor, acceptor);
  await countBonds(2);
  await amine.waitFor();
  const head = canvas.locator("[data-bond] polygon");
  const vertices = () => head.evaluate(p => p.getAttribute("points").split(" ").map(v => v.split(",").map(Number)));
  const waitForDirection = right => page.waitForFunction(expected => {
    const arrowhead = document.querySelector("svg.canvas [data-bond] polygon");
    return arrowhead?.points.numberOfItems === 4 &&
      (arrowhead.points.getItem(0).x > arrowhead.points.getItem(1).x) === expected;
  }, right);
  const forward = await vertices();
  assert.ok(forward[0][0] > forward[1][0]);
  await page.mouse.move(...await point([335, 240]));
  await page.getByRole("status").getByText("Click to reverse the coordinate bond", { exact: true }).waitFor();
  await click(335, 240);
  await waitForDirection(false);
  await canvas.press("Control+z");
  await amine.waitFor();
  await waitForDirection(true);
  assert.deepEqual(await vertices(), forward);
  await tool("Select");
  await page.mouse.move(...await point([350, 240]));
  await canvas.press("Enter");
  const inspector = page.getByRole("dialog", { name: "Edit bond" });
  await inspector.waitFor();
  await inspector.getByLabel("Stroke", { exact: true }).selectOption({ label: "Coordinate 2 → 1" });
  await waitForDirection(false);
  await inspector.getByRole("button", { name: "Cancel", exact: true }).click();
  await waitForDirection(true);
  await click(660, 350);
  await screenshot(page, "drawn-coordinate-bond.png");

  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `drawn-coordinate-bond.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, buffer: await readFile(await download.path()) };
  }
  const identity = "C[NH2]->[Cu+]";
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  const files = [];
  for (const format of ["cdxml", "cdx", "mol", "sdf"]) files.push(await save(format));
  assert.match(files[0].buffer.toString(), /Order="dative"/);
  for (const { name, buffer } of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(2);
    await waitForDirection(true);
    assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  }
});

test("a ring placed over a drawn NH2 label replaces its hydrogens", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  await tool("Ring");
  await click(300, 230);
  await countBonds(6);
  await tool("Bond");
  await drag([336, 230], [372, 230]);
  await countBonds(7);
  const geometry = await lineGeometry(canvas);
  await page.mouse.move(...await point([372, 230]));
  await canvas.press("t");
  const formula = page.getByRole("textbox", { name: "Atom or label" });
  await formula.fill("NH₂");
  await formula.press("Enter");
  await formula.waitFor({ state: "detached" });
  const amine = canvas.locator("text").filter({ hasText: /^NH2$/ });
  await amine.waitFor();
  if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) {
    await tool("Select");
    await click(660, 350);
    await save("cdxml", "amine-start");
  }

  await tool("5-ring");
  const glyph = await amine.getByText("2", { exact: true }).boundingBox();
  const target = [glyph.x + glyph.width / 2, glyph.y + glyph.height / 2];
  await page.mouse.move(...target);
  await page.getByRole("status").getByText("Replaces 2 hydrogens", { exact: false }).waitFor();
  const ring = canvas.locator("[data-ring-preview]");
  const previewBonds = ring.locator("[data-bond-highlight]");
  await ring.waitFor();
  await previewBonds.nth(4).waitFor();
  assert.equal(await canvas.locator("[data-ring-link-preview]").count(), 0);
  const nitrogen = canvas.locator("text").filter({ hasText: /^N$/ });
  await nitrogen.waitFor();
  await screenshot(page, "ring-on-explicit-amine-preview.png");
  await page.mouse.click(...target);
  await previewBonds.first().waitFor({ state: "detached" });
  await countBonds(12);
  await nitrogen.waitFor();
  assert.deepEqual((await lineGeometry(canvas)).slice(0, 6), geometry.slice(0, 6));
  await canvas.press("Control+z");
  await countBonds(7);
  await amine.waitFor();
  await canvas.press("Control+Shift+z");
  await countBonds(12);
  await tool("Select");
  await click(660, 350);
  await screenshot(page, "ring-on-explicit-amine.png");

  async function save(format, stem = "ring-on-explicit-amine") {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `${stem}.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, buffer: await readFile(await download.path()) };
  }
  assert.equal((await save("smiles")).buffer.toString().trim(), "C1CCC(N2CCCC2)CC1");
  for (const format of ["cdxml", "cdx"]) {
    const { name, buffer } = await save(format);
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(12);
    await nitrogen.waitFor();
    assert.equal((await save("smiles")).buffer.toString().trim(), "C1CCC(N2CCCC2)CC1");
  }
});

test("ring placement on an alcohol and a methyl sprout on pyridine assign the formal charges", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const label = pattern => canvas.locator("text").filter({ hasText: pattern });
  const oxygen = label(/^(O\+|\+O)$/);
  const nitrogen = label(/^(N\+|\+N)$/);
  const alcohol = label(/^(OH|HO)$/);
  const neutralN = label(/^N$/);
  const hover = async locator => {
    const { x, y, width, height } = await locator.boundingBox();
    await page.mouse.move(x + width / 2, y + height / 2);
  };

  await tool("Bond");
  await drag([220, 245], [256, 245]);
  await countBonds(1);
  await page.mouse.move(...await point([256, 245]));
  await canvas.press("t");
  const formula = page.getByRole("textbox", { name: "Atom or label" });
  await formula.fill("OH");
  await formula.press("Enter");
  await formula.waitFor({ state: "detached" });
  await alcohol.waitFor();
  await hover(alcohol);
  await canvas.press("5");
  await countBonds(6);
  await oxygen.waitFor();
  await canvas.press("Control+z");
  await countBonds(1);
  await alcohol.waitFor();
  await tool("5-ring");
  const ink = "#355CAB";
  await (await openColours(tools, "Drawing colour")).getByRole("button", { name: ink, exact: true }).click();
  await hover(alcohol);
  const ring = canvas.locator("[data-ring-preview]");
  await ring.locator("[data-bond-highlight]").nth(4).waitFor();
  assert.deepEqual(await ring.locator("line").evaluateAll(lines => lines.map(line => line.getAttribute("stroke"))),
    Array(5).fill(ink));
  assert.equal(await canvas.locator(`[data-bond] line[stroke="${ink}"]`).count(), 5);
  await oxygen.waitFor();
  assert.equal(await canvas.locator("[data-ring-link-preview]").count(), 0);
  await page.mouse.down();
  await page.mouse.up();
  await countBonds(6);
  await oxygen.waitFor();

  await tool("Benzene");
  await click(710, 245);
  await countBonds(12);
  await tool("Select");
  await page.mouse.move(...await point([674, 245]));
  await canvas.press("n");
  await screenshot(page, "pyridine-before-sprout.png");
  await neutralN.waitFor();
  await hover(neutralN);
  await canvas.press("0");
  await countBonds(13);
  await nitrogen.waitFor();
  await canvas.press("Control+z");
  await countBonds(12);
  await neutralN.waitFor();
  await canvas.press("Control+Shift+z");
  await countBonds(13);
  await nitrogen.waitFor();
  await canvas.press("Control+z");
  await countBonds(12);
  await neutralN.waitFor();
  await tool("Bond");
  await hover(neutralN);
  await page.mouse.down();
  await page.mouse.up();
  await countBonds(13);
  await nitrogen.waitFor();
  await tool("Select");
  await click(990, 460);
  await screenshot(page, "oxonium-and-pyridinium.png");

  const save = async format => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `oxonium-and-pyridinium.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  };
  const checkSmiles = async () =>
    assert.deepEqual((await save("smiles")).buffer.toString().trim().split(".").sort(), ["C[O+]1CCCC1", "C[n+]1ccccc1"]);
  await checkSmiles();
  const files = [await save("cdxml"), await save("cdx")];
  const xml = new DOMParser().parseFromString(files[0].buffer.toString(), "application/xml");
  const charged = Array.from(xml.getElementsByTagName("n")).filter(node => node.getAttribute("Charge") === "1");
  assert.deepEqual(charged.map(node => node.getAttribute("Element")).sort(), ["7", "8"]);
  for (const node of charged) {
    const id = node.getAttribute("id");
    const incident = Array.from(xml.getElementsByTagName("b")).filter(bond =>
      ["B", "E"].some(end => bond.getAttribute(end) === id));
    assert.equal(incident.length, 3);
  }
  for (const file of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(13);
    await oxygen.waitFor();
    await nitrogen.waitFor();
    await checkSmiles();
  }
});

test("text opens at the drawing and selection follows the connected molecule", async t => {
  const { page, canvas, tool, click, point, drag, countBonds } = await drawing(t);
  await tool("Ring");
  await click(380, 260);
  await click(680, 260);
  await countBonds(12);

  const [x, y] = await point([344, 260]);
  await page.mouse.move(x, y);
  await canvas.press("t");
  const atom = page.getByRole("textbox", { name: "Atom or label" });
  await atom.waitFor();
  assert.ok(await atom.evaluate(input => input === document.activeElement));
  const atomBox = await atom.boundingBox();
  near(atomBox.x, x, 8);
  assert.ok(atomBox.y < y && y < atomBox.y + atomBox.height);
  await atom.fill("O");
  await screenshot(page, "inline-atom.png");
  await page.mouse.click(...await point([854, 403]));
  await atom.waitFor({ state: "detached" });
  await canvas.getByText("O", { exact: true }).waitFor();

  await tool("Text");
  await click(365, 365);
  const caption = page.getByRole("textbox", { name: "Caption" });
  await caption.fill("Reaction conditions\nRoom temperature");
  await page.getByRole("dialog", { name: "Place caption" }).getByRole("button", { name: "Place" }).click();
  await caption.waitFor({ state: "detached" });
  const captionInk = canvas.getByText("Reaction conditions", { exact: true });
  await canvas.press("Escape");
  const ink = await captionInk.boundingBox();
  await page.mouse.move(ink.x + ink.width - 5, ink.y + ink.height / 2);
  const outline = canvas.locator("[data-text-highlight]");
  await outline.waitFor();
  const border = await outline.boundingBox();
  assert.ok(border.x < ink.x && border.x + border.width > ink.x + ink.width);
  assert.ok(border.height > ink.height * 1.4);
  await screenshot(page, "caption-hover.png");
  await canvas.press("t");
  await caption.waitFor();
  near((await caption.boundingBox()).x, ink.x, 8);
  await caption.fill("Draft");
  await caption.press("Escape");
  await caption.waitFor({ state: "detached" });
  await captionInk.waitFor();
  await page.mouse.move(...await point([854, 403]));
  await page.mouse.move(ink.x + ink.width - 5, ink.y + ink.height / 2);
  await canvas.press("t");
  await caption.fill("Water, 20 °C");
  await page.mouse.click(...await point([854, 403]));
  await caption.waitFor({ state: "detached" });
  await canvas.getByText("Water, 20 °C", { exact: true }).waitFor();
  await canvas.press("Control+z");
  await captionInk.waitFor();
  await tool("Text");
  await click(365, 460);
  const invalid = page.getByRole("dialog", { name: "Place caption" });
  await caption.fill("Invalid draft");
  await textSettings(invalid);
  await invalid.getByLabel("Caption size in points").fill("0");
  await invalid.getByRole("alert").getByText("Enter a positive text size").waitFor();
  await page.mouse.click(...await point([854, 403]));
  await invalid.waitFor({ state: "detached" });
  assert.equal(await canvas.getByText("Invalid draft", { exact: true }).count(), 0);

  await tool("Bond");
  await page.mouse.move(...await point([380, 229]));
  await canvas.press("Space");
  const frame = canvas.locator("[data-transform-frame] polygon");
  await frame.waitFor();
  const split = (await point([515, 260]))[0];
  assert.ok((await frame.boundingBox()).x < x && (await frame.boundingBox()).x + (await frame.boundingBox()).width < split);
  await canvas.dblclick({ position: { x: 680, y: 229 } });
  await page.waitForFunction(x => document.querySelector("[data-transform-frame] polygon")?.getBoundingClientRect().x > x, split);
  const view = await canvas.locator("[data-canvas-layer]").getAttribute("transform");
  const geometry = await lineGeometry(canvas);
  await page.keyboard.down("Space");
  await drag([644, 260], [675, 310]);
  await page.keyboard.up("Space");
  await page.waitForFunction(view => document.querySelector("[data-canvas-layer]")?.getAttribute("transform") !== view, view);
  assert.deepEqual(await lineGeometry(canvas), geometry);
});

test("rotate newly drawn caption text directly on the canvas", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  await tool("Bond");
  await drag([250, 250], [290, 250]);
  await countBonds(1);
  const bonds = await lineGeometry(canvas);
  await tool("Text");
  await click(350, 290);
  const field = page.getByRole("textbox", { name: "Caption", exact: true });
  await field.fill("Yield in H2O");
  await field.press("Enter");
  await field.waitFor({ state: "detached" });
  const caption = canvas.locator("text").filter({ hasText: "Yield in H2O" });
  const centre = () => caption.evaluate(el => {
    const { x, y, width, height } = el.getBBox();
    const p = new DOMPoint(x + width / 2, y + height / 2).matrixTransform(el.getScreenCTM());
    return [p.x, p.y];
  });
  const [x, y] = await centre();
  await tool("Select");
  await page.mouse.click(x, y);
  const frame = canvas.locator("[data-transform-frame] polygon");
  const grip = canvas.locator('[data-transform-handle="rotate"]');
  await grip.waitFor();
  const [cx, cy] = await frame.evaluate(el => {
    const { x, y, width, height } = el.getBBox();
    const p = new DOMPoint(x + width / 2, y + height / 2).matrixTransform(el.getScreenCTM());
    return [p.x, p.y];
  });
  const handle = await grip.boundingBox();
  const start = [handle.x + handle.width / 2, handle.y + handle.height / 2];
  const radius = cy - start[1];
  const targetAngle = Math.PI * 0.19;
  const target = [cx + radius * Math.sin(targetAngle), cy - radius * Math.cos(targetAngle)];
  const angle = async () => Number((await caption.getAttribute("transform"))?.match(/^rotate\(([^ ]+)/)?.[1] ?? 0);
  const waitAngle = value => page.waitForFunction(value => {
    const text = [...document.querySelectorAll("svg.canvas text")].find(el => el.textContent === "Yield in H2O");
    return text && Math.abs(Number(text.getAttribute("transform")?.match(/^rotate\(([^ ]+)/)?.[1] ?? 0) - value) < 0.05;
  }, value);
  const turn = async () => {
    await page.mouse.move(...start);
    await page.mouse.down();
    await page.mouse.move(...target, { steps: 6 });
    await waitAngle(30);
  };
  await turn();
  await page.keyboard.down("Alt");
  await waitAngle(34.2);
  await screenshot(page, "rotating-new-caption.png");
  await page.keyboard.up("Alt");
  await waitAngle(30);
  await page.keyboard.press("Escape");
  await page.mouse.up();
  await waitAngle(0);
  await turn();
  await page.mouse.up();
  await waitAngle(30);
  const [rx, ry] = await centre();
  near(Math.hypot(rx - x, ry - y), 0, 2);
  assert.deepEqual(await lineGeometry(canvas), bonds);
  await canvas.press("]");
  await waitAngle(45);
  await canvas.press("ControlOrMeta+z");
  await waitAngle(30);
  await canvas.press("ControlOrMeta+z");
  await waitAngle(0);
  await canvas.press("ControlOrMeta+Shift+z");
  await waitAngle(30);
  await canvas.press("ControlOrMeta+Shift+z");
  await waitAngle(45);

  const file = tools.getByText("File", { exact: true });
  for (const format of ["cdxml", "cdx", "svg"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [saved] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `rotated-yield.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await saved.saveAs(resolve(folder, name));
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles({
      name, mimeType: "application/octet-stream", buffer: await readFile(await saved.path()),
    });
    await countBonds(1);
    await caption.waitFor();
    near(await angle(), 45);
    assert.equal(await caption.locator("tspan").filter({ hasText: /^2$/ }).count(), 1);
  }
});

test("resize angled caption type from a canvas corner", async t => {
  const { page, canvas, tools, tool, click, countBonds } = await drawing(t);
  await tool("Benzene");
  await click(270, 250);
  await countBonds(6);
  const bonds = await lineGeometry(canvas);
  await tool("Text");
  await click(380, 290);
  const field = page.getByRole("textbox", { name: "Caption", exact: true });
  await field.fill("Yield in H2O");
  await field.press("Enter");
  await field.waitFor({ state: "detached" });
  const caption = canvas.locator("text").filter({ hasText: "Yield in H2O" });
  await tool("Select");
  await caption.click();
  await canvas.press("]");
  await canvas.press("]");
  const frame = canvas.locator("[data-transform-frame] polygon");
  const grip = canvas.locator('[data-transform-handle="2"]');
  await grip.waitFor();
  await page.waitForFunction(() => [...document.querySelectorAll("svg.canvas text[transform]")].some(el =>
    el.textContent === "Yield in H2O" && el.getAttribute("transform").startsWith("rotate(30 ")));
  const corners = () => frame.evaluate(el => Array.from(el.points, p => {
    const measured = new DOMPoint(p.x, p.y).matrixTransform(el.getScreenCTM());
    return [measured.x, measured.y];
  }));
  const [opposite, , corner] = await corners();
  const angle = Math.PI / 6;
  const axis = [
    corner[0] - opposite[0] - 16 * (Math.cos(angle) - Math.sin(angle)),
    corner[1] - opposite[1] - 16 * (Math.sin(angle) + Math.cos(angle)),
  ];
  const target = corner.map((value, i) => value + 0.47 * axis[i]);
  const waitSize = size => page.waitForFunction(size => {
    const text = [...document.querySelectorAll("svg.canvas text")].find(el => el.textContent === "Yield in H2O");
    return text && Math.abs(Number(text.querySelector("tspan")?.getAttribute("font-size")) - size) < 0.05;
  }, size);
  const startDrag = async () => {
    await page.mouse.move(...corner);
    await page.mouse.down();
    await page.mouse.move(...target, { steps: 6 });
  };
  await startDrag();
  await waitSize(14.7);
  await page.keyboard.down("Shift");
  await waitSize(15);
  near(Math.hypot(...(await corners())[0].map((value, i) => value - opposite[i])), 0, 0.05);
  await page.keyboard.down("Alt");
  await waitSize(19);
  const [a, , b] = await corners();
  for (let i = 0; i < 2; i++) near(a[i] + b[i], opposite[i] + corner[i], 0.05);
  await page.keyboard.up("Alt");
  await waitSize(15);
  await screenshot(page, "resizing-angled-caption.png");
  await page.keyboard.press("Escape");
  await page.mouse.up();
  await waitSize(10);
  await startDrag();
  await waitSize(15);
  await page.mouse.up();
  await page.keyboard.up("Shift");
  await waitSize(15);
  assert.deepEqual(await lineGeometry(canvas), bonds);
  await canvas.press("ControlOrMeta+z");
  await waitSize(10);
  await canvas.press("ControlOrMeta+Shift+z");
  await waitSize(15);

  const file = tools.getByText("File", { exact: true });
  for (const format of ["cdxml", "cdx", "svg"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const name = `resized-caption.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles({
      name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()),
    });
    await countBonds(6);
    await waitSize(15);
    assert.match(await caption.getAttribute("transform"), /^rotate\(30 /);
    near(Number(await caption.locator("tspan").filter({ hasText: /^2$/ }).getAttribute("font-size")), 11.25);
  }
});

test("edit a rotated ChemDraw caption in place and reopen the exported drawing", async t => {
  const { page, canvas, tools, countBonds } = await drawing(t);
  const source = await readFile(new URL("../fixtures/native/expanded-condensed-radical-marks.cdxml", import.meta.url));
  const file = tools.getByText("File", { exact: true });
  const importFile = async (name, buffer) => {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(6);
  };
  await importFile("rotated-captions.cdxml", source);
  const before = canvas.locator("text[transform]").filter({ hasText: "One attachment" });
  await before.waitFor();
  const transform = await before.getAttribute("transform");
  assert.match(transform, /^rotate\(15 /);
  const [x, y] = await before.evaluate(element => {
    const next = element.getStartPositionOfChar(4);
    const position = new DOMPoint(next.x, next.y - 3).matrixTransform(element.getScreenCTM());
    return [position.x, position.y];
  });
  await page.mouse.move(x, y);
  const highlight = canvas.locator('[data-text-highlight="5"]');
  await highlight.waitFor();
  assert.equal(await highlight.getAttribute("transform"), transform);
  await page.keyboard.press("t");
  const caption = page.getByRole("textbox", { name: "Caption", exact: true });
  await caption.waitFor();
  assert.equal(await caption.evaluate(el => el.style.transform), "rotate(15deg)");
  const [entry, controls] = await Promise.all([
    caption.boundingBox(),
    page.getByRole("group", { name: "Text formatting", exact: true }).boundingBox(),
  ]);
  assert.ok(controls.y > entry.y + entry.height || controls.y + controls.height < entry.y);
  await screenshot(page, "editing-rotated-caption.png");
  await page.keyboard.type("X");
  await page.waitForFunction(() => document.querySelector(".caption-input")?.innerText === "One Xattachment");
  await caption.press("ControlOrMeta+Enter");
  await caption.waitFor({ state: "detached" });
  const after = canvas.locator("text[transform]").filter({ hasText: "One Xattachment" });
  await after.waitFor();
  assert.equal(await after.getAttribute("transform"), transform);
  await page.keyboard.press("ControlOrMeta+z");
  await before.waitFor();
  await page.keyboard.press("ControlOrMeta+Shift+z");
  await after.waitFor();

  const exports = [];
  for (const format of ["svg", "cdx", "emf"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const buffer = await readFile(await download.path());
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    const name = `rotated-captions-edited.${format}`;
    if (folder) await download.saveAs(resolve(folder, name));
    if (format === "emf") {
      const records = emfRecords(buffer);
      const transforms = records.filter(record => record.kind === 35);
      assert.ok(transforms.some(({ bytes }) => Math.abs(bytes.readFloatLE(12) - Math.sin(Math.PI / 12)) < 1e-6));
      const text = records.filter(record => record.kind === 84).map(({ bytes }) => {
        const start = bytes.readUInt32LE(48);
        return bytes.toString("utf16le", start, start + 2 * bytes.readUInt32LE(44));
      });
      assert.ok(text.includes("One Xattachment"));
      assert.equal(records.filter(record => record.kind === 42).length, 2);
    } else {
      exports.push([name, buffer]);
    }
  }
  for (const [name, buffer] of exports) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await importFile(name, buffer);
    await after.waitFor();
    assert.equal(await after.getAttribute("transform"), transform);
  }
});

test("format formulas and type superscripts directly in the caption", async t => {
  const { page, canvas, tools, tool, click, point } = await drawing(t);
  await tool("Text");
  await click(300, 220);
  const editor = page.getByRole("dialog", { name: "Place caption", exact: true });
  const caption = editor.getByRole("textbox", { name: "Caption", exact: true });
  const formula = editor.getByRole("button", { name: "Format chemical formulas", exact: true });
  await caption.waitFor();
  assert.ok(await caption.evaluate(el => el === document.activeElement));
  assert.equal(await editor.getAttribute("aria-modal"), null);
  assert.equal(await editor.getByRole("spinbutton").count(), 0);
  assert.equal(await formula.getAttribute("aria-pressed"), "true");
  const field = () => caption.evaluate(el => el.innerText);
  const script = (face, text) => caption.locator(`[data-text-face="${face}"]`).filter({ hasText: text });
  await page.keyboard.type("BF4-");
  await script(32, "4").waitFor();
  await script(64, "−").waitFor();
  assert.equal(await field(), "BF4−");
  const plain = caption.locator('[data-text-face="0"]').first();
  assert.ok((await script(32, "4").boundingBox()).y > (await plain.boundingBox()).y);
  assert.ok((await script(64, "−").boundingBox()).y < (await script(32, "4").boundingBox()).y);

  await caption.press("Shift+Enter");
  await page.keyboard.type("H2O");
  await page.waitForFunction(() => document.querySelector(".caption-input")?.innerText === "BF4−\nH2O");
  await script(32, "2").waitFor();
  await formula.click();
  await caption.locator('[data-text-face="32"], [data-text-face="64"]').first().waitFor({ state: "detached" });
  await formula.click();
  await script(64, "−").waitFor();
  await caption.press("Shift+Enter");
  await page.keyboard.type("x");
  await caption.press("Control+Shift+Equal");
  await page.keyboard.type("3");
  await script(64, "3").waitFor();
  await caption.press("Control+z");
  await script(64, "3").waitFor({ state: "detached" });
  await caption.press("Control+Shift+z");
  await script(64, "3").waitFor();
  await screenshot(page, "inline-formula-editor.png");

  await page.mouse.click(...await point([788, 411]));
  await editor.waitFor({ state: "detached" });
  const ink = canvas.locator("text").filter({ hasText: /BF4−/ });
  await ink.waitFor();
  assert.deepEqual(await ink.locator("tspan").evaluateAll(spans => spans.map(el => el.textContent)),
    ["BF", "4", "−", "H", "2", "O", "x", "3"]);
  const file = tools.getByText("File", { exact: true });
  await file.click();
  await tools.getByLabel("Export format").selectOption("cdxml");
  const [download] = await Promise.all([page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save CDXML", exact: true }).click()]);
  const xml = new DOMParser().parseFromString(await readFile(await download.path(), "utf8"), "application/xml");
  for (const [text, face] of [["4", 32], ["−", 64], ["2", 32], ["3", 64]]) {
    assert.ok(Array.from(xml.getElementsByTagName("s")).some(run =>
      run.textContent.trim() === text && (Number(run.getAttribute("face")) & face) === face));
  }
  await canvas.press("Control+z");
  await ink.waitFor({ state: "detached" });
});

test("drop formula text at the pointer inside a linked reaction caption", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  await tool("Ring");
  await click(220, 350);
  await tool("Benzene");
  await click(810, 350);
  await countBonds(12);
  await tool("Arrow");
  await drag([220, 350], [810, 350]);
  await tool("Text");
  await click(515, 350);
  const start = page.getByRole("textbox", { name: "Reaction condition", exact: true });
  await start.fill("Heat, 20 min");
  await start.locator("span").filter({ hasText: /^Heat, 20 min$/ }).waitFor();
  await start.press("Home");
  for (let i = 0; i < 4; i++) await start.press("Shift+ArrowRight");
  await start.press("ControlOrMeta+i");
  await start.locator('[data-text-face="2"]').filter({ hasText: /^Heat$/ }).waitFor();
  await start.press("Enter");
  await start.waitFor({ state: "detached" });
  const caption = canvas.getByText("Heat, 20 min", { exact: true });
  await caption.click();
  const field = page.getByRole("textbox", { name: "Caption", exact: true });
  const italic = field.locator('[data-text-face="2"]').filter({ hasText: /^Heat$/ });
  await italic.waitFor();
  await field.press("Home");
  const drop = await field.evaluate(input => {
    const selection = document.getSelection();
    const range = document.createRange();
    range.selectNodeContents(input);
    range.setEnd(selection.anchorNode, selection.anchorOffset);
    if (range.toString() !== "") throw new Error("The typing caret must start before Heat");
    const walker = document.createTreeWalker(input, NodeFilter.SHOW_TEXT);
    let offset = "Heat, ".length;
    let node = walker.nextNode();
    while (offset > node.length) {
      offset -= node.length;
      node = walker.nextNode();
    }
    range.setStart(node, offset);
    range.collapse(true);
    const caret = range.getBoundingClientRect();
    const field = input.getBoundingClientRect();
    return { x: caret.x - field.x, y: caret.y - field.y + caret.height / 2 };
  });
  await page.evaluate(() => {
    const source = document.createElement("div");
    source.textContent = "Drag water formula";
    source.draggable = true;
    Object.assign(source.style, { position: "fixed", left: "1100px", top: "525px", zIndex: "10", pointerEvents: "auto" });
    source.addEventListener("dragstart", event => event.dataTransfer.setData("text/plain", "H2O, "));
    document.querySelector(".caption-editor").appendChild(source);
  });
  await page.getByText("Drag water formula", { exact: true }).dragTo(field, { targetPosition: drop });
  const value = () => field.evaluate(input => input.innerText);
  assert.equal(await value(), "Heat, H2O, 20 min");
  const subscript = field.locator('[data-text-face="32"]');
  assert.equal(await subscript.innerText(), "2");
  assert.equal(await italic.innerText(), "Heat");
  await field.press("ControlOrMeta+z");
  await subscript.waitFor({ state: "detached" });
  assert.equal(await value(), "Heat, 20 min");
  await field.press("ControlOrMeta+Shift+z");
  await subscript.waitFor();
  assert.equal(await value(), "Heat, H2O, 20 min");
  await field.press("Enter");
  await field.waitFor({ state: "detached" });
  const captionText = canvas.getByText("Heat, H2O, 20 min", { exact: true });
  await captionText.waitFor();
  await tool("Select");
  await click(1050, 495);
  await canvas.locator("[data-transform-frame]").waitFor({ state: "detached" });
  await screenshot(page, "dropped-condition-formula.png");
  await canvas.press("ControlOrMeta+z");
  await caption.waitFor();
  await canvas.press("ControlOrMeta+Shift+z");
  await captionText.waitFor();

  const save = format => saveChainFixture(page, tools, "dropped-condition-formula", format);
  const file = tools.getByText("File", { exact: true });
  for (const source of [await save("cdxml"), await save("cdx"), await save("svg")]) {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(source);
    await page.getByRole("status").getByText(`Opened ${source.name}`, { exact: false }).waitFor();
    await captionText.waitFor();
    await countBonds(12);
    const xml = new DOMParser().parseFromString((await save("cdxml")).buffer.toString(), "application/xml");
    const [step] = xml.getElementsByTagName("step");
    const id = step.getAttribute("ReactionStepObjectsAboveArrow");
    const condition = [...xml.getElementsByTagName("t")].find(text => text.getAttribute("id") === id);
    assert.equal(condition?.textContent, "Heat, H2O, 20 min");
    const runs = [...condition.getElementsByTagName("s")];
    assert.ok(runs.some(run => run.textContent === "2" && (Number(run.getAttribute("face")) & 96) === 32));
    assert.ok(runs.some(run => run.textContent === "Heat" && (Number(run.getAttribute("face")) & 2) === 2));
  }
});

test("copy, cut and paste styled caption text with editable chemical scripts", async t => {
  const { page, canvas, tools, tool, click } = await drawing(t);
  await page.context().grantPermissions(["clipboard-read", "clipboard-write"]);
  const field = page.getByRole("textbox", { name: "Caption", exact: true });
  const formula = page.getByRole("button", { name: "Format chemical formulas", exact: true });
  const styledRun = (face, value) => field.locator(`[data-text-face="${face}"]`).filter({ hasText: value });
  const select = (from, to) => field.evaluate((input, [from, to]) => {
    const point = target => {
      let node;
      const walker = document.createTreeWalker(input, NodeFilter.SHOW_TEXT);
      while ((node = walker.nextNode())) {
        if (target <= node.length) return [node, target];
        target -= node.length;
      }
      throw new Error("No caption text at selection offset");
    };
    document.getSelection().setBaseAndExtent(...point(from), ...point(to));
  }, [from, to]);
  await tool("Text");
  await click(215, 260);
  await field.fill("Sample H2O");
  await styledRun(32, /^2$/).waitFor();
  await select(0, 6);
  await field.press("ControlOrMeta+i");
  await styledRun(2, /^Sample$/).waitFor();
  await field.press("ControlOrMeta+a");
  await field.press("ControlOrMeta+c");
  assert.equal(await page.evaluate(() => navigator.clipboard.readText()), "Sample H2O");
  await field.press("Enter");
  await field.waitFor({ state: "detached" });

  await click(215, 330);
  await field.fill("Before | After");
  await field.locator("span").filter({ hasText: /^Before \| After$/ }).waitFor();
  await formula.click();
  await formula.and(page.getByRole("button", { pressed: false })).waitFor();
  await select(7, 8);
  await field.press("ControlOrMeta+v");
  const italic = styledRun(2, /^Sample$/);
  const subscript = styledRun(32, /^2$/);
  await italic.waitFor();
  await subscript.waitFor();
  const value = () => field.evaluate(el => el.innerText);
  const transferred = "Before Sample H2O After";
  assert.equal(await value(), transferred);
  await field.press("ControlOrMeta+z");
  await subscript.waitFor({ state: "detached" });
  assert.equal(await value(), "Before | After");
  await field.press("ControlOrMeta+Shift+z");
  await subscript.waitFor();
  assert.equal(await value(), transferred);
  await select(7, 17);
  await field.press("ControlOrMeta+x");
  await subscript.waitFor({ state: "detached" });
  assert.equal(await value(), "Before  After");
  await field.press("ControlOrMeta+z");
  await subscript.waitFor();
  assert.equal(await value(), transferred);
  await field.press("ControlOrMeta+Shift+z");
  await subscript.waitFor({ state: "detached" });
  await field.press("ControlOrMeta+v");
  await subscript.waitFor();
  await italic.waitFor();
  assert.equal(await value(), transferred);

  const putClipboard = (text, html) => page.evaluate(([text, html]) => navigator.clipboard.write([new ClipboardItem({
    "text/plain": new Blob([text], { type: "text/plain" }),
    "text/html": new Blob([html], { type: "text/html" }),
  })]), [text, html]);
  await putClipboard("; x3",
    '; <span style="font:14pt Arial;color:#3F777D"><strong>x</strong><span style="vertical-align:super">3</span></span>');
  await field.press("End");
  await field.press("ControlOrMeta+v");
  await styledRun(1, /^x$/).waitFor();
  await styledRun(64, /^3$/).waitFor();
  const combined = transferred + "; x3";
  assert.equal(await value(), combined);
  await putClipboard(" ordinary", " <strong>different</strong>");
  await field.press("ControlOrMeta+v");
  const waitForText = text => page.waitForFunction(text => document.querySelector(".caption-input")?.innerText === text, text);
  await waitForText(combined + " ordinary");
  await field.press("ControlOrMeta+z");
  await waitForText(combined);

  await field.press("ControlOrMeta+Enter");
  await field.waitFor({ state: "detached" });
  const destination = canvas.getByText(combined, { exact: true });
  await destination.waitFor();
  await tool("Select");
  await click(940, 420);
  await canvas.locator("[data-transform-frame]").waitFor({ state: "detached" });
  await screenshot(page, "styled-caption-clipboard.png");

  const save = format => saveChainFixture(page, tools, "styled-caption-clipboard", format);
  const file = tools.getByText("File", { exact: true });
  for (const input of [await save("cdxml"), await save("cdx"), await save("svg")]) {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(input);
    await page.getByRole("status").getByText(`Opened ${input.name}`, { exact: false }).waitFor();
    await destination.waitFor();
    const importedX = destination.locator("tspan").filter({ hasText: /^x$/ });
    assert.equal(await importedX.getAttribute("font-size"), "14");
    assert.match(await importedX.getAttribute("font-family"), /^Arial,/);
    assert.equal((await importedX.getAttribute("fill")).toUpperCase(), "#3F777D");
    const xml = new DOMParser().parseFromString((await save("cdxml")).buffer.toString(), "application/xml");
    const caption = [...xml.getElementsByTagName("t")].find(text => text.textContent === combined);
    assert.ok(caption);
    const runs = [...caption.getElementsByTagName("s")];
    for (const [value, face] of [["Sample", 2], ["2", 32], ["x", 1], ["3", 64]]) {
      assert.ok(runs.some(run => run.textContent === value && (Number(run.getAttribute("face")) & face) === face),
        `Missing styled run ${value} after reopening ${input.name}`);
    }
  }
});

test("drag a formatted formula within a caption as one edit", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  await tool("Ring");
  await click(220, 350);
  await tool("Benzene");
  await click(810, 350);
  await countBonds(12);
  await tool("Arrow");
  await drag([220, 350], [810, 350]);
  await tool("Text");
  await click(515, 350);
  const field = page.getByRole("textbox", { name: /^(Caption|Reaction condition)$/ });
  const subscript = field.locator('[data-text-face="32"]').filter({ hasText: /^2$/ });
  const italic = field.locator('[data-text-face="2"]').filter({ hasText: /^H$/ });
  const original = "MeOH H2O 20 min";
  const moved = "H2O MeOH 20 min";
  await field.fill(original);
  await subscript.waitFor();
  await field.press("Home");
  for (let i = 0; i < 5; i++) await field.press("ArrowRight");
  await field.press("Shift+ArrowRight");
  await field.press("ControlOrMeta+i");
  await italic.waitFor();
  await field.press("Enter");
  await field.waitFor({ state: "detached" });
  const originalCaption = canvas.getByText(original, { exact: true });
  await originalCaption.click();
  await italic.waitFor();

  const waitForText = text => page.waitForFunction(text => document.querySelector(".caption-input")?.innerText === text, text);
  const dragText = async (start, end, destination, { cancel = false, copy = false } = {}) => {
    const [from, to] = await field.evaluate((input, [start, end, destination]) => {
      const point = target => {
        let node;
        const walker = document.createTreeWalker(input, NodeFilter.SHOW_TEXT);
        while ((node = walker.nextNode())) {
          if (target <= node.length) return [node, target];
          target -= node.length;
        }
        throw new Error("No caption text at selection offset");
      };
      const caret = n => {
        const range = document.createRange();
        range.setStart(...point(n));
        range.collapse(true);
        return range.getBoundingClientRect();
      };
      document.getSelection().setBaseAndExtent(...point(start), ...point(end));
      const first = caret(start), next = caret(start + 1), target = caret(destination);
      window.captionDragStarted = false;
      input.addEventListener("dragstart", () => window.captionDragStarted = true, { once: true });
      return [[(first.left + next.left) / 2, first.top + first.height / 2],
        [target.left - (destination === 0 ? 1 : 0), target.top + target.height / 2]];
    }, [start, end, destination]);
    const copyKey = process.platform === "darwin" ? "Alt" : "Control";
    if (copy === "before") await page.keyboard.down(copyKey);
    await page.mouse.move(...from);
    await page.mouse.down();
    // A held press inside selected text starts a drag on macOS.
    await new Promise(resolve => setTimeout(resolve, 200));
    await page.mouse.move(...to, { steps: 8 });
    await page.waitForFunction(() => window.captionDragStarted);
    if (copy === "during") await page.keyboard.down(copyKey);
    await page.mouse.move(...to);
    if (cancel) await page.keyboard.press("Escape");
    await page.mouse.up();
    if (copy) await page.keyboard.up(copyKey);
  };

  await dragText(5, 9, 0, { cancel: true });
  await waitForText(original);
  await dragText(5, 9, 7);
  await waitForText(original);
  await dragText(5, 9, 0);
  await waitForText(moved);
  await italic.waitFor();
  await subscript.waitFor();
  await field.press("ControlOrMeta+z");
  await waitForText(original);
  await field.press("ControlOrMeta+Shift+z");
  await waitForText(moved);
  await dragText(0, 4, 9);
  await waitForText(original);
  await field.press("ControlOrMeta+z");
  await waitForText(moved);
  for (const copy of ["before", "during"]) {
    await dragText(0, 4, 9, { copy });
    await waitForText("H2O MeOH H2O 20 min");
    assert.equal(await italic.count(), 2);
    assert.equal(await subscript.count(), 2);
    await field.press("ControlOrMeta+z");
    await waitForText(moved);
  }
  await field.press("Enter");
  await field.waitFor({ state: "detached" });
  const caption = canvas.getByText(moved, { exact: true });
  await caption.waitFor();
  await tool("Select");
  await click(925, 495);
  await canvas.locator("[data-transform-frame]").waitFor({ state: "detached" });
  await screenshot(page, "dragged-caption-formula.png");
  await canvas.press("ControlOrMeta+z");
  await originalCaption.waitFor();
  await canvas.press("ControlOrMeta+Shift+z");
  await caption.waitFor();

  const save = format => saveChainFixture(page, tools, "dragged-caption-formula", format);
  const file = tools.getByText("File", { exact: true });
  for (const source of [await save("cdxml"), await save("cdx"), await save("svg")]) {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(source);
    await page.getByRole("status").getByText(`Opened ${source.name}`, { exact: false }).waitFor();
    await caption.waitFor();
    await countBonds(12);
    const xml = new DOMParser().parseFromString((await save("cdxml")).buffer.toString(), "application/xml");
    const [step] = xml.getElementsByTagName("step");
    const id = step.getAttribute("ReactionStepObjectsAboveArrow");
    const text = [...xml.getElementsByTagName("t")].find(caption => caption.getAttribute("id") === id);
    assert.equal(text?.textContent, moved);
    const runs = [...text.getElementsByTagName("s")];
    assert.equal(runs[0].textContent, "H");
    assert.equal(Number(runs[0].getAttribute("face")) & 2, 2);
    assert.equal(runs[1].textContent, "2");
    assert.equal(Number(runs[1].getAttribute("face")) & 96, 32);
  }
});

test("interpret a formatted counterion as editable chemistry", async t => {
  const { page, canvas, tools, tool, click } = await drawing(t);
  await tool("Text");
  await click(300, 220);
  const caption = page.getByRole("textbox", { name: "Caption", exact: true });
  await caption.fill("BF4-");
  await textSettings(page);
  await page.getByRole("button", { name: "Interpret chemically", exact: true }).click();
  await caption.waitFor({ state: "detached" });
  const label = canvas.locator("text").filter({ hasText: /^BF4−$/ });
  await label.waitFor();
  assert.deepEqual(await label.locator("tspan").allTextContents(), ["BF", "4", "−"]);
  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption("smiles");
  const [download] = await Promise.all([page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save SMILES", exact: true }).click()]);
  assert.equal((await readFile(await download.path(), "utf8")).trim(), "F[B-](F)(F)F");
});

test("apply formula text with Enter and grow mixed-size captions to fit", async t => {
  const { page, canvas, tools, tool, click } = await drawing(t);
  const field = page.getByRole("textbox", { name: "Caption", exact: true });
  const formula = page.getByRole("button", { name: "Format chemical formulas", exact: true });
  await tool("Text");
  await click(300, 220);
  await field.fill("BF4-");
  await field.press("Enter");
  await field.waitFor({ state: "detached" });
  await canvas.locator("text").filter({ hasText: /^BF4−$/ }).waitFor();
  await click(430, 220);
  await field.fill("First line");
  await formula.click();
  await field.press("Enter");
  await field.press("x");
  await page.waitForFunction(() => document.querySelector(".caption-input")?.innerText === "First line\nx");
  await field.press("Control+Enter");
  await field.waitFor({ state: "detached" });

  const file = tools.getByText("File", { exact: true });
  await file.click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await file.click();
  await tools.locator('input[type="file"]').setInputFiles({
    name: "mixed-caption-sizes.cdxml", mimeType: "chemical/x-cdxml",
    buffer: Buffer.from('<CDXML LabelSize="10"><page id="1"><t id="2" p="60 60" InterpretChemically="no"><s size="8">a</s><s size="24" face="1">WWW</s><s size="18" face="64">2</s></t></page></CDXML>'),
  });
  const text = canvas.locator("text").filter({ hasText: /^aWWW2$/ });
  await text.waitFor();
  await text.hover();
  await canvas.press("t");
  await field.waitFor();
  const sizes = await field.evaluate(el => {
    const outer = el.getBoundingClientRect();
    return { scrollX: el.scrollWidth - el.clientWidth, scrollY: el.scrollHeight - el.clientHeight,
      fit: [...el.querySelectorAll("span")].every(span => {
        const ink = span.getBoundingClientRect();
        return ink.left >= outer.left - 1 && ink.right <= outer.right + 1;
      }) };
  });
  assert.ok(sizes.scrollX <= 1 && sizes.scrollY <= 1 && sizes.fit, JSON.stringify(sizes));
});

test("edit a repeated letter at the pointed caret and undo with its formatting", async t => {
  const { page, canvas, tools } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  await file.click();
  await tools.locator('input[type="file"]').setInputFiles({
    name: "caption-caret.cdxml", mimeType: "chemical/x-cdxml",
    buffer: Buffer.from('<CDXML><page id="1"><t id="2" p="60 60" InterpretChemically="no"><s face="1">A</s><s>A</s></t></page></CDXML>'),
  });
  const artwork = canvas.locator("text").filter({ hasText: /^AA$/ });
  await artwork.waitFor();
  const box = await artwork.locator("tspan").first().boundingBox();
  await page.mouse.move(box.x + 1, box.y + box.height / 2);
  await canvas.press("t");
  const editor = page.getByRole("dialog", { name: "Edit caption", exact: true });
  const field = editor.getByRole("textbox", { name: "Caption", exact: true });
  await field.waitFor();
  const styled = field.locator('[data-text-face="1"]');
  const normal = field.locator('[data-text-face="0"]');
  const caret = () => field.evaluate(input => {
    const selection = document.getSelection();
    const range = document.createRange();
    range.selectNodeContents(input);
    range.setEnd(selection.anchorNode, selection.anchorOffset);
    return range.toString().length;
  });
  assert.equal(await caret(), 0);
  await field.press("Delete");
  await styled.waitFor({ state: "detached" });
  assert.equal(await normal.innerText(), "A");
  await field.press("Control+z");
  await styled.waitFor();
  assert.equal(await caret(), 0);
  await field.press("Control+Shift+z");
  await styled.waitFor({ state: "detached" });
  assert.equal(await caret(), 0);
  const superButton = editor.getByRole("button", { name: "Superscript", exact: true });
  await field.press("Control+Shift+Equal");
  await page.waitForFunction(el => el.getAttribute("aria-pressed") === "true", await superButton.elementHandle());
  await field.press("ArrowRight");
  await field.press("x");
  await canvas.locator("text").filter({ hasText: /^Ax$/ }).waitFor();
  assert.equal(await normal.innerText(), "Ax");
  await field.press("Control+Enter");
  await field.waitFor({ state: "detached" });
  await canvas.press("Control+z");
  await artwork.waitFor();
  assert.equal(await artwork.locator("tspan").first().getAttribute("font-weight"), "bold");
});

test("draw and edit hydrogen-first formulas as atoms", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const water = canvas.locator("text").filter({ hasText: /^H2O$/ });
  const isotope = canvas.locator("text").filter({ hasText: /^18OH2$/ });
  const formula = page.getByRole("textbox", { name: "Atom or label" });
  const typeAt = async (x, text) => {
    await page.mouse.move(...await point([x, 270]));
    await canvas.press("t");
    await formula.fill(text);
    await formula.press("Enter");
    await formula.waitFor({ state: "detached" });
  };
  const inspectRuns = label => label.locator("tspan").evaluateAll(runs => runs.map(run =>
    [run.textContent, Number(run.getAttribute("y")), Number(run.getAttribute("font-size"))]));

  await tool("Oxygen (O)");
  await click(310, 270);
  await water.waitFor();
  await tool("Nitrogen (N)");
  for (const x of [590, 800]) await click(x, 270);
  await typeAt(590, "H₂O");
  await typeAt(800, "H₂¹⁸O");
  await water.nth(1).waitFor();
  await isotope.waitFor();
  const runs = await inspectRuns(water.first());
  assert.deepEqual(runs.map(([text]) => text), ["H", "2", "O"]);
  assert.equal(runs[0][1], runs[2][1]);
  assert.ok(runs[1][1] > runs[0][1] && runs[1][2] < runs[0][2]);
  const marked = await inspectRuns(isotope);
  assert.equal(marked[0][0], "18");
  assert.ok(marked[0][1] < marked[1][1] && marked[0][2] < marked[1][2]);

  await tool("Bond");
  await drag([590, 270], [554, 270]);
  await countBonds(1);
  await canvas.locator("text").filter({ hasText: /^OH$/ }).waitFor();
  assert.equal(await water.count(), 1);
  await canvas.press("Control+z");
  await countBonds(0);
  await water.nth(1).waitFor();
  await tool("Select");
  await click(1030, 460);
  await screenshot(page, "water-formulas.png");

  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `water-formulas.${format}`));
    return readFile(await download.path());
  }
  const xml = await save("cdxml");
  const binary = await save("cdx");
  const doc = new DOMParser().parseFromString(xml.toString(), "application/xml");
  const nodes = Array.from(doc.getElementsByTagName("n"));
  assert.deepEqual(nodes.map(node => node.getElementsByTagName("t")[0].getAttribute("LabelAlignment")),
    ["Right", "Right", "Left"]);
  assert.equal(nodes[1].getAttribute("NumHydrogens"), "2");
  assert.equal(nodes[2].getAttribute("Isotope"), "18");
  const checkSmiles = async () => {
    assert.deepEqual((await save("smiles")).toString().trim().split(".").sort(), ["O", "O", "[18OH2]"].sort());
  };
  await checkSmiles();
  await save("svg");
  for (const [format, buffer] of [["cdxml", xml], ["cdx", binary]]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await water.first().waitFor({ state: "detached" });
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name: `water-formulas.${format}`,
      mimeType: "application/octet-stream", buffer });
    await water.nth(1).waitFor();
    await isotope.waitFor();
    await checkSmiles();
  }
});

test("pick and export a native charged atom by its visible label", async t => {
  const { page, canvas, tools } = await drawing(t);
  const buffer = await readFile(new URL("../fixtures/native/isolated-formulas.cdxml", import.meta.url));
  const source = new DOMParser().parseFromString(buffer.toString(), "application/xml");
  const atom = Array.from(source.getElementsByTagName("n")).find(node => node.getAttribute("id") === "27");
  const [left, top] = atom.getElementsByTagName("t")[0].getAttribute("BoundingBox").split(" ").map(Number);
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({ name: "isolated-formulas.cdxml",
    mimeType: "application/octet-stream", buffer });
  const hydronium = canvas.locator("text").filter({ hasText: /^OH3\+$/ });
  await hydronium.waitFor();
  const mark = canvas.locator("[data-text-highlight]");
  const screen = async ([x, y]) => canvas.locator("[data-canvas-layer]").evaluate((layer, [x, y]) => {
    const p = new DOMPoint(x, y).matrixTransform(layer.getScreenCTM());
    return [p.x, p.y];
  }, [x, y]);
  const glyph = await hydronium.locator("tspan").first().evaluate(span =>
    [Number(span.getAttribute("x")) + 2, Number(span.getAttribute("y")) - 3]);
  await page.mouse.move(...await screen(glyph));
  await mark.waitFor();
  await page.mouse.move(...await screen([left + 1, top + 1]));
  await mark.waitFor({ state: "detached" });

  await page.mouse.click(...await screen(glyph));
  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save selection as ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `script-label.${format}`));
    return readFile(await download.path());
  }
  const svg = new DOMParser().parseFromString((await save("svg")).toString(), "application/xml");
  const [, croppedTop] = svg.documentElement.getAttribute("viewBox").split(" ").map(Number);
  assert.ok(croppedTop > top - 1, `the SVG frame starts at ${croppedTop} for stored top ${top}`);
  assert.equal(svg.getElementsByTagName("text").length, 1);

  await page.mouse.move(...await screen(glyph));
  await canvas.press("t");
  const input = page.getByRole("textbox", { name: "Atom or label" });
  await input.fill("HO⁻");
  await input.press("Enter");
  await hydronium.waitFor({ state: "detached" });
  const hydroxides = await canvas.locator("text").filter({ hasText: /^OH-$/ }).all();
  assert.equal(hydroxides.length, 2);
  for (const hydroxide of hydroxides) {
    const minus = hydroxide.getByText("-", { exact: true });
    const baseline = Number(await hydroxide.locator("tspan").first().getAttribute("y"));
    assert.ok(Number(await minus.getAttribute("y")) < baseline);
  }
  await screenshot(page, "edited-script-label.png");
  assert.equal((await save("smiles")).toString().trim(), "[OH-]");
  const xml = (await save("cdxml")).toString();
  const exported = new DOMParser().parseFromString(xml, "application/xml").getElementsByTagName("n")[0];
  assert.equal(exported.getAttribute("Charge"), "-1");
  assert.equal(exported.getAttribute("NumHydrogens"), "1");
  const cdx = await save("cdx");
  assert.equal(cdx.subarray(0, 8).toString(), "VjCD0100");
});

test("charge a typed OH label and reopen the editable benzoate", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  await tool("Benzene");
  await click(360, 265);
  await countBonds(6);
  await tool("Bond");
  await drag([396, 265], [432, 265]);
  await tool("Double bond");
  await drag([432, 265], [450, 234]);
  await tool("Bond");
  await drag([432, 265], [450, 296]);
  await countBonds(9);
  await page.mouse.move(...await point([450, 234]));
  await canvas.press("o");
  const site = await point([450, 296]);
  await page.mouse.move(...site);
  await canvas.press("t");
  const formula = page.getByRole("textbox", { name: "Atom or label" });
  await formula.fill("OH");
  await formula.press("Enter");
  await formula.waitFor({ state: "detached" });
  const acid = canvas.locator("text").filter({ hasText: /^OH$/ });
  const ion = canvas.locator("text").filter({ hasText: /^O-$/ });
  await acid.waitFor();
  const baseline = (await lineGeometry(canvas)).slice(0, 6);
  await tool("Select");
  await page.mouse.move(...site);
  await canvas.press("t");
  const inspector = page.getByRole("dialog", { name: "Edit atom", exact: true });
  const properties = inspector.getByRole("button", { name: "Atom properties", exact: true });
  assert.equal(await properties.getAttribute("aria-expanded"), "false");
  assert.ok((await inspector.locator(".atom-label-tools").boundingBox()).width < 110);
  await properties.click();
  const charge = inspector.getByRole("textbox", { name: "Charge", exact: true });
  const hydrogens = inspector.getByRole("textbox", { name: "Hydrogen count", exact: true });
  await charge.fill("-1");
  await ion.waitFor();
  assert.equal(await hydrogens.inputValue(), "0");
  await charge.fill("0");
  await acid.waitFor();
  assert.equal(await hydrogens.inputValue(), "1");
  await hydrogens.fill("2");
  await canvas.locator("text").filter({ hasText: /^OH2$/ }).waitFor();
  await hydrogens.fill("1");
  await acid.waitFor();
  await charge.fill("-1");
  await canvas.locator("text").filter({ hasText: /^OH-$/ }).waitFor();
  await charge.press("Escape");
  await acid.waitFor();

  await page.mouse.move(...site);
  await canvas.press("t");
  await properties.click();
  await charge.fill("-1");
  await ion.waitFor();
  await inspector.getByRole("button", { name: "Apply", exact: true }).click();
  await inspector.waitFor({ state: "detached" });
  await canvas.press("Control+z");
  await acid.waitFor();
  await canvas.press("Control+Shift+z");
  await ion.waitFor();
  await canvas.press("Control+z");
  await acid.waitFor();
  await tool("Select");
  await page.mouse.move(...site);
  await canvas.press("-");
  const circledMinus = canvas.locator('[data-chemical-symbol="circle-minus"]');
  await circledMinus.waitFor();
  await canvas.locator("text").filter({ hasText: /^O$/ }).last().waitFor();
  await ion.waitFor({ state: "detached" });
  assert.deepEqual((await lineGeometry(canvas)).slice(0, 6), baseline);

  await page.mouse.click(...site, { button: "right" });
  const menu = page.getByRole("menu", { name: "Atom options" });
  await menu.getByRole("menuitem", { name: "Increase charge" }).click();
  await acid.waitFor();
  await page.mouse.click(...site, { button: "right" });
  await menu.getByRole("menuitem", { name: "Decrease charge" }).click();
  await ion.waitFor();
  await canvas.press("Control+z");
  await acid.waitFor();
  await canvas.press("Control+Shift+z");
  await ion.waitFor();
  await canvas.press("Control+z");
  await acid.waitFor();
  await page.mouse.move(...site);
  await canvas.press("t");
  await properties.click();
  await charge.fill("-1");
  await inspector.getByRole("button", { name: "Apply", exact: true }).click();
  await inspector.waitFor({ state: "detached" });
  await ion.waitFor();
  await tool("Select");
  await click(700, 420);
  await screenshot(page, "charged-benzoate.png");
  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `charged-benzoate.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, buffer: await readFile(await download.path()) };
  }
  const verifyIdentity = async () =>
    assert.equal((await save("smiles")).buffer.toString().trim(), "O=C([O-])c1ccccc1");
  await verifyIdentity();
  for (const format of ["cdxml", "cdx"]) {
    const { name, buffer } = await save(format);
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(9);
    await ion.waitFor();
    await verifyIdentity();
  }
});

test("all element keys from ChemDraw act at the atom hotspot", async t => {
  const { page, canvas, tool, point, drag } = await drawing(t);
  await tool("Bond");
  await drag([380, 250], [416, 250]);
  await tool("Select");
  await page.mouse.move(...await point([380, 250]));
  for (const [key, element] of [
    ["c", "C"], ["b", "Br"], ["Shift+b", "B"], ["Shift+c", "Cl"], ["f", "F"],
    ["h", "H"], ["i", "I"], ["k", "K"], ["l", "Cl"], ["n", "N"], ["w", "N"],
    ["Shift+n", "Na"], ["o", "O"], ["q", "O"], ["p", "P"], ["s", "S"], ["Shift+s", "Si"], ["d", "D"],
  ]) {
    await canvas.press(key);
    const label = new RegExp(`^(?:H\\d*|\\d+H)?${element}(?:H\\d*|\\d+H)?$`);
    await canvas.locator("text").filter({ hasText: label }).waitFor();
  }
  await canvas.press("h");
  await canvas.getByText("H", { exact: true }).waitFor();
  const before = await canvas.locator("[data-canvas-layer]").getAttribute("transform");
  await page.mouse.move(...await point([760, 530]));
  await canvas.press("f");
  await page.waitForFunction(view => document.querySelector("[data-canvas-layer]")?.getAttribute("transform") !== view, before);
});

function chainCDXML(chainLength) {
  const atoms = Array.from({ length: chainLength }, (_, i) => `<n id="${i + 1}" p="${40 + 14.4 * i} 40"/>`);
  const bonds = atoms.slice(1).map((_, i) => `<b id="${i + 100}" B="${i + 1}" E="${i + 2}"/>`);
  return `<CDXML><page id="1000"><fragment id="1001">${atoms.join("")}${bonds.join("")}</fragment></page></CDXML>`;
}

async function pauseFileReads(page) {
  await page.evaluate(() => {
    const read = File.prototype.text;
    window.delayedFiles = new Map();
    File.prototype.text = function () {
      if (!this.name.startsWith("paused-")) return read.call(this);
      return read.call(this).then(text => new Promise(resolve => {
        window.delayedFiles.set(this.name, () => resolve(text));
      }));
    };
  });
  return {
    pending: name => page.waitForFunction(name => window.delayedFiles.has(name), name),
    finish: name => page.evaluate(name => {
      window.delayedFiles.get(name)();
      return new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve)));
    }, name),
  };
}

test("Undo cancels the latest pending paste and keeps the existing drawing", async t => {
  const { page, canvas, tools, tool, point, click, drag, countBonds } = await drawing(t);
  const status = page.getByRole("status");
  const { pending, finish } = await pauseFileReads(page);
  async function paste(name, chainLength) {
    await canvas.evaluate((element, { name, source }) => {
      const clipboardData = new DataTransfer();
      clipboardData.items.add(new File([source], name, { type: "application/xml" }));
      element.dispatchEvent(new ClipboardEvent("paste", { bubbles: true, cancelable: true, clipboardData }));
    }, { name, source: chainCDXML(chainLength) });
    await pending(name);
  }
  const undo = () => canvas.press("ControlOrMeta+z");
  const redo = () => canvas.press("ControlOrMeta+Shift+z");
  const geometry = () => lineGeometry(canvas);

  await tool("Benzene");
  await click(250, 210);
  await countBonds(6);
  const original = await geometry();
  const selection = canvas.locator("[data-transform-frame]");
  await tool("Select");
  await canvas.press("ControlOrMeta+a");
  await selection.waitFor();
  await page.mouse.move(...await point([720, 360]));
  await paste("paused-first-paste.cdxml", 2);
  await paste("paused-second-paste.cdxml", 4);
  await finish("paused-second-paste.cdxml");
  assert.deepEqual(await geometry(), original);
  await undo();
  await status.getByText(/^(Import cancelled|Undone)$/).waitFor();
  assert.equal(await status.textContent(), "Import cancelled");
  assert.deepEqual(await geometry(), original);
  await selection.waitFor();
  await finish("paused-first-paste.cdxml");
  await countBonds(7);
  const afterPaste = await geometry();
  await undo();
  await countBonds(6);
  assert.deepEqual(await geometry(), original);
  await redo();
  await countBonds(7);
  assert.deepEqual(await geometry(), afterPaste);

  // A newer drawing edit still takes priority over an older read.
  await paste("paused-before-edit.cdxml", 3);
  await tool("Bond");
  await drag([320, 410], [356, 410]);
  await countBonds(8);
  await undo();
  await countBonds(7);
  assert.deepEqual(await geometry(), afterPaste);
  await redo();
  await countBonds(8);
  await undo();
  await countBonds(7);
  await finish("paused-before-edit.cdxml");
  await countBonds(9);

  // The earlier paste reaching the canvas does not supersede the newer request.
  await paste("paused-earlier.cdxml", 2);
  await paste("paused-later.cdxml", 4);
  await finish("paused-earlier.cdxml");
  await countBonds(10);
  const afterEarlierPaste = await geometry();
  await undo();
  await status.getByText("Import cancelled", { exact: true }).waitFor();
  await finish("paused-later.cdxml");
  assert.deepEqual(await geometry(), afterEarlierPaste);
  await undo();
  await countBonds(9);

  // Undo dismisses a preview without removing the last committed import.
  const beforePreview = await geometry();
  const [clientX, clientY] = await point([715, 280]);
  await canvas.evaluate((element, { source, clientX, clientY }) => {
    const dataTransfer = new DataTransfer();
    dataTransfer.items.add(new File([source], "preview.cdxml", { type: "application/xml" }));
    element.dispatchEvent(new DragEvent("drop", {
      bubbles: true, cancelable: true, dataTransfer, clientX, clientY, shiftKey: true,
    }));
  }, { source: chainCDXML(5), clientX, clientY });
  await status.getByText(/Click or press Enter to place/).waitFor();
  await undo();
  await status.getByText("Placement cancelled", { exact: true }).waitFor();
  assert.deepEqual(await geometry(), beforePreview);

  // A single pending paste is undoable from the menu even on an empty drawing.
  await page.evaluate(() => localStorage.clear());
  await page.reload();
  await canvas.waitFor();
  await countBonds(0);
  await pauseFileReads(page);
  await paste("paused-menu-paste.cdxml", 2);
  await tools.getByText("Edit", { exact: true }).click();
  await tool("Undo");
  await status.getByText("Import cancelled", { exact: true }).waitFor();
  await finish("paused-menu-paste.cdxml");
  assert.deepEqual(await geometry(), []);
});

test("switching drawings through history discards delayed imports from the previous drawing", async t => {
  const { page, canvas, tools, tool, point, click, countBonds } = await drawing(t);
  const status = page.getByRole("status");
  const file = tools.getByText("File", { exact: true });
  const { pending, finish } = await pauseFileReads(page);
  const open = async input => {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(input);
  };
  async function sendFile(name, chainLength, method) {
    const [clientX, clientY] = await point([835, 595]);
    await canvas.evaluate((element, { name, source, method, clientX, clientY }) => {
      const data = new DataTransfer();
      data.items.add(new File([source], name, { type: "application/xml" }));
      element.dispatchEvent(method === "paste"
        ? new ClipboardEvent("paste", { bubbles: true, cancelable: true, clipboardData: data })
        : new DragEvent("drop", { bubbles: true, cancelable: true, dataTransfer: data, clientX, clientY,
          shiftKey: method === "preview" }));
    }, { name, source: chainCDXML(chainLength), method, clientX, clientY });
  }
  const undo = () => canvas.press("ControlOrMeta+z");
  const redo = () => canvas.press("ControlOrMeta+Shift+z");
  const geometry = () => lineGeometry(canvas);

  await tool("Benzene");
  await click(245, 290);
  await countBonds(6);
  const original = await geometry();
  const route = await readFile(new URL("../fixtures/transfer/shifted-route.cdxml", import.meta.url));
  await open({ name: "linked-route.cdxml", mimeType: "application/xml", buffer: route });
  await countBonds(12);
  const condition = canvas.getByText("Hydrogenation", { exact: true });
  await condition.waitFor();
  const linked = await geometry();
  await undo();
  await countBonds(6);

  await sendFile("paused-old-paste.cdxml", 2, "paste");
  await sendFile("paused-old-preview.cdxml", 5, "preview");
  await pending("paused-old-paste.cdxml");
  await pending("paused-old-preview.cdxml");
  await finish("paused-old-preview.cdxml");
  assert.deepEqual(await geometry(), original);
  await redo();
  await countBonds(12);
  const notice = await status.textContent();
  await finish("paused-old-paste.cdxml");
  assert.deepEqual(await geometry(), linked);
  assert.equal(notice, "Redone · Import cancelled");

  await undo();
  await countBonds(6);
  assert.deepEqual(await geometry(), original);
  await sendFile("paused-another-old-drop.cdxml", 4, "drop");
  await pending("paused-another-old-drop.cdxml");
  await open({ name: "paused-old-open.cdxml", mimeType: "application/xml", buffer: Buffer.from(chainCDXML(9)) });
  await pending("paused-old-open.cdxml");
  await redo();
  await countBonds(12);
  await status.getByText("Redone · Import cancelled · Open cancelled", { exact: true }).waitFor();

  await sendFile("new-drop.cdxml", 3, "drop");
  await countBonds(14);
  const placed = await geometry();
  await finish("paused-another-old-drop.cdxml");
  await finish("paused-old-open.cdxml");
  assert.deepEqual(await geometry(), placed);
  await condition.waitFor();
  await undo();
  await countBonds(12);
  assert.deepEqual(await geometry(), linked);

  await open({ name: "paused-before-undo.cdxml", mimeType: "application/xml", buffer: Buffer.from(chainCDXML(9)) });
  await pending("paused-before-undo.cdxml");
  await undo();
  await countBonds(6);
  await status.getByText("Undone · Open cancelled", { exact: true }).waitFor();
  await finish("paused-before-undo.cdxml");
  assert.deepEqual(await geometry(), original);
  await redo();
  await countBonds(12);

  const saved = await saveChainFixture(page, tools, "route-after-import-switch", "svg");
  await open(saved);
  await countBonds(12);
  await status.getByText(`Opened ${saved.name}`, { exact: false }).waitFor();
  assert.deepEqual(await geometry(), linked);
  await condition.waitFor();
  await screenshot(page, "route-after-import-switch.png");
});

test("a delayed Open cannot replace newer artwork or a newer file", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const status = page.getByRole("status");
  const { pending, finish } = await pauseFileReads(page);
  async function open(name, chainLength) {
    const buffer = Buffer.from(chainCDXML(chainLength));
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/xml", buffer });
    await pending(name);
  }

  await tool("Benzene");
  await click(210, 210);
  await countBonds(6);
  await open("paused-first.cdxml", 2);
  await status.getByText("Opening paused-first.cdxml…", { exact: true }).waitFor();
  await open("paused-second.cdxml", 3);
  await finish("paused-second.cdxml");
  await status.getByText("Opened paused-second.cdxml", { exact: true }).waitFor();
  await finish("paused-first.cdxml");
  assert.equal(await canvas.locator("[data-bond]").count(), 2);
  assert.equal(await status.textContent(), "Opened paused-second.cdxml");
  await canvas.press("Control+z");
  await countBonds(6);

  await open("paused-while-drawing.cdxml", 5);
  await tool("Bond");
  await drag([380, 380], [416, 380]);
  await countBonds(7);
  await finish("paused-while-drawing.cdxml");
  assert.equal(await canvas.locator("[data-bond]").count(), 7);
  await status.getByText("Drawing changed while opening paused-while-drawing.cdxml", { exact: true }).waitFor();
  await canvas.press("Control+z");
  await countBonds(6);

  await open("paused-during-drag.cdxml", 5);
  await tool("Bond");
  await page.mouse.move(...await point([450, 380]));
  await page.mouse.down();
  await page.mouse.move(...await point([486, 380]));
  await countBonds(7);
  await finish("paused-during-drag.cdxml");
  assert.equal(await canvas.locator("[data-bond]").count(), 7);
  await status.getByText("Finish the current edit, then open paused-during-drag.cdxml again", { exact: true }).waitFor();
  await page.mouse.up();
  await countBonds(7);
  await canvas.press("Control+z");
  await countBonds(6);

  await open("paused-before-escape.cdxml", 5);
  await canvas.press("Escape");
  await status.getByText("Open cancelled", { exact: true }).waitFor();
  await finish("paused-before-escape.cdxml");
  assert.equal(await canvas.locator("[data-bond]").count(), 6);

  await open("paused-before-drop.cdxml", 5);
  const [clientX, clientY] = await point([735, 350]);
  await canvas.evaluate((element, { source, clientX, clientY }) => {
    const dataTransfer = new DataTransfer();
    dataTransfer.items.add(new File([source], "paused-dropped.cdxml", { type: "application/xml" }));
    element.dispatchEvent(new DragEvent("drop", { bubbles: true, cancelable: true, dataTransfer, clientX, clientY }));
  }, { source: chainCDXML(3), clientX, clientY });
  await page.waitForFunction(() => window.delayedFiles.has("paused-dropped.cdxml"));
  await finish("paused-before-drop.cdxml");
  assert.equal(await canvas.locator("[data-bond]").count(), 6);
  await finish("paused-dropped.cdxml");
  await countBonds(8);
  await canvas.press("Control+z");
  await countBonds(6);

  await open("paused-before-new.cdxml", 5);
  await tools.getByText("File", { exact: true }).click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  await finish("paused-before-new.cdxml");
  assert.equal(await canvas.locator("[data-bond]").count(), 0);
  assert.equal(await status.textContent(), "New drawing");
});

test("undo and redo an Open or New drawing with the view of each drawing", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const status = page.getByRole("status");
  const camera = () => canvas.evaluate(element => {
    const box = element.getBoundingClientRect();
    const transform = element.querySelector("[data-canvas-layer]").getScreenCTM();
    const center = new DOMPoint(box.x + box.width / 2, box.y + box.height / 2)
      .matrixTransform(transform.inverse());
    return [center.x, center.y, transform.a];
  });
  const expectCamera = async expected => {
    const actual = await camera();
    actual.forEach((value, i) => near(value, expected[i], 0.001));
  };
  const navigate = async (deltaX, deltaY) => {
    const layer = canvas.locator("[data-canvas-layer]");
    const previous = await layer.getAttribute("transform");
    await page.mouse.move(...await point([540, 340]));
    await page.mouse.wheel(deltaX, deltaY);
    await page.waitForFunction(previous => document.querySelector("[data-canvas-layer]")
      .getAttribute("transform") !== previous, previous);
  };
  const open = async input => {
    await file.click();
    await tools.locator('input[type="file"]').setInputFiles(input);
    await status.getByText(`Opened ${input.name}`, { exact: false }).waitFor();
  };
  const step = async (redo = false) => {
    await canvas.press(redo ? "ControlOrMeta+Shift+z" : "ControlOrMeta+z");
    await status.getByText(redo ? "Redone" : "Undone", { exact: true }).waitFor();
  };

  await tool("Benzene");
  await click(320, 340);
  await tool("Ring");
  await click(710, 340);
  await countBonds(12);
  await tool("Arrow");
  await drag([385, 340], [645, 340]);
  await status.getByText("Reaction step linked", { exact: true }).waitFor();
  await tool("Select");
  const original = await lineGeometry(canvas);
  await navigate(0, -220);
  await navigate(30, 0);
  const routeView = await camera();

  const remote = chainCDXML(3).replace(/ p="([^"]+)"/g, (_, points) => {
    const [x, y] = points.split(/\s+/).map(Number);
    return ` p="${x + 2500} ${y + 1600}"`;
  });
  await open({ name: "distant-chain.cdxml", mimeType: "application/xml", buffer: Buffer.from(remote) });
  await countBonds(2);
  await navigate(0, 260);
  const chainView = await camera();

  await step();
  await countBonds(12);
  assert.deepEqual(await lineGeometry(canvas), original);
  await expectCamera(routeView);
  await step(true);
  await countBonds(2);
  await expectCamera(chainView);

  await file.click();
  await tool("New drawing");
  await countBonds(0);
  const blankView = await camera();
  await tools.getByText("Edit", { exact: true }).click();
  await tool("Undo");
  await status.getByText("Undone", { exact: true }).waitFor();
  await countBonds(2);
  await expectCamera(chainView);
  await step(true);
  await countBonds(0);
  await expectCamera(blankView);
  await step();
  await countBonds(2);

  await tool("Bond");
  await drag([270, 490], [310, 490]);
  await countBonds(3);
  await navigate(80, 0);
  const editedView = await camera();
  await step();
  await countBonds(2);
  await expectCamera(editedView);
  await step(true);
  await countBonds(3);
  await expectCamera(editedView);
  await step();
  await countBonds(2);

  await page.setViewportSize({ width: 970, height: 720 });
  await page.waitForFunction(() => document.querySelector("svg.canvas").getBoundingClientRect().width === 970);
  await step();
  await countBonds(12);
  await expectCamera(routeView);
  await screenshot(page, "restored-drawing-view.png");

  const saved = await saveChainFixture(page, tools, "restored-drawing-view", "svg");
  await open(saved);
  await countBonds(12);
  assert.deepEqual(await lineGeometry(canvas), original);
});

test("open different versions of a route without refitting the saved arrow", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  const status = page.getByRole("status");
  const file = tools.getByText("File", { exact: true });
  const shaft = canvas.locator('path[fill="none"][stroke-width]');
  const condition = canvas.getByText("Hydrogenation", { exact: true });
  const open = async input => {
    await file.click();
    await tools.locator('input[type="file"]').setInputFiles(input);
    await status.getByText(`Opened ${input.name}`, { exact: false }).waitFor();
  };
  const geometry = async () => ({
    bonds: await lineGeometry(canvas),
    shaft: await shaft.getAttribute("d"),
    condition: await condition.evaluate(label => label.closest("text").outerHTML),
  });

  await tool("Benzene");
  await click(190, 350);
  await tool("Ring");
  await click(572, 350);
  await countBonds(12);
  await tool("Arrow");
  await drag([255, 350], [508, 350]);
  await status.getByText("Reaction step linked", { exact: true }).waitFor();
  await tool("Text");
  await click(380, 350);
  const caption = page.getByRole("textbox", { name: "Reaction condition" });
  await caption.fill("Hydrogenation");
  await caption.press("Enter");
  const authored = await saveChainFixture(page, tools, "original-route", "cdxml");
  const modified = new DOMParser().parseFromString(authored.buffer.toString(), "application/xml");
  const step = modified.getElementsByTagName("step").item(0);
  const product = modified.getElementById(step.getAttribute("ReactionStepProducts"));
  assert.ok(product);
  for (const atom of Array.from(product.getElementsByTagName("n"))) {
    const [x, y] = atom.getAttribute("p").split(/\s+/).map(Number);
    atom.setAttribute("p", `${x + 36} ${y}`);
  }
  const shifted = { ...authored, name: "shifted-route.cdxml",
    buffer: Buffer.from(new XMLSerializer().serializeToString(modified)) };
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await writeFile(resolve(folder, shifted.name), shifted.buffer);

  await file.click();
  await tool("New drawing");
  await open(shifted);
  const shiftedOnBlank = await geometry();
  await file.click();
  await tool("New drawing");
  await open(authored);
  const original = await geometry();
  assert.notDeepEqual(shiftedOnBlank.bonds, original.bonds);
  assert.equal(shiftedOnBlank.shaft, original.shaft);
  assert.equal(shiftedOnBlank.condition, original.condition);

  await open(shifted);
  assert.deepEqual(await geometry(), shiftedOnBlank);
  await canvas.press("Control+z");
  await status.getByText("Undone", { exact: true }).waitFor();
  assert.deepEqual(await geometry(), original);
  await canvas.press("Control+Shift+z");
  await status.getByText("Redone", { exact: true }).waitFor();
  assert.deepEqual(await geometry(), shiftedOnBlank);
  await screenshot(page, "opened-shifted-route.png");

  const [x, y] = await canvas.locator("[data-bond] line").last().evaluate(line => {
    const midpoint = new DOMPoint((line.x1.baseVal.value + line.x2.baseVal.value) / 2,
      (line.y1.baseVal.value + line.y2.baseVal.value) / 2).matrixTransform(line.getScreenCTM());
    return [midpoint.x, midpoint.y];
  });
  await page.mouse.dblclick(x, y);
  await canvas.locator("[data-transform-frame]").waitFor();
  await page.mouse.move(x, y);
  await page.mouse.down();
  await page.mouse.move(x - 44, y, { steps: 5 });
  await page.mouse.up();
  const moved = await geometry();
  assert.notEqual(moved.shaft, shiftedOnBlank.shaft);
  assert.notEqual(moved.condition, shiftedOnBlank.condition);
  await canvas.press("Control+z");
  await status.getByText("Undone", { exact: true }).waitFor();
  assert.deepEqual(await geometry(), shiftedOnBlank);
  const saved = await saveChainFixture(page, tools, "unchanged-shifted-route", "svg");
  await open(authored);
  await open(saved);
  assert.deepEqual(await geometry(), shiftedOnBlank);
});

test("draw a frame and a circle with live constraints and reopen the artwork", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  const shapes = canvas.locator("[data-shape]");
  const frame = canvas.locator('[data-shape][stroke="#3B7E88" i]');
  const circle = canvas.locator('[data-shape][stroke="#784F86" i]');
  const arm = async label => {
    await tools.getByText("Tools", { exact: true }).click();
    await tools.getByRole("button", { name: label, exact: true }).click();
  };
  const ink = async colour => (await openColours(tools, "Drawing colour")).getByRole("button", { name: colour, exact: true }).click();
  const bounds = path => path.evaluate(node => {
    const { x, y, width, height } = node.getBBox();
    return [x, y, width, height];
  });
  const checkSize = ([, , width, height], w, h) => {
    near(width, w, 0.01);
    near(height, h, 0.01);
  };
  const waitForFrameSize = (w, h) => page.waitForFunction(([w, h]) => {
    const { width, height } = document.querySelector('svg.canvas [data-shape][stroke="#3B7E88"]')?.getBBox() ?? {};
    return Math.abs(width - w) < 0.01 && Math.abs(height - h) < 0.01;
  }, [w, h]);
  const save = async format => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `drawn-shapes.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, buffer: await readFile(await download.path()) };
  };

  await tool("Ring");
  await click(335, 240);
  await countBonds(6);
  const chemistry = await lineGeometry(canvas);
  await arm("Rectangle");
  await page.locator("svg.canvas.shape-placement").waitFor();
  assert.equal(await canvas.evaluate(element => getComputedStyle(element).cursor), "crosshair");
  await ink("#3B7E88");
  await click(260, 180);
  assert.equal(await shapes.count(), 0);
  const start = await point([260, 180]);
  const end = await point([410, 300]);
  await page.mouse.move(...start);
  await page.mouse.down();
  await page.mouse.move(...end, { steps: 4 });
  await frame.waitFor();
  await page.getByRole("status").getByText(/Release to draw.*Shift makes a square/).waitFor();
  checkSize(await bounds(frame), 60, 48);
  await page.keyboard.down("Shift");
  await waitForFrameSize(60, 60);
  await page.keyboard.down("Alt");
  await waitForFrameSize(120, 120);
  await canvas.press("Escape");
  await frame.waitFor({ state: "detached" });
  await page.mouse.up();
  await page.keyboard.up("Alt");
  await page.keyboard.up("Shift");
  await drag([260, 180], [410, 300]);
  await frame.waitFor();
  const frameBounds = await bounds(frame);
  checkSize(frameBounds, 60, 48);

  await arm("Oval");
  await ink("#784F86");
  await page.mouse.move(...await point([335, 240]));
  await page.mouse.down();
  await page.keyboard.down("Alt");
  await page.keyboard.down("Shift");
  await page.mouse.move(...await point([389, 280]), { steps: 4 });
  await circle.waitFor();
  const circleBounds = await bounds(circle);
  checkSize(circleBounds, 43.2, 43.2);
  near(circleBounds[0] + circleBounds[2] / 2, frameBounds[0] + frameBounds[2] / 2);
  near(circleBounds[1] + circleBounds[3] / 2, frameBounds[1] + frameBounds[3] / 2);
  await page.mouse.up();
  await page.keyboard.up("Shift");
  await page.keyboard.up("Alt");
  assert.deepEqual(await lineGeometry(canvas), chemistry);
  await canvas.press("Control+z");
  await circle.waitFor({ state: "detached" });
  await frame.waitFor();
  await canvas.press("Control+Shift+z");
  await circle.waitFor();
  assert.deepEqual(await bounds(circle), circleBounds);

  await tool("Select");
  await drag([260, 230], [248, 230]);
  const shifted = await bounds(frame);
  near(shifted[0], frameBounds[0] - 4.8, 0.01);
  checkSize(shifted, 60, 48);
  const grip = canvas.locator('[data-transform-handle="2"]');
  await grip.waitFor();
  const { x, y, width, height } = await grip.boundingBox();
  const gripPoint = [x + width / 2, y + height / 2];
  await page.mouse.move(...gripPoint);
  await page.mouse.down();
  await page.mouse.move(gripPoint[0] + 30, gripPoint[1] + 24, { steps: 4 });
  await page.mouse.up();
  const resized = await bounds(frame);
  assert.ok(resized[2] > shifted[2] && resized[3] > shifted[3]);
  near(resized[2] / resized[3], shifted[2] / shifted[3], 0.001);
  await canvas.press("Control+z");
  await waitForFrameSize(60, 48);
  assert.deepEqual(await bounds(frame), shifted);
  assert.deepEqual(await lineGeometry(canvas), chemistry);
  await click(770, 440);
  await screenshot(page, "drawn-shapes.png");

  const exports = [];
  for (const format of ["svg", "cdx", "cdxml"]) exports.push(await save(format));
  const tree = new DOMParser().parseFromString(exports[2].buffer.toString(), "application/xml");
  assert.equal(tree.getElementsByTagName("curve").length, 1);
  assert.equal(Array.from(tree.getElementsByTagName("graphic")).filter(el => el.getAttribute("GraphicType") === "Rectangle").length, 1);
  for (const { name, buffer } of exports) {
    await tools.getByText("File", { exact: true }).click();
    await tools.locator('input[type="file"]').setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await page.getByRole("status").getByText(`Opened ${name}`, { exact: false }).waitFor();
    await countBonds(6);
    assert.equal(await shapes.count(), 2);
    (await bounds(frame)).forEach((value, i) => near(value, shifted[i], 0.01));
    (await bounds(circle)).forEach((value, i) => near(value, circleBounds[i], 0.01));
    assert.equal((await save("smiles")).buffer.toString().trim(), "C1CCCCC1");
  }
});

test("import, drag, and recolour ChemDraw frames without changing the molecule", async t => {
  const { page, canvas, tools, tool, countBonds } = await drawing(t);
  const shapes = canvas.locator("[data-shape]");
  const frame = canvas.locator('[data-shape="502"]');
  const outline = () => frame.getAttribute("d");
  const stroke = () => frame.getAttribute("stroke");
  const waitForOutline = (data, different = false) => page.waitForFunction(([data, different]) => {
    const path = document.querySelector('[data-shape="502"]');
    return path && ((path.getAttribute("d") === data) !== different);
  }, [data, different]);
  const toScreen = position => canvas.locator("[data-canvas-layer]").evaluate((layer, position) => {
    const point = new DOMPoint(...position).matrixTransform(layer.getScreenCTM());
    return [point.x, point.y];
  }, position);
  async function open(name, buffer) {
    await tools.getByText("File", { exact: true }).click();
    await tools.locator('input[type="file"]').setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await page.getByRole("status").getByText(`Opened ${name}`, { exact: false }).waitFor();
  }
  async function save(format, selection = false) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const label = selection ? `Save selection as ${format.toUpperCase()}` : `Save ${format.toUpperCase()}`;
    const [download] = await Promise.all([
      page.waitForEvent("download"), tools.getByRole("button", { name: label, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `edited-graphics${selection ? "-selection" : ""}.${format}`));
    return readFile(await download.path());
  }
  const assertIdentity = async () => assert.equal((await save("smiles")).toString().trim(), "C1=CCC2CCCCC2C1");
  const source = await readFile(new URL("../fixtures/native/graphic-controls-native.cdxml", import.meta.url));
  await open("graphic-controls-native.cdxml", source);
  await countBonds(11);
  await shapes.nth(6).waitFor({ state: "attached" });
  assert.equal(await shapes.count(), 7);
  const originalInk = await outline();
  const originalColour = await stroke();
  await tool("Select");
  const highlight = canvas.locator('[data-shape-highlight="502"]');
  await page.mouse.move(...await toScreen([238.5, 64]));
  await highlight.waitFor({ state: "detached" });
  await page.mouse.move(...await toScreen([238.5, 28]));
  await highlight.waitFor();
  await page.mouse.down();
  await page.mouse.move(...await toScreen([268.5, 68]), { steps: 4 });
  await page.mouse.up();
  await waitForOutline(originalInk, true);
  const draggedInk = await outline();
  const [x, y] = pathPoints(draggedInk)[0];
  near(x, 302, 0.01);
  near(y, 140, 0.01);
  await canvas.press("]");
  await waitForOutline(draggedInk, true);
  const rotatedInk = await outline();

  await (await openColours(tools, "Selection colour")).getByRole("button", { name: "#3B7E88", exact: true }).click();
  await canvas.locator('[data-shape="502"][stroke="#3B7E88" i]').waitFor();
  const selected = await save("cdxml", true);
  await canvas.press("Control+z");
  await canvas.locator(`[data-shape="502"][stroke="${originalColour}"]`).waitFor();
  await canvas.press("Control+z");
  await waitForOutline(draggedInk);
  await canvas.press("Control+z");
  await waitForOutline(originalInk);
  for (let i = 0; i < 3; i++) await canvas.press("Control+Shift+z");
  await waitForOutline(rotatedInk);
  await canvas.locator('[data-shape="502"][stroke="#3B7E88" i]').waitFor();
  await assertIdentity();
  await screenshot(page, "edited-chem-draw-graphics.png");

  const downloadPaths = new Map();
  for (const format of ["cdx", "cdxml", "svg", "emf"]) downloadPaths.set(format, await save(format));
  for (const [format, buffer] of downloadPaths) {
    if (format === "emf") continue;
    await open(`edited-graphics.${format}`, buffer);
    await shapes.nth(6).waitFor({ state: "attached" });
    assert.equal(await shapes.count(), 7);
    const expected = pathPoints(rotatedInk).flat();
    const reopened = pathPoints(await outline()).flat();
    assert.equal(reopened.length, expected.length);
    reopened.forEach((value, i) => near(value, expected[i], 0.01));
    assert.equal((await stroke()).toUpperCase(), "#3B7E88");
    await assertIdentity();
  }
  await open("edited-graphics-selection.cdxml", selected);
  await countBonds(0);
  assert.equal(await shapes.count(), 1);
  assert.equal((await stroke()).toUpperCase(), "#3B7E88");
});

test("transfer a free circle near a molecule without changing any bond orders", async t => {
  const { page, canvas, tools, countBonds } = await drawing(t);
  const status = page.getByRole("status");
  const circle = canvas.locator('[data-shape="504"]');
  async function open(format, buffer) {
    const name = `safe-circle.${format}`;
    await tools.getByText("File", { exact: true }).click();
    await tools.locator('input[type="file"]').setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await status.getByText(`Opened ${name}`, { exact: false }).waitFor();
    await countBonds(11);
    await circle.waitFor();
  }
  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `safe-circle.${format}`));
    return readFile(await download.path());
  }
  const source = await readFile(new URL("../fixtures/transfer/circle-near-molecule.cdxml", import.meta.url));
  await open("cdxml", source);
  const original = pathPoints(await circle.getAttribute("d")).flat();
  const svgName = await circle.evaluate(path => path.tagName.toLowerCase());
  assert.equal(svgName, "path");
  const cdxml = await save("cdxml");
  await status.getByText("Nearby circles and ovals use editable ChemDraw curves", { exact: false }).waitFor();
  const tree = new DOMParser().parseFromString(cdxml.toString(), "application/xml");
  assert.ok(Array.from(tree.getElementsByTagName("curve")).some(el => el.getAttribute("id") === "504"));
  assert.ok(Array.from(tree.getElementsByTagName("graphic")).some(el => el.getAttribute("id") === "505"));
  const cdx = await save("cdx");
  for (const [format, buffer] of [["cdxml", cdxml], ["cdx", cdx]]) {
    await open(format, buffer);
    const actual = pathPoints(await circle.getAttribute("d")).flat();
    assert.equal(actual.length, original.length);
    actual.forEach((value, i) => near(value, original[i], 0.001));
    assert.equal((await save("smiles")).toString().trim(), "C1CCC2CCCCC2C1");
  }
  await screenshot(page, "circle-and-decalin-transfer.png");
});

test("resizing the drawing area keeps the artwork and pointer at the same scale", async t => {
  const { page, canvas, tool, point, drag, countBonds } = await drawing(t);
  await tool("Bond");
  await drag([275, 230], [311, 230]);
  await countBonds(1);
  const matrix = await canvas.evaluate(svg => {
    const line = svg.querySelector("[data-bond] line");
    const get = () => {
      const { a, d, e, f } = line.getScreenCTM();
      return [a, d, e, f];
    };
    const before = get();
    // Measure both transforms in the same frame, before ResizeObserver delivers the change.
    svg.parentElement.style.flex = "0 0 330px";
    return { before, after: get(), height: svg.getBoundingClientRect().height };
  });
  assert.equal(matrix.height, 330);
  assert.deepEqual(matrix.after, matrix.before);
  const endpoint = await lineEnd(canvas, 0, 2);
  await page.mouse.click(...endpoint);
  await countBonds(2);
  const [first, second] = await lineGeometry(canvas);
  assert.deepEqual(first.slice(2), second.slice(0, 2));
  near(bondLength(second), bondLength(first));
  await canvas.press("Escape");
  await page.mouse.move(...await point([705, 175]));
  await canvas.press("f");
  await page.waitForFunction(scale => document.querySelector("[data-canvas-layer]")?.getScreenCTM().a > scale,
    matrix.before[0]);
});

test("wheel navigation stays in the canvas and leaves a bond drag stable", async t => {
  const { page, canvas, tools, tool, drag, countBonds } = await drawing(t);
  const layer = canvas.locator("[data-canvas-layer]");
  const scale = () => layer.evaluate(g => g.getScreenCTM().a);
  await tool("Bond");
  await drag([275, 230], [311, 230]);
  await countBonds(1);
  const original = await lineGeometry(canvas);
  const initialScale = await scale();
  await page.evaluate(() => {
    const footer = document.createElement("footer");
    footer.style.height = "100vh";
    document.body.append(footer);
    window.addEventListener("wheel", event => {
      document.body.dataset.wheel = event.defaultPrevented ? "consumed" : "scroll";
    });
  });
  const wheel = async (dx, dy, draggingAt) => {
    await page.evaluate(() => { delete document.body.dataset.wheel; });
    if (draggingAt) {
      // Playwright's wheel helper omits the held mouse buttons in Chromium.
      const cdp = await page.context().newCDPSession(page);
      const [x, y] = draggingAt;
      await cdp.send("Input.dispatchMouseEvent", { type: "mouseWheel", x, y, buttons: 1, deltaX: dx, deltaY: dy });
      await cdp.detach();
    } else {
      await page.mouse.wheel(dx, dy);
    }
    await page.waitForFunction(() => document.body.dataset.wheel === "consumed");
  };
  const waitForScale = (initial, direction) => page.waitForFunction(([initial, direction]) =>
    direction * (document.querySelector("[data-canvas-layer]").getScreenCTM().a - initial) > 0,
    [initial, direction]);

  const endpoint = await lineEnd(canvas, 0, 2);
  await page.mouse.move(...endpoint.map(Math.round));
  await wheel(0, 160);
  await waitForScale(initialScale, -1);
  const beforePinch = await scale();
  const pageScale = await page.evaluate(() => visualViewport.scale);
  await page.keyboard.down("Control");
  try {
    await wheel(0, -60);
    await waitForScale(beforePinch, 1);
  } finally {
    await page.keyboard.up("Control");
  }
  const zoomed = await lineEnd(canvas, 0, 2);
  zoomed.forEach((coordinate, i) => near(coordinate, endpoint[i], 0.05));
  assert.equal(await page.evaluate(() => visualViewport.scale), pageScale);
  assert.deepEqual(await lineGeometry(canvas), original);

  const zoom = await scale();
  await wheel(42, 0);
  await page.waitForFunction(x => {
    const line = document.querySelector("[data-bond] line");
    return new DOMPoint(line.x2.baseVal.value, line.y2.baseVal.value).matrixTransform(line.getScreenCTM()).x < x - 40;
  }, zoomed[0]);
  const panned = await lineEnd(canvas, 0, 2);
  near(panned[0], zoomed[0] - 42, 0.01);
  near(panned[1], zoomed[1], 0.01);
  near(await scale(), zoom);
  assert.equal(await page.evaluate(() => scrollY), 0);
  assert.deepEqual(await lineGeometry(canvas), original);

  await tool("Select");
  const start = [panned[0] - bondLength(original[0]) * zoom / 2, panned[1]];
  const end = [start[0] + 36, start[1] + 25];
  await page.mouse.move(...start);
  await page.mouse.down();
  await page.mouse.move(...end, { steps: 4 });
  const preview = await lineGeometry(canvas);
  assert.notDeepEqual(preview, original);
  await wheel(0, 180, end);
  near(await scale(), zoom);
  assert.deepEqual(await lineGeometry(canvas), preview);
  await page.mouse.up();
  await page.getByText("Moving both bond ends", { exact: false }).waitFor({ state: "detached" });
  assert.deepEqual(await lineGeometry(canvas), preview);
  await canvas.press("Control+z");
  await page.getByRole("status").getByText("Undone", { exact: true }).waitFor();
  assert.deepEqual(await lineGeometry(canvas), original);
  await canvas.press("Control+Shift+z");
  await page.getByRole("status").getByText("Redone", { exact: true }).waitFor();
  assert.deepEqual(await lineGeometry(canvas), preview);
  near(bondLength((await lineGeometry(canvas))[0]), bondLength(original[0]));

  const saved = await saveChainFixture(page, tools, "wheel-navigation", "svg");
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles(saved);
  await page.getByRole("status").getByText(`Opened ${saved.name}`, { exact: false }).waitFor();
  await countBonds(1);
  assert.equal((await saveChainFixture(page, tools, "wheel-navigation", "smiles")).buffer.toString().trim(), "CC");

  const footer = page.locator("footer").last();
  await footer.scrollIntoViewIfNeeded();
  await footer.hover({ position: { x: 250, y: 350 } });
  const beforeScroll = await page.evaluate(() => scrollY);
  const view = await layer.getAttribute("transform");
  await page.mouse.wheel(0, -160);
  await page.waitForFunction(before => scrollY < before, beforeScroll);
  assert.equal(await layer.getAttribute("transform"), view);
});

test("set point gaps in the inspectors and retain them in both ChemDraw downloads", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const rows = [[180, 450], [240, 525], [300, 450], [360, 525]];
  await tool("Double bond");
  await page.keyboard.down("Alt");
  for (const [row, end] of rows.slice(0, 3)) await drag([400, row], [end, row]);
  await page.keyboard.up("Alt");
  await page.mouse.move(...await point([400, 360]));
  await canvas.press("3");
  await page.keyboard.down("Alt");
  await drag([400, 360], [525, 360]);
  await page.keyboard.up("Alt");
  await countBonds(4);
  await tool("Select");
  const lastBond = canvas.locator("[data-bond]").last();
  await lastBond.locator("line").nth(2).waitFor({ state: "attached" });
  const setGaps = async (dialog, lineWidth, spacing) => {
    await dialog.getByLabel("Line width (pt)", { exact: true }).fill(lineWidth);
    await dialog.getByLabel("Stroke spacing (pt or %)", { exact: true }).fill(spacing);
    await dialog.getByRole("button", { name: "Apply", exact: true }).click();
    await dialog.waitFor({ state: "detached" });
  };
  await canvas.press("Shift+m");
  await setGaps(page.getByRole("dialog", { name: "Drawing style" }), "1.25", "5.5 pt");
  for (const [row] of rows.slice(0, 2)) {
    await page.mouse.move(...await point([425, row]));
    await canvas.press("Enter");
    const edit = page.getByRole("dialog", { name: "Edit bond" });
    await edit.getByText("Dimensions", { exact: true }).click();
    await setGaps(edit, "0.75", "2.25 pt");
  }
  const geometries = () => canvas.locator("[data-bond]").evaluateAll(bonds => bonds.map(bond => {
    const lines = [...bond.querySelectorAll("line")];
    const levels = lines.map(line => line.y1.baseVal.value).sort((a, b) => a - b);
    const length = Math.abs(lines[0].x1.baseVal.value - lines[0].x2.baseVal.value);
    return { gaps: levels.slice(1).map((y, i) => y - levels[i]), length };
  }));
  const check = async () => {
    const geometry = await geometries();
    assert.deepEqual(geometry.map(bond => bond.gaps.length), [1, 1, 1, 2]);
    geometry.forEach(({ gaps, length }, i) => {
      near(length, i % 2 === 0 ? 20 : 50, 0.002);
      gaps.forEach(gap => near(gap, i < 2 ? 2.25 : 5.5, 0.001));
    });
  };
  await check();
  await click(800, 450);
  await screenshot(page, "point-spacing-export.png");
  const files = [];
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  for (const format of ["cdxml", "cdx"]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `point-spacing-export.${format}`;
    if (folder) await download.saveAs(resolve(folder, name));
    files.push({ name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) });
  }
  const xml = new DOMParser().parseFromString(files[0].buffer.toString(), "application/xml");
  assert.equal(xml.documentElement.getAttribute("BondSpacingAbs"), "5.5");
  const bonds = Array.from(xml.getElementsByTagName("b"));
  assert.deepEqual(bonds.map(bond => Number(bond.getAttribute("BondSpacing"))), [11.3, 4.5, 27.5, 11]);
  assert.ok(bonds.every(bond => !bond.hasAttribute("BondSpacingAbs")));
  assert.equal(xml.getElementsByTagName("objecttag").length, 4);
  for (const file of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(4);
    await check();
  }
});

test("keep dashed-double artwork and double-bond chemistry through native export", async t => {
  const { page, canvas, tools, tool, drag, point, countBonds } = await drawing(t);
  const status = page.getByRole("status");
  const inspector = page.getByRole("dialog", { name: "Edit bond" });
  const dashed = canvas.locator("[data-bond] [stroke-dasharray]");
  for (const [y, field] of [[225, "Second stroke"], [345, "Stroke"]]) {
    await tool("Double bond");
    await drag([300, y], [336, y]);
    await tool("Select");
    await page.mouse.move(...await point([318, y]));
    await canvas.press("Enter");
    await inspector.getByLabel(field, { exact: true }).selectOption({ label: "Dashed" });
    await inspector.getByRole("button", { name: "Apply", exact: true }).click();
    await inspector.waitFor({ state: "detached" });
  }
  await countBonds(2);
  assert.equal(await dashed.count(), 3);
  await screenshot(page, "dashed-double-drawing.png");
  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `dashed-doubles.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, buffer: await readFile(await download.path()) };
  }
  const svg = (await save("svg")).buffer.toString();
  assert.equal((svg.match(/stroke-dasharray=/g) ?? []).length, 3);
  const xml = await save("cdxml");
  await status.getByText(/solid strokes in ChemDraw to preserve their bond orders/).waitFor();
  const tree = new DOMParser().parseFromString(xml.buffer.toString(), "application/xml");
  const bonds = Array.from(tree.getElementsByTagName("b"));
  assert.equal(bonds.length, 2);
  for (const bond of bonds) {
    assert.equal(bond.getAttribute("Order"), "2");
    assert.notEqual(bond.getAttribute("Display"), "Dash");
    assert.notEqual(bond.getAttribute("Display2"), "Dash");
    assert.match(bond.getElementsByTagName("objecttag")[0].getAttribute("Name"), /^\/molsketch\/dashed-double\//);
  }
  const nativeName = "dashed-double-transfer.cdx";
  const native = await readFile(new URL(`../fixtures/native/${nativeName}`, import.meta.url));
  for (const { name, buffer } of [xml, await save("cdx"), { name: nativeName, buffer: native }]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name, buffer, mimeType: "application/octet-stream" });
    await status.getByText(`Opened ${name}`, { exact: false }).waitFor();
    await countBonds(2);
    assert.equal(await dashed.count(), 3);
    assert.equal((await save("smiles")).buffer.toString().trim(), "C=C.C=C");
  }
});

test("compact toolbar draws and reopens a filled fused ring reaction", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const checkToolbar = async (width, height) => {
    const sizes = await tools.evaluate(nav => [nav.clientWidth, nav.scrollWidth, nav.getBoundingClientRect().height]);
    assert.deepEqual(sizes.slice(0, 2), [width, width]);
    assert.ok(sizes[2] <= height, `toolbar height ${sizes[2]} exceeds ${height} at ${width}px`);
  };
  for (const width of [1221, 1171, 1100, 1051, 1001, 960, 951]) {
    await page.setViewportSize({ width, height: 700 });
    await checkToolbar(width, 43);
    await tools.getByRole("button", { name: "Select", exact: true }).getByText("Select").waitFor();
  }
  await page.setViewportSize({ width: 720, height: 540 });
  await checkToolbar(720, 75);
  for (const name of ["Select", "Lasso", "Eraser", "Bond", "Double bond", "Wedge bond", "Chain", "Nitrogen (N)",
    "Oxygen (O)", "Chemical symbols", "Ring", "5-ring", "Benzene", "Ring fill", "Arrow", "Brackets", "Text"]) {
    const button = tools.getByRole("button", { name, exact: true });
    const box = await button.boundingBox();
    assert.ok(box && box.width >= 28 && box.x >= 0 && box.x + box.width <= 720 && box.y < 43,
      `${name} stays in the first toolbar row`);
  }
  assert.equal(await tools.getByRole("button", { name: "Double bond", exact: true }).getAttribute("title"), "Double bond (2)");

  await tools.getByRole("button", { name: "Bond", exact: true }).press("ArrowDown");
  const bondOptions = tools.locator(".bond-picker");
  await bondOptions.getByText("Shift+H", { exact: true }).waitFor();
  await page.keyboard.press("Escape");
  await bondOptions.waitFor({ state: "hidden" });
  await canvas.press("?");
  const shortcuts = tools.locator(".shortcuts-list");
  await shortcuts.getByText("B / 2 / 3", { exact: true }).waitFor();
  await page.keyboard.press("Escape");
  await shortcuts.waitFor({ state: "hidden" });

  await tool("Benzene");
  await click(140, 195);
  await click(540, 195);
  await countBonds(12);
  await tools.getByRole("button", { name: "Ring", exact: true }).press("ArrowDown");
  const alternating = tools.getByRole("switch", { name: "Alternating double bonds", exact: true });
  assert.equal(await alternating.getAttribute("aria-checked"), "false");
  await tools.getByRole("button", { name: "5-membered ring", exact: true }).click();
  await drag([150, 164], [150, 130]);
  await countBonds(16);
  await tool("Ring fill");
  const fills = canvas.locator("[data-ring-fill]");
  await fillColour(tools, "#E1ECF3");
  await click(140, 195);
  await fills.first().waitFor();
  await tool("Arrow");
  await drag([140, 195], [540, 195]);
  await page.getByText("Reaction step linked", { exact: true }).waitFor();
  await tool("Select");
  const shaft = await canvas.locator('path[fill="none"][stroke-width]').first().evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() * 0.5).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  await page.mouse.click(...shaft);
  const addCondition = page.getByRole("button", { name: "Add condition…", exact: true });
  await addCondition.waitFor();

  await page.setViewportSize({ width: 360, height: 700 });
  await checkToolbar(360, 108);
  const reaction = page.locator(".reaction-controls > button");
  const rows = await reaction.evaluateAll(buttons => buttons.map(button => button.getBoundingClientRect().y));
  assert.equal(rows.length, 5);
  assert.equal(new Set(rows).size, 1);
  await tool("Arrow");
  const arrowOptions = page.getByRole("group", { name: "Arrow drawing options" });
  await arrowOptions.getByRole("button", { name: "Follow molecules", exact: true }).waitFor();
  const arrowRows = await arrowOptions.getByRole("button").evaluateAll(buttons => buttons.map(button => button.getBoundingClientRect().y));
  assert.equal(arrowRows.length, 4);
  assert.equal(new Set(arrowRows).size, 1);
  await tool("Select");
  await page.mouse.move(...await point([20, 80]));
  await canvas.press("f");
  await addCondition.click();
  const condition = page.getByRole("dialog", { name: "Add reaction condition" });
  const entry = condition.getByRole("textbox", { name: "Reaction condition" });
  await entry.fill("Heat");
  await entry.press("Enter");
  await condition.waitFor({ state: "detached" });
  const caption = canvas.getByText("Heat", { exact: true });
  await caption.waitFor();
  await canvas.press("Escape");
  await screenshot(page, "compact-toolbar-reaction.png");

  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    return readFile(await download.path());
  }
  const expected = "c1ccc2c(c1)CCC2>>c1ccccc1";
  assert.equal((await save("smiles")).toString().trim(), expected);
  const buffer = await save("svg");
  await tools.getByText("File", { exact: true }).click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({ name: "compact-reaction.svg", mimeType: "image/svg+xml", buffer });
  await countBonds(16);
  await caption.waitFor();
  await fills.first().waitFor();
  assert.equal((await save("smiles")).toString().trim(), expected);
});

test("a widened double bond clears its isotope label", async t => {
  const { page, canvas, tools, tool, drag, click, point, countBonds } = await drawing(t);
  await tool("Double bond");
  await page.keyboard.down("Alt");
  await drag([540, 260], [486, 291]);
  await page.keyboard.up("Alt");
  await countBonds(1);
  await tool("Text");
  await click(540, 260);
  const entry = page.getByRole("textbox", { name: "Atom or label" });
  await entry.fill("¹³CH₂");
  await entry.press("Enter");
  const label = canvas.getByText("13CH2", { exact: true });
  await label.waitFor();
  await tool("Select");
  const initial = await lineGeometry(canvas);
  assert.equal(initial.length, 2);
  await page.mouse.move(...await point([510, 277]));
  await canvas.press("Enter");
  const edit = page.getByRole("dialog", { name: "Edit bond" });
  await edit.getByText("Dimensions", { exact: true }).click();
  await edit.getByLabel("Stroke spacing (pt or %)", { exact: true }).fill("6.2 pt");
  await edit.getByRole("button", { name: "Apply", exact: true }).click();
  await edit.waitFor({ state: "detached" });
  const check = async expected => {
    const strokes = await lineGeometry(canvas);
    assert.equal(strokes.length, 2);
    const [a, b] = strokes.map(bondLength);
    assert.ok(Math.abs(a - b) > 1, "Only the stroke heading into the label should shorten");
    if (expected) strokes.flat().forEach((value, i) => near(value, expected.flat()[i], 0.0001));
    return strokes;
  };
  const spaced = await check();
  const status = page.getByRole("status");
  await canvas.press("ControlOrMeta+z");
  await status.getByText("Undone", { exact: true }).waitFor();
  assert.deepEqual(await lineGeometry(canvas), initial);
  await canvas.press("ControlOrMeta+Shift+z");
  await status.getByText("Redone", { exact: true }).waitFor();
  await check(spaced);
  await click(820, 469);
  const save = format => saveChainFixture(page, tools, "isotope-wide-double", format);
  const file = tools.getByText("File", { exact: true });
  assert.equal((await save("smiles")).buffer.toString().trim(), "C=[13CH2]");
  await screenshot(page, "isotope-wide-double.png");
  for (const source of [await save("cdxml"), await save("cdx"), await save("svg")]) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(source);
    await countBonds(1);
    await label.waitFor();
    await check(spaced);
    assert.equal((await save("smiles")).buffer.toString().trim(), "C=[13CH2]");
  }
});

test("a widened crossed double bond clears its isotope label", async t => {
  const { page, canvas, tools, tool, drag, click, point, countBonds } = await drawing(t);
  await tool("Double bond");
  await page.keyboard.down("Alt");
  await drag([540, 260], [486, 291]);
  await page.keyboard.up("Alt");
  await tool("Bond");
  await drag([540, 260], [576, 260]);
  await drag([486, 291], [450, 291]);
  await countBonds(3);
  await tool("Text");
  await click(540, 260);
  const entry = page.getByRole("textbox", { name: "Atom or label" });
  await entry.fill("¹³CH");
  await entry.press("Enter");
  await canvas.getByText("13CH", { exact: true }).waitFor();

  await tool("Select");
  const crossed = canvas.locator("[data-bond]").first();
  const strokes = () => crossed.locator("line").evaluateAll(lines => lines.map(line =>
    ["x1", "y1", "x2", "y2"].map(key => line[key].baseVal.value)));
  const before = await strokes();
  const [x1, y1, x2, y2] = before[0];
  const axisLength = bondLength(before[0]);
  const normal = [-(y2 - y1) / axisLength, (x2 - x1) / axisLength];
  await page.mouse.move(...await point([515, 274]));
  await canvas.press("Enter");
  const edit = page.getByRole("dialog", { name: "Edit bond" });
  await edit.getByLabel("Stroke", { exact: true }).selectOption({ label: "Crossed (unknown E/Z)" });
  await edit.getByText("Dimensions", { exact: true }).click();
  await edit.getByLabel("Stroke spacing (pt or %)", { exact: true }).fill("6.2 pt");
  await page.waitForFunction(([nx, ny]) => {
    const lines = document.querySelector("svg.canvas [data-bond]").querySelectorAll("line");
    if (lines.length !== 2) return false;
    const [a, b] = lines;
    const dx = a.x2.baseVal.value - b.x2.baseVal.value;
    const dy = a.y2.baseVal.value - b.y2.baseVal.value;
    return Math.abs(Math.abs(nx * dx + ny * dy) - 6.2) < 0.001;
  }, normal);
  const preview = await strokes();
  await edit.getByRole("button", { name: "Apply", exact: true }).click();
  await edit.waitFor({ state: "detached" });
  const geometry = await strokes();
  assert.deepEqual(geometry, preview);
  await screenshot(page, "isotope-crossed-double.png");
  assert.equal(geometry.length, 2);
  assert.ok(Math.abs(bondLength(geometry[0]) - bondLength(geometry[1])) > 1,
    "Only the slanted stroke heading into the isotope label should shorten");
  const side = ([x1, y1, x2, y2], x, y) => (x2 - x1) * (y - y1) - (y2 - y1) * (x - x1);
  geometry.forEach((line, i) => {
    const [x1, y1, x2, y2] = geometry[1 - i];
    assert.ok(side(line, x1, y1) * side(line, x2, y2) < 0, "Both strokes still meet inside the cross");
  });

  await canvas.press("ControlOrMeta+z");
  await page.getByRole("status").getByText("Undone", { exact: true }).waitFor();
  assert.deepEqual(await strokes(), before);
  await canvas.press("ControlOrMeta+Shift+z");
  await page.getByRole("status").getByText("Redone", { exact: true }).waitFor();
  assert.deepEqual(await strokes(), geometry);
  const save = format => saveChainFixture(page, tools, "isotope-crossed-double", format);
  assert.equal((await save("smiles")).buffer.toString().trim(), "CC=[13CH]C");
  const svg = await save("svg");
  assert.equal(await paintedBondLabelOverlap(page, svg.buffer.toString(), {
    bondSelector: "[data-bond]:has(line:nth-of-type(2))", labelText: "13CH",
  }), 0, "The two strokes clear the label ink in the actual SVG download");
  const file = tools.getByText("File", { exact: true });
  for (const input of [await save("cdxml"), await save("cdx"), svg]) {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(input);
    await page.getByRole("status").getByText(`Opened ${input.name}`, { exact: false }).waitFor();
    await countBonds(3);
    const reopened = await strokes();
    assert.equal(reopened.length, geometry.length);
    reopened.flat().forEach((value, i) => near(value, geometry.flat()[i], 0.0001));
    assert.equal((await save("smiles")).buffer.toString().trim(), "CC=[13CH]C");
  }
});

test("a widened hollow wedge clears the isotope ink and retains its stereochemistry", async t => {
  const { page, canvas, tools, tool, drag, click, point, countBonds } = await drawing(t);
  await tool("Bond");
  await page.keyboard.down("Alt");
  await drag([450, 250], [492, 226]);
  await page.keyboard.up("Alt");
  await drag([450, 250], [468, 281]);
  await drag([450, 250], [414, 250]);
  await countBonds(3);

  await tool("Text");
  await click(492, 226);
  const entry = page.getByRole("textbox", { name: "Atom or label" });
  await entry.fill("¹⁸OH");
  await entry.press("Enter");
  const label = canvas.getByText("18OH", { exact: true });
  await label.waitFor();
  await tools.getByLabel("More elements", { exact: true }).click();
  await tool("Chlorine (Cl)");
  await click(414, 250);
  await canvas.getByText("Cl", { exact: true }).waitFor();

  await tool("Select");
  await page.mouse.move(...await point([470, 239]));
  await canvas.press("Enter");
  const edit = page.getByRole("dialog", { name: "Edit bond" });
  const wedge = canvas.locator('[data-bond] polygon[fill="none"]');
  const outline = () => wedge.evaluate(polygon => Array.from(polygon.points, ({ x, y }) => [x, y]).flat());
  await edit.getByLabel("Stroke", { exact: true }).selectOption({ label: "Hollow wedge from 1" });
  const standard = await outline();
  await edit.getByText("Dimensions", { exact: true }).click();
  await edit.getByLabel("Bold width (pt)", { exact: true }).fill("4");
  await page.waitForFunction(() => {
    const points = document.querySelector('svg.canvas [data-bond] polygon[fill="none"]')?.points;
    if (!points) return false;
    const [a, b] = Array.from(points);
    return Math.abs(Math.hypot(a.x - b.x, a.y - b.y) - 6) < 0.001;
  });
  const preview = await outline();
  const capDistance = points => {
    const [ax, ay, bx, by] = points;
    const [x, y] = points.slice(-4, -2);
    return Math.hypot((ax + bx) / 2 - x, (ay + by) / 2 - y);
  };
  assert.ok(capDistance(preview) < capDistance(standard) - 0.1,
    "A wider cap pulls back along the axis to clear the oxygen-18 label");
  await edit.getByRole("button", { name: "Apply", exact: true }).click();
  await edit.waitFor({ state: "detached" });
  assert.deepEqual(await outline(), preview);
  await click(820, 469);
  await canvas.locator("[data-transform-frame]").waitFor({ state: "detached" });
  await screenshot(page, "isotope-wide-hollow-wedge.png");
  await canvas.press("ControlOrMeta+z");
  await wedge.waitFor({ state: "detached" });
  await canvas.press("ControlOrMeta+Shift+z");
  assert.deepEqual(await outline(), preview);

  const save = format => saveChainFixture(page, tools, "isotope-wide-hollow-wedge", format);
  const smiles = () => save("smiles").then(({ buffer }) => buffer.toString().trim());
  const identity = await smiles();
  assert.equal(identity, "C[C@H]([18OH])Cl");
  const svg = await save("svg");
  assert.equal(await paintedBondLabelOverlap(page, svg.buffer.toString(), {
    bondSelector: '[data-bond]:has(polygon[fill="none"])', labelText: "18OH",
  }), 0, "The hollow outline clears the isotope ink in the SVG download");
  const file = tools.getByText("File", { exact: true });
  for (const input of [await save("cdxml"), await save("cdx"), svg]) {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(input);
    await page.getByRole("status").getByText(`Opened ${input.name}`, { exact: false }).waitFor();
    await countBonds(3);
    await label.waitFor();
    const reopened = await outline();
    assert.equal(reopened.length, preview.length);
    reopened.forEach((value, i) => near(value, preview[i], 0.0001));
    assert.equal(await smiles(), identity);
  }
});

test("stretching double and triple bonds keeps the stroke spacing fixed", async t => {
  const { page, canvas, tool, drag, point, countBonds } = await drawing(t);
  for (const [key, y, count] of [["2", 220, 2], ["3", 390, 3]]) {
    await canvas.press("Escape");
    await tool("Bond");
    await page.mouse.move(...await point([310, y]));
    await canvas.press(key);
    await drag([310, y], [346, y]);
    const bond = canvas.locator("[data-bond]").last();
    const strokes = () => bond.locator("line").evaluateAll(lines => lines.map(line =>
      [line.x1.baseVal.value, line.x2.baseVal.value, line.y1.baseVal.value]));
    const before = await strokes();
    assert.equal(before.length, count);
    await page.mouse.move(...await point([346, y]));
    await canvas.press("v");
    if (count === 2) await page.keyboard.down("Alt");
    await page.mouse.down();
    if (count === 3) await page.keyboard.down("Alt");
    await page.mouse.move(...await point([432, y]), { steps: 4 });
    await page.mouse.up();
    await page.keyboard.up("Alt");
    const after = await strokes();
    assert.equal(after.length, count);
    assert.ok(after[0][1] - after[0][0] > 2 * (before[0][1] - before[0][0]));
    after.forEach((line, i) => near(line[2], before[i][2]));
  }
  await countBonds(2);
});

test("resize a stereochemical reaction bond without distorting either branch", async t => {
  const { page, canvas, tools, tool, drag, point, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const bonds = canvas.locator("[data-bond]");
  const dialogue = page.getByRole("dialog", { name: "Edit bond", exact: true });
  const length = dialogue.getByRole("textbox", { name: "Length (pt)", exact: true });
  const fixed = dialogue.getByRole("combobox", { name: "Keep fixed", exact: true });
  const save = async (format, label) => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: "Save " + format.toUpperCase(), exact: true }).click()]);
    const name = label + "." + format;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && format !== "smiles") await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  };
  const reopen = async payload => {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(payload);
    await countBonds(10);
  };
  const midBond = bond => bond.locator("line").first().evaluate(line => {
    const p = new DOMPoint((line.x1.baseVal.value + line.x2.baseVal.value) / 2,
      (line.y1.baseVal.value + line.y2.baseVal.value) / 2).matrixTransform(line.getScreenCTM());
    return [p.x, p.y];
  });
  const xmlAtoms = payload => Object.fromEntries(Array.from(new DOMParser()
    .parseFromString(payload.buffer.toString(), "application/xml").getElementsByTagName("n"),
  node => [node.getAttribute("id"), node.getAttribute("p").split(/\s+/).map(Number)]));
  const smiles = async () => (await save("smiles", "identity")).buffer.toString().trim();

  await tool("Bond");
  await drag([300, 300], [336, 300]);
  await drag([300, 300], [282, 331]);
  await drag([336, 300], [354, 269]);
  await drag([354, 269], [390, 269]);
  await countBonds(4);
  await tool("Wedge bond");
  await page.keyboard.down("Alt");
  await drag([354, 269], [336, 238]);
  await page.keyboard.up("Alt");
  await countBonds(5);
  await tool("Select");
  await page.mouse.move(...await point([336, 238]));
  await canvas.press("f");
  await canvas.getByText("F", { exact: true }).waitFor();
  await page.mouse.move(...await point([318, 300]));
  await canvas.press("2");
  await tool("5-ring");
  await drag([727, 300], [756, 267]);
  await countBonds(10);
  await tool("Arrow");
  await drag([315, 300], [727, 300]);
  await page.getByRole("status").getByText("Reaction step linked", { exact: true }).waitFor();
  await tool("Select");

  const bondId = await bonds.first().getAttribute("data-bond");
  const main = canvas.locator('[data-bond="' + bondId + '"]');
  const mark = end => canvas.locator('[data-bond-end="' + end + '"] circle');
  const fixedMark = end => canvas.locator('[data-bond-end="' + end + '"][data-fixed-bond-end]');
  const gap = () => main.locator("line").evaluateAll(lines =>
    Math.abs(lines[1].y1.baseVal.value - lines[0].y1.baseVal.value));
  const identity = await smiles();
  assert.equal(identity, "C/C=C/[C@H](C)F>>C1CCCC1");
  const before = await save("cdxml", "before-exact-bond-length");
  const initialAtoms = xmlAtoms(before);
  const beforeGap = await gap();
  const shaft = canvas.locator('path[fill="none"][stroke-width]').first();
  const originalShaft = await shaft.getAttribute("d");
  const open = async () => {
    await page.mouse.move(...await midBond(main));
    await canvas.press("Enter");
    await length.waitFor();
  };

  await open();
  const originalLength = Number(await length.inputValue());
  near(originalLength, 14.3984375);
  const [a, b] = await Promise.all([mark(1).getAttribute("cx"), mark(2).getAttribute("cx")]).then(xs => xs.map(Number));
  await fixedMark(2).waitFor({ state: "attached" });
  await length.fill("0");
  await dialogue.getByRole("alert").waitFor();
  assert.equal(await dialogue.getByRole("button", { name: "Apply", exact: true }).isDisabled(), true);
  await length.fill("27");
  await dialogue.getByRole("alert").waitFor({ state: "detached" });
  near(Number(await mark(2).getAttribute("cx")), b);
  near(b - Number(await mark(1).getAttribute("cx")), 27);
  await fixed.selectOption({ label: "End 1" });
  await fixedMark(1).waitFor({ state: "attached" });
  near(Number(await mark(1).getAttribute("cx")), a);
  near(Number(await mark(2).getAttribute("cx")) - a, 27);
  near(await gap(), beforeGap);
  await screenshot(page, "exact-bond-length-preview.png");
  await length.press("Escape");
  await dialogue.waitFor({ state: "detached" });
  assert.equal(await shaft.getAttribute("d"), originalShaft);

  await open();
  await fixed.selectOption({ label: "End 1" });
  await length.fill("27");
  await length.press("Enter");
  await dialogue.waitFor({ state: "detached" });
  const resizedShaft = await shaft.getAttribute("d");
  assert.notEqual(resizedShaft, originalShaft);
  near(await gap(), beforeGap);
  assert.equal(await smiles(), identity);
  const xml = await save("cdxml", "exact-bond-length");
  const cdx = await save("cdx", "exact-bond-length");
  const after = xmlAtoms(xml);
  const moved = Object.keys(after).filter(id => Math.abs(after[id][0] - initialAtoms[id][0]) > 0.001);
  assert.equal(moved.length, 4);
  for (const id of Object.keys(after)) {
    near(after[id][0] - initialAtoms[id][0], moved.includes(id) ? 27 - originalLength : 0, 0.003);
    near(after[id][1], initialAtoms[id][1], 0.003);
  }

  await canvas.press("Control+z");
  await page.waitForFunction(d => document.querySelector('svg.canvas path[fill="none"][stroke-width]').getAttribute("d") === d,
    originalShaft);
  await tools.getByText("Tools", { exact: true }).click();
  await tools.getByRole("button", { name: "Commands…", exact: true }).click();
  const commands = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = JSON.parse(await commands.getByLabel("Drawing snapshot").inputValue());
  const selectedBond = snapshot.bonds.find(bond => bond.id === Number(bondId));
  await commands.getByLabel("Command plan").fill(JSON.stringify({ version: 1, base: snapshot.revision, commands: [
    { op: "resize-bond", bond: selectedBond.id, fixed: selectedBond.ends[0], length: 27 },
  ] }));
  await commands.getByRole("button", { name: "Preview commands" }).click();
  const applyCommands = commands.getByRole("button", { name: "Apply commands" });
  await applyCommands.click();
  await page.waitForFunction(d => document.querySelector('svg.canvas path[fill="none"][stroke-width]').getAttribute("d") === d,
    resizedShaft);
  const resulting = JSON.parse(await commands.getByLabel("Drawing snapshot").inputValue());
  assert.deepEqual(resulting.selection, snapshot.selection);
  resulting.nodes.forEach(node => node.pos.forEach((coord, axis) => near(coord, after[node.id][axis], 0.003)));
  await commands.getByRole("button", { name: "Close drawing commands" }).click();

  for (const payload of [xml, cdx]) {
    await reopen(payload);
    near(await gap(), beforeGap, 0.015);
    await open();
    near(Number(await length.inputValue()), 27, 0.001);
    await length.press("Escape");
    assert.equal(await smiles(), identity);
  }

  const ring = bonds.last();
  const ringLength = async () => ring.locator("line").evaluate(line =>
    Math.hypot(line.x2.baseVal.value - line.x1.baseVal.value, line.y2.baseVal.value - line.y1.baseVal.value));
  const beforeRing = await ringLength();
  await page.mouse.move(...await midBond(ring));
  await canvas.press("Enter");
  await dialogue.getByText("Scales the whole molecule around this bond.").waitFor();
  assert.equal(await fixed.count(), 0);
  await length.fill("19");
  await length.press("Enter");
  await dialogue.waitFor({ state: "detached" });
  near(await ringLength(), 19);
  await canvas.press("Control+z");
  await page.waitForFunction(({id, length}) => {
    const line = document.querySelector('svg.canvas [data-bond="' + id + '"] line');
    return line && Math.abs(Math.hypot(line.x2.baseVal.value - line.x1.baseVal.value,
      line.y2.baseVal.value - line.y1.baseVal.value) - length) < 0.00001;
  }, {id: await ring.getAttribute("data-bond"), length: beforeRing});
});

test("make a stereocentre's hydrogen explicit and collapse it without changing configuration", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const deuterium = canvas.getByText("D", { exact: true });
  const status = page.getByRole("status");
  const preview = mode => page.getByRole("region", { name: mode + " explicit hydrogens preview" });
  async function start(mode, ready = true) {
    await tools.getByText("Tools", { exact: true }).click();
    await tools.getByRole("button", { name: mode + " explicit hydrogens…", exact: true }).click();
    const box = preview(mode);
    if (ready) await box.getByRole("button", { name: "After", exact: true, pressed: true }).waitFor();
    else await box.waitFor();
    return box;
  }
  async function save(format, stage) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: "Save " + format.toUpperCase(), exact: true }).click()]);
    const name = stage + "." + format;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && format !== "smiles") await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  const smiles = async () => (await save("smiles", "hydrogen-identity")).buffer.toString().trim();
  async function reopen(payload, bonds) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(payload);
    await countBonds(bonds);
  }
  const atoms = payload => new Map(Array.from(new DOMParser()
    .parseFromString(payload.buffer.toString(), "application/xml").getElementsByTagName("n"), node => [
    node.getAttribute("id"), [node.getAttribute("Element"), node.getAttribute("Isotope"), node.getAttribute("p")],
  ]));

  await tool("Bond");
  await drag([310, 250], [346, 250]);
  await drag([346, 250], [364, 219]);
  await tool("Select");
  await page.mouse.move(...await point([364, 219]));
  await canvas.press("o");
  await canvas.getByText("O", { exact: true }).waitFor();
  await tool("Wedge bond");
  await drag([346, 250], [364, 281]);
  await tool("Select");
  await page.mouse.move(...await point([364, 281]));
  await canvas.press("f");
  await canvas.getByText("F", { exact: true }).waitFor();
  await tool("Bond");
  await drag([495, 250], [531, 250]);
  await tool("Select");
  await page.mouse.move(...await point([531, 250]));
  await canvas.press("d");
  await deuterium.waitFor();
  await countBonds(4);
  await click(346, 250);

  let releaseToolkit;
  const toolkit = new Promise(resolve => { releaseToolkit = resolve; });
  t.after(releaseToolkit);
  await page.route("**/RDKit_minimal.wasm", async route => {
    await toolkit;
    await route.continue();
  });
  const add = await start("Add", false);
  const apply = add.getByRole("button", { name: "Apply hydrogens", exact: true });
  const waitingBounds = await apply.boundingBox();
  assert.equal(await apply.isDisabled(), true);
  assert.equal(await add.getByRole("button", { name: "Before", exact: true }).isDisabled(), true);
  releaseToolkit();
  await countBonds(5);
  const readyBounds = await apply.boundingBox();
  near(readyBounds.x, waitingBounds.x);
  near(readyBounds.y, waitingBounds.y);
  await status.getByText("Added 1 hydrogen", { exact: true }).waitFor();
  await add.getByRole("button", { name: "Before", exact: true }).click();
  await countBonds(4);
  await add.getByRole("button", { name: "After", exact: true }).click();
  await countBonds(5);
  await screenshot(page, "explicit-hydrogen-preview.png");
  await add.getByRole("button", { name: "Cancel", exact: true }).click();
  await countBonds(4);
  const identity = await smiles();
  assert.match(identity, /C\[C@@?H\]\(O\)F/);
  const baseline = atoms(await save("cdxml", "before-explicit-hydrogen"));
  await start("Add");
  await canvas.press("Enter");
  await add.waitFor({ state: "detached" });
  await countBonds(5);
  await canvas.press("Control+z");
  await countBonds(4);
  await canvas.press("Control+Shift+z");
  await countBonds(5);

  const xml = await save("cdxml", "explicit-hydrogen");
  const binary = await save("cdx", "explicit-hydrogen");
  const explicit = atoms(xml);
  for (const [id, atom] of baseline) assert.deepEqual(explicit.get(id), atom);
  assert.equal(explicit.size, baseline.size + 1);
  for (const payload of [xml, binary]) {
    await reopen(payload, 5);
    await deuterium.waitFor();
    const collapse = await start("Collapse");
    await countBonds(4);
    await status.getByText("Collapsed 1 hydrogen", { exact: true }).waitFor();
    await collapse.getByRole("button", { name: "Apply hydrogens", exact: true }).click();
    await collapse.waitFor({ state: "detached" });
    assert.equal(await smiles(), identity);
    await deuterium.waitFor();
    await canvas.press("Control+z");
    await countBonds(5);
    await canvas.press("Control+Shift+z");
    await countBonds(4);
    assert.equal(await smiles(), identity);
  }
  await save("cdxml", "collapsed-hydrogen");

  await tools.getByText("Tools", { exact: true }).click();
  await tools.getByRole("button", { name: "Commands…", exact: true }).click();
  const commands = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = () => commands.getByLabel("Drawing snapshot").inputValue().then(JSON.parse);
  const compact = await snapshot();
  const fluorine = compact.nodes.find(node => node.elem === "F").id;
  const chiral = compact.bonds.find(bond => bond.ends.includes(fluorine)).ends.find(atom => atom !== fluorine);
  await commands.getByLabel("Command plan").fill(JSON.stringify({ version: 1, base: compact.revision,
    commands: [{ op: "hydrogens", mode: "explicit", items: [["nodes", chiral]] }] }));
  await commands.getByRole("button", { name: "Preview commands" }).click();
  await commands.getByRole("button", { name: "Apply commands" }).click();
  await countBonds(5);
  assert.deepEqual((await snapshot()).selection, compact.selection);
  await commands.getByRole("button", { name: "Close drawing commands" }).click();
  await canvas.press("Control+z");
  await countBonds(4);
  assert.equal(await smiles(), identity);
});

test("an empty selection sets the colour for new strokes", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const preset = "#E54438", selectionColour = "#21773F", custom = "#873D91", customSelection = "#19486F";
  const openDrawingColour = () => openColours(tools, "Drawing colour");
  const swatch = (palette, name) => palette.getByRole("button", { name, exact: true });
  async function chooseCustom(palette, colour) {
    const hex = palette.getByRole("textbox", { name: "Hex colour", exact: true });
    await hex.fill("#");
    await palette.locator("button[type=submit]:disabled").waitFor();
    await hex.press("Enter");
    assert.equal(await palette.isVisible(), true);
    await hex.fill(colour);
    await hex.press("Enter");
    await palette.waitFor({ state: "hidden" });
  }
  const strokes = canvas.locator("[data-bond] line");
  const inColour = colour => canvas.locator(`[data-bond] line[stroke="${colour}"]`);
  await tool("Bond");
  await drag([200, 200], [236, 200]);
  await countBonds(1);

  await swatch(await openDrawingColour(), preset).click();
  assert.equal(await strokes.first().getAttribute("stroke"), "#000000");
  await canvas.press("Control+z");
  await countBonds(0);
  await canvas.press("Control+Shift+z");
  await countBonds(1);
  const start = await point([310, 200]);
  const end = await point([346, 200]);
  await page.mouse.move(...start);
  await page.mouse.down();
  await page.mouse.move(...end, { steps: 4 });
  await inColour(preset).first().waitFor({ state: "attached" });
  await page.mouse.up();
  await countBonds(2);
  await page.mouse.move(...end);
  await canvas.press("0");
  await countBonds(3);
  await inColour(preset).nth(1).waitFor({ state: "attached" });

  await tool("Ring");
  await page.mouse.move(...await point([570, 240]));
  const ringPreview = canvas.locator("polygon[data-ring-preview]");
  await ringPreview.waitFor();
  assert.equal(await ringPreview.evaluate(node => getComputedStyle(node).stroke), "rgb(229, 68, 56)");
  await page.keyboard.down("Shift");
  const innerStroke = canvas.locator("[data-ring-double-preview]").first();
  await innerStroke.waitFor({ state: "attached" });
  assert.equal(await innerStroke.evaluate(node => getComputedStyle(node).stroke), "rgb(229, 68, 56)");
  await page.keyboard.up("Shift");
  await click(570, 240);
  await countBonds(9);
  assert.equal(await inColour(preset).count(), 8);
  await tool("Chain");
  await drag([180, 336], [273, 336]);
  await countBonds(12);
  assert.equal(await inColour(preset).count(), 11);

  await tool("Select");
  const a = await lineEnd(canvas, 0, 1), b = await lineEnd(canvas, 0, 2);
  const selectFirstBond = () => page.mouse.click((a[0] + b[0]) / 2, (a[1] + b[1]) / 2);
  await selectFirstBond();
  const selectionPalette = await openColours(tools, "Selection colour");
  await selectionPalette.getByText("Selected artwork", { exact: true }).waitFor();
  await swatch(selectionPalette, selectionColour).click();
  await inColour(selectionColour).waitFor({ state: "attached" });
  assert.equal(await inColour(preset).count(), 11);
  await click(890, 490);
  const drawingPalette = await openDrawingColour();
  await drawingPalette.getByText("New artwork", { exact: true }).waitFor();
  assert.equal(await swatch(drawingPalette, preset).getAttribute("aria-pressed"), "true");
  await chooseCustom(drawingPalette, custom);

  await tool("Arrow");
  await drag([430, 340], [535, 340]);
  const shaft = canvas.locator(`path[fill="none"][stroke="${custom}"]`);
  await shaft.waitFor({ state: "attached" });
  await page.getByRole("button", { name: "Plus sign", exact: true }).click();
  await page.mouse.move(...await point([565, 340]));
  const plusPreview = canvas.locator("[data-plus-preview] line");
  await plusPreview.nth(1).waitFor({ state: "attached" });
  assert.deepEqual(await plusPreview.evaluateAll(lines => lines.map(line => line.getAttribute("stroke"))), [custom, custom]);
  await click(565, 340);
  await plusPreview.first().waitFor({ state: "detached" });
  assert.equal(await canvas.locator(`g[shape-rendering] line[stroke="${custom}"]`).count(), 2);
  await tool("Text");
  await click(420, 390);
  const caption = page.getByRole("dialog", { name: "Place caption" });
  await caption.getByRole("textbox", { name: "Caption" }).fill("Heat");
  await caption.getByRole("button", { name: "Place", exact: true }).click();
  await canvas.locator(`text[fill="${custom}"]`).filter({ hasText: "Heat" }).waitFor();
  await canvas.press("Control+z");
  await canvas.getByText("Heat", { exact: true }).waitFor({ state: "detached" });
  assert.equal(await shaft.count(), 1);
  await tool("Select");
  await selectFirstBond();
  await chooseCustom(await openColours(tools, "Selection colour"), customSelection);
  await inColour(customSelection).waitFor({ state: "attached" });
  await click(890, 490);
  const reset = await openDrawingColour();
  assert.equal(await swatch(reset, customSelection).getAttribute("aria-pressed"), "false");
  assert.equal(await swatch(reset, custom).getAttribute("aria-pressed"), "true");
  await screenshot(page, "drawing-colour-palette.png");
  await swatch(reset, "#000000").click();
  await tool("Bond");
  await drag([650, 400], [686, 400]);
  await countBonds(13);
  await inColour("#000000").waitFor({ state: "attached" });
  assert.equal(await inColour(preset).count(), 11);
  assert.equal(await inColour(customSelection).count(), 1);
  await screenshot(page, "drawing-colour-workflow.png");
});

test("colour a whole molecule, one bond, and a ring interior from the two palettes", async t => {
  const { page, canvas, tools, tool, click, countBonds } = await drawing(t);
  const stroke = canvas.locator("[data-bond] line");
  const colourOf = index => stroke.nth(index).getAttribute("stroke");
  const paint = async (palette, value) => palette.getByRole("button", { name: value, exact: true }).click();
  const selectionPalette = () => openColours(tools, "Selection colour");
  const fillPalette = () => openColours(tools, "Ring fill colours");
  const hex = palette => palette.getByRole("textbox", { name: "Hex colour", exact: true });
  const bondsAt = async index => {
    const [a, b] = await Promise.all([lineEnd(canvas, index, 1), lineEnd(canvas, index, 2)]);
    return a.map((value, i) => (value + b[i]) / 2);
  };
  const colourCount = (colour, count) => page.waitForFunction(([colour, count]) => {
    return [...document.querySelectorAll("svg.canvas [data-bond] line")]
      .filter(line => line.getAttribute("stroke")?.toUpperCase() === colour).length === count;
  }, [colour, count]);
  const fills = canvas.locator("[data-ring-fill]");
  const fill = colour => canvas.locator(`[data-ring-fill][fill="${colour}" i]`);
  const rgb = hex => `rgb(${[1, 3, 5].map(i => parseInt(hex.slice(i, i + 2), 16)).join(", ")})`;
  const verifySwatches = async palette => {
    const swatches = await palette.locator(".colour-swatch").evaluateAll(buttons => buttons
      .filter(button => button.getAttribute("aria-label").startsWith("#"))
      .map(button => [button.getAttribute("aria-label"), getComputedStyle(button.firstElementChild).backgroundColor]));
    assert.ok(swatches.length >= 6);
    for (const [hex, colour] of swatches) assert.equal(colour, rgb(hex));
  };

  await tool("Ring");
  await click(320, 240);
  await click(620, 240);
  await countBonds(12);
  await tool("Select");
  await click(500, 390);
  const empty = await openColours(tools, "Drawing colour");
  await paint(empty, "#000000");
  await page.mouse.dblclick(...await bondsAt(0));
  const palette = await selectionPalette();
  const swatches = palette.locator(".colour-swatch");
  assert.equal(await swatches.count(), 9);
  assert.deepEqual(await swatches.allTextContents(), Array(9).fill(""));
  await verifySwatches(palette);
  await screenshot(page, "selection-colour-palette.png");
  await paint(palette, "#E54438");
  await colourCount("#E54438", 6);
  await colourCount("#000000", 6);
  const strokeChip = tools.locator(".selection-colour-menu > summary .colour-chip:visible");
  assert.equal(await strokeChip.evaluate(node => getComputedStyle(node).backgroundColor), rgb("#E54438"));
  await canvas.press("Control+z");
  await colourCount("#E54438", 0);
  await canvas.press("Control+Shift+z");
  await colourCount("#E54438", 6);

  await page.mouse.click(...await bondsAt(6));
  const oneBond = await selectionPalette();
  await hex(oneBond).fill("invalid");
  await oneBond.locator("button[type=submit]:disabled").waitFor();
  await hex(oneBond).fill("#ABCDE0");
  await hex(oneBond).press("Escape");
  await oneBond.waitFor({ state: "hidden" });
  assert.equal(await colourOf(6), "#000000");

  const customStroke = await selectionPalette();
  await customStroke.locator('input[type="color"]').fill("#19486f");
  await customStroke.locator('input[type=text][value="#19486f" i]').waitFor();
  assert.equal((await hex(customStroke).inputValue()).toLowerCase(), "#19486f");
  await hex(customStroke).press("Enter");
  await colourCount("#19486F", 1);
  assert.equal(await colourOf(6), "#19486F");
  await colourCount("#E54438", 6);
  await colourCount("#000000", 5);

  const customFill = await fillPalette();
  await verifySwatches(customFill);
  await hex(customFill).fill("dfc9ef");
  await customFill.locator('input[type=text][value="dfc9ef"]').waitFor();
  await screenshot(page, "custom-ring-fill-palette.png");
  await paint(customFill, "Apply");
  await click(320, 240);
  await fill("#DFC9EF").waitFor();
  const fillChip = tools.locator(".ring-fill-tool > button .colour-chip:visible");
  assert.equal(await fillChip.evaluate(node => getComputedStyle(node).backgroundColor), rgb("#DFC9EF"));
  assert.equal(await fills.count(), 1);
  await fillColour(tools, "#E7EEE1");
  await click(620, 240);
  await fill("#E7EEE1").waitFor();
  await fillColour(tools, "Clear fill");
  await click(620, 240);
  await fill("#E7EEE1").waitFor({ state: "detached" });
  await canvas.press("Control+z");
  await fill("#E7EEE1").waitFor();
  await tool("Select");
  await click(500, 390);

  const files = [];
  for (const format of ["svg", "cdx", "cdxml"]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `coloured-bonds-and-rings.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    files.push({ name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) });
  }
  for (const file of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(12);
    await colourCount("#E54438", 6);
    await colourCount("#19486F", 1);
    await colourCount("#000000", 5);
    await fill("#DFC9EF").waitFor();
    await fill("#E7EEE1").waitFor();
  }
});

test("preview a ring’s replacement fill and clearing beneath its bonds", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const benzene = [400, 350];
  const pentagon = [420, 304];
  const hover = async at => page.mouse.move(...await point(at));
  const fill = colour => canvas.locator(`[data-ring-fill][fill="${colour}" i]`);
  const target = canvas.locator("[data-ring-fill-target]");
  const blue = "#E1ECF3", green = "#E7EEE1", straw = "#F5EDD6";
  await tool("Benzene");
  await click(...benzene);
  await tool("5-ring");
  await drag([410, 319], [410, 286]);
  await countBonds(10);
  const bonds = await lineGeometry(canvas);
  await fillColour(tools, blue);
  await click(...benzene);
  await fillColour(tools, straw);
  await click(...pentagon);
  await fill(blue).waitFor();
  await fill(straw).waitFor();
  const neighbour = await fill(straw).getAttribute("points");

  await fillColour(tools, green);
  await hover(benzene);
  await target.waitFor();
  await fill(green).waitFor();
  assert.equal(await target.getAttribute("fill"), "none");
  assert.equal(await fill(blue).count(), 0);
  assert.ok(await fill(green).evaluate(polygon =>
    polygon.compareDocumentPosition(polygon.closest("svg").querySelector("[data-bond]")) & Node.DOCUMENT_POSITION_FOLLOWING));
  assert.equal(await fill(straw).getAttribute("points"), neighbour);
  assert.deepEqual(await lineGeometry(canvas), bonds);
  await screenshot(page, "ring-fill-replacement-preview.png");
  await hover([620, 400]);
  await target.waitFor({ state: "detached" });
  await fill(blue).waitFor();
  await click(...benzene);
  await fill(green).waitFor();
  await canvas.press("ControlOrMeta+z");
  await fill(blue).waitFor();
  await target.waitFor({ state: "detached" });
  await canvas.press("ControlOrMeta+Shift+z");
  await fill(green).waitFor();

  await fillColour(tools, "Clear fill");
  await hover(pentagon);
  await target.waitFor();
  await fill(straw).waitFor({ state: "detached" });
  await fill(green).waitFor();
  await screenshot(page, "ring-fill-clear-preview.png");
  await hover([620, 400]);
  await fill(straw).waitFor();
  await click(...pentagon);
  await fill(straw).waitFor({ state: "detached" });
  await canvas.press("ControlOrMeta+z");
  await fill(straw).waitFor();
  await tool("Select");

  const file = tools.getByText("File", { exact: true });
  for (const format of ["svg", "cdx", "cdxml"]) {
    const saved = await saveChainFixture(page, tools, "fused-fill-preview", format);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(saved);
    await page.getByRole("status").getByText(`Opened ${saved.name}`, { exact: false }).waitFor();
    await countBonds(10);
    await fill(green).waitFor();
    await fill(straw).waitFor();
    assert.equal((await saveChainFixture(page, tools, "fused-fill-preview", "smiles")).buffer.toString().trim(), "c1ccc2c(c1)CCC2");
  }
});

test("select and move a filled fused molecule from its painted interior", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const benzene = [400, 350], pentagon = [400, 293], plain = [755, 365];
  const blue = "#e1ecf3", straw = "#f5edd6";
  await tool("Benzene");
  await click(...benzene);
  await tool("5-ring");
  await drag([410, 319], [410, 286]);
  await countBonds(10);
  await tool("Ring");
  await click(...plain);
  await countBonds(16);
  for (const [face, colour] of [[benzene, blue], [pentagon, straw]]) {
    await fillColour(tools, colour.toUpperCase());
    await click(...face);
  }
  const fills = canvas.locator("[data-ring-fill]");
  await fills.nth(1).waitFor();
  await tool("Select");
  const hover = canvas.locator("[data-painted-ring-hover]");
  const frame = canvas.locator("[data-transform-frame]");
  await click(900, 500);
  await frame.waitFor({ state: "detached" });
  await page.mouse.move(...await point(benzene));
  await hover.waitFor();
  assert.equal(await hover.getAttribute("points"),
    await canvas.locator(`[data-ring-fill][fill="${blue}" i]`).getAttribute("points"));
  await screenshot(page, "painted-ring-hover.png");
  await page.mouse.wheel(0, 1600);
  await page.waitForFunction(() => document.querySelector("[data-canvas-layer]").getScreenCTM().a < 0.6);
  await hover.waitFor();
  await click(...benzene);
  await frame.waitFor();
  await page.mouse.wheel(0, -1600);
  await page.waitForFunction(() => document.querySelector("[data-canvas-layer]").getScreenCTM().a > 2);
  await canvas.click({ position: { x: pentagon[0], y: pentagon[1] }, modifiers: ["Shift"] });
  await frame.waitFor({ state: "detached" });
  await canvas.press("Space");
  await frame.waitFor();
  await click(...plain);
  await frame.waitFor({ state: "detached" });
  await hover.waitFor({ state: "detached" });

  const colours = () => fills.evaluateAll(polygons =>
    polygons.map(polygon => polygon.getAttribute("fill").toLowerCase()).sort());
  const geometry = () => fills.evaluateAll(polygons =>
    Object.fromEntries(polygons.map(polygon => [polygon.getAttribute("fill").toLowerCase(),
      polygon.getAttribute("points").split(/[ ,]+/).map(Number)])));
  const original = await lineGeometry(canvas);
  const originalFills = await geometry();
  await tool("Lasso");
  await drag(benzene, [290, 400]);
  assert.deepEqual(await lineGeometry(canvas), original);
  await canvas.dblclick({ position: { x: benzene[0], y: benzene[1] } });
  await frame.waitFor();
  await tool("Select");
  await click(...plain);
  await frame.waitFor({ state: "detached" });

  const [dx, dy] = await canvas.locator("[data-canvas-layer]").evaluate(layer => {
    const p = new DOMPoint(172, 81, 0, 0).matrixTransform(layer.getScreenCTM().inverse());
    return [p.x, p.y];
  });
  const from = await point(benzene);
  const destination = [benzene[0] + 172, benzene[1] + 81];
  const moving = page.getByRole("status").getByText("Moving the molecule", { exact: false });
  await page.mouse.move(...from);
  await page.mouse.down();
  await page.mouse.move(...await point(destination), { steps: 6 });
  await moving.waitFor();
  await canvas.press("Escape");
  await page.mouse.up();
  await moving.waitFor({ state: "detached" });
  assert.deepEqual(await lineGeometry(canvas), original);
  assert.deepEqual(await geometry(), originalFills);

  await drag(benzene, destination);
  await moving.waitFor({ state: "detached" });
  const moved = await lineGeometry(canvas);
  const movedFills = await geometry();
  const shift = coordinate => coordinate % 2 ? dy : dx;
  const stationary = new Set(await canvas.locator("[data-bond]").evaluateAll(groups =>
    groups.slice(-6).map(group => group.getAttribute("data-bond"))));
  const lines = await canvas.locator("[data-bond] line").evaluateAll(elements =>
    elements.map(line => line.closest("[data-bond]").getAttribute("data-bond")));
  moved.forEach((line, i) => line.forEach((value, j) =>
    near(value, original[i][j] + (stationary.has(lines[i]) ? 0 : shift(j)), 0.0001)));
  for (const colour of [blue, straw]) {
    movedFills[colour].forEach((value, i) => near(value, originalFills[colour][i] + shift(i), 0.0001));
  }
  await canvas.press("Control+z");
  await page.getByRole("status").getByText("Undone", { exact: true }).waitFor();
  assert.deepEqual(await lineGeometry(canvas), original);
  await canvas.press("Control+Shift+z");
  await page.getByRole("status").getByText("Redone", { exact: true }).waitFor();
  assert.deepEqual(await lineGeometry(canvas), moved);
  await page.keyboard.down("Alt");
  await drag(destination, [destination[0] + 145, destination[1] + 117]);
  await page.keyboard.up("Alt");
  await countBonds(26);
  assert.deepEqual(await colours(), [blue, blue, straw, straw]);
  await canvas.press("Control+z");
  await countBonds(16);
  assert.deepEqual(await lineGeometry(canvas), moved);
  assert.deepEqual(await colours(), [blue, straw]);
  await screenshot(page, "drag-painted-fused-ring.png");

  const file = tools.getByText("File", { exact: true });
  for (const format of ["cdx", "cdxml", "svg"]) {
    const saved = await saveChainFixture(page, tools, "drag-painted-fused-ring", format);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(saved);
    await page.getByRole("status").getByText(`Opened ${saved.name}`, { exact: false }).waitFor();
    await countBonds(16);
    assert.deepEqual(await colours(), [blue, straw]);
    assert.equal((await saveChainFixture(page, tools, "drag-painted-fused-ring", "smiles")).buffer.toString().trim(),
      "C1CCCCC1.c1ccc2c(c1)CCC2");
  }
});

test("a fast ring-fill stroke catches the corners of two rings in one edit", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  await tool("Benzene");
  for (const [x, y] of [[300, 250], [300, 350], [550, 300]]) await click(x, y);
  await countBonds(18);
  await tool("Ring fill");
  await fillColour(tools, "#E7EEE1");
  const fills = canvas.locator("[data-ring-fill]");
  const fillHover = canvas.locator("[data-ring-fill-target]");
  const colour = "#e7eee1";
  const colours = () => fills.evaluateAll(polygons => polygons.map(polygon => polygon.getAttribute("fill").toLowerCase()));
  const stroke = async () => {
    // At the left vertex plus one pixel, each ring is less than four pixels wide along the stroke.
    await page.mouse.move(...await point([265, 220]));
    await page.mouse.down();
    await page.mouse.move(...await point([265, 380]));
  };
  await page.mouse.move(...await point([265, 250]));
  await fillHover.waitFor();
  await stroke();
  await fills.nth(1).waitFor();
  await page.getByRole("status").getByText("2 rings · Release to apply · Esc cancels", { exact: true }).waitFor();
  await canvas.press("Escape");
  await page.mouse.up();
  await fills.first().waitFor({ state: "detached" });

  await tool("Ring fill");
  await stroke();
  await fills.nth(1).waitFor();
  await page.mouse.up();
  assert.deepEqual(await colours(), [colour, colour]);
  await canvas.press("Control+z");
  await fills.first().waitFor({ state: "detached" });
  await canvas.press("Control+Shift+z");
  await fills.nth(1).waitFor();
  assert.deepEqual(await colours(), [colour, colour]);

  await fillColour(tools, "Clear fill");
  await stroke();
  await page.mouse.up();
  await fills.first().waitFor({ state: "detached" });
  await canvas.press("Control+z");
  await fills.nth(1).waitFor();
  await page.getByRole("status").getByText("Undone", { exact: true }).waitFor();
  await tool("Select");
  await tools.getByRole("button", { name: "Select", exact: true, pressed: true }).waitFor();
  await screenshot(page, "grazed-ring-fills.png");

  const fileMenu = tools.getByText("File", { exact: true });
  await fileMenu.click();
  await tools.getByLabel("Export format").selectOption("cdx");
  const [download] = await Promise.all([
    page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save CDX", exact: true }).click(),
  ]);
  const name = "grazed-ring-fills.cdx";
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await download.saveAs(resolve(folder, name));
  const buffer = await readFile(await download.path());
  await fileMenu.click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  await fileMenu.click();
  await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
  await countBonds(18);
  await fills.nth(1).waitFor();
  assert.deepEqual(await colours(), [colour, colour]);
});

test("Option duplicates a filled fused molecule before or during the drag", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  await tool("Ring");
  await click(300, 250);
  await countBonds(6);
  await drag([300, 219], [300, 175]);
  await countBonds(11);

  await tool("Ring fill");
  const fills = canvas.locator("[data-ring-fill]");
  const target = canvas.locator("[data-ring-fill-target]");
  const colours = () => fills.evaluateAll(polygons => polygons.map(polygon => polygon.getAttribute("fill")).sort());
  await fillColour(tools, "#E1ECF3");
  await page.mouse.move(...await point([300, 250]));
  await page.mouse.down();
  await page.mouse.move(...await point([300, 187]));
  await fills.nth(1).waitFor();
  await screenshot(page, "ring-fill-stroke-preview.png");
  await page.mouse.up();
  assert.deepEqual(await colours(), ["#E1ECF3", "#E1ECF3"]);
  await canvas.press("Control+z");
  await fills.first().waitFor({ state: "detached" });
  for (const [y, colour] of [[250, "#E1ECF3"], [187, "#F4E4E8"]]) {
    await fillColour(tools, colour);
    await page.mouse.move(...await point([300, y]));
    await target.waitFor();
    await click(300, y);
  }
  await fills.nth(1).waitFor();
  assert.deepEqual(await colours(), ["#E1ECF3", "#F4E4E8"]);
  const original = await lineGeometry(canvas);
  const start = [264, 250], end = [512, 289];
  await tool("Select");
  await canvas.dblclick({ position: { x: start[0], y: start[1] } });
  await canvas.locator("[data-transform-frame]").waitFor();
  await page.mouse.move(...await point(start));
  await page.mouse.down();
  await page.mouse.move(...await point(end), { steps: 5 });
  await page.getByRole("status").getByText("Moving artwork", { exact: false }).waitFor();
  await page.keyboard.down("Alt");
  await countBonds(22);
  assert.deepEqual((await lineGeometry(canvas)).slice(0, 11), original);
  await screenshot(page, "option-copy-preview.png");
  await page.keyboard.up("Alt");
  await countBonds(11);
  await page.keyboard.down("Alt");
  await countBonds(22);
  await page.mouse.up();
  await page.keyboard.up("Alt");
  const copied = await lineGeometry(canvas);
  assert.deepEqual(await colours(), ["#E1ECF3", "#E1ECF3", "#F4E4E8", "#F4E4E8"]);

  await tools.getByText("Edit", { exact: true }).click();
  await tools.getByRole("button", { name: "Undo", exact: true }).click();
  await countBonds(11);
  assert.deepEqual(await lineGeometry(canvas), original);
  await canvas.dblclick({ position: { x: start[0], y: start[1] } });
  await canvas.locator("[data-transform-frame]").waitFor();
  await page.keyboard.down("Alt");
  await drag(start, end);
  await page.keyboard.up("Alt");
  await countBonds(22);
  assert.deepEqual(await lineGeometry(canvas), copied);
  await click(750, 440);
  await canvas.locator("[data-transform-frame]").waitFor({ state: "detached" });
  await screenshot(page, "option-copy-filled-rings.png");

  await tools.getByText("File", { exact: true }).click();
  const [download] = await Promise.all([
    page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save editable drawing" }).click(),
  ]);
  const saved = await readFile(await download.path());
  await tools.getByText("File", { exact: true }).click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({ name: "filled-rings.molsketch", mimeType: "application/json", buffer: saved });
  await countBonds(22);
  assert.deepEqual(await lineGeometry(canvas), copied);
  assert.deepEqual(await colours(), ["#E1ECF3", "#E1ECF3", "#F4E4E8", "#F4E4E8"]);
});

test("making butane's middle bond double preserves the backbone by default", async t => {
  const { page, canvas, tools, tool, drag, countBonds } = await drawing(t);
  await tool("Chain");
  await drag([290, 267], [380, 267]);
  await countBonds(3);
  const lines = await lineGeometry(canvas);
  const bond = canvas.locator("[data-bond]").nth(1);
  const midpoint = () => bond.locator("line").first().evaluate(line => {
    const centre = new DOMPoint((line.x1.baseVal.value + line.x2.baseVal.value) / 2,
      (line.y1.baseVal.value + line.y2.baseVal.value) / 2).matrixTransform(line.getScreenCTM());
    return [centre.x, centre.y];
  });
  await tool("Double bond");
  await page.mouse.click(...await midpoint());
  await bond.locator("line").nth(1).waitFor();
  const offset = await lineGeometry(canvas);
  assert.deepEqual([offset[0], offset[1], offset[3]], lines);
  const signedDistance = ([x1, y1, x2, y2], [x, y]) =>
    ((x2 - x1) * (y - y1) - (y2 - y1) * (x - x1)) / Math.hypot(x2 - x1, y2 - y1);
  const shifted = (geometry) => geometry.slice(1, 3).map(stroke => signedDistance(lines[1], stroke));
  const [main, inset] = shifted(offset);
  near(main, 0, 1e-4);
  const direction = Math.sign(signedDistance(lines[1], lines[0]));
  assert.ok(direction * inset > 0.1);

  await tool("Select");
  await canvas.press("Escape");
  await canvas.locator("[data-transform-frame]").waitFor({ state: "detached" });
  await screenshot(page, "butane-offset-double.png");
  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption("cdxml");
  const [download] = await Promise.all([
    page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save CDXML", exact: true }).click(),
  ]);
  const xml = new DOMParser().parseFromString(await readFile(await download.path(), "utf8"), "text/xml");
  const double = Array.from(xml.getElementsByTagName("b")).find(b => b.getAttribute("Order") === "2");
  assert.equal(double.getAttribute("DoublePosition"), direction < 0 ? "Right" : "Left");
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await download.saveAs(resolve(folder, "butane-offset-double.cdxml"));

  await canvas.press("Control+z");
  await bond.locator("line").nth(1).waitFor({ state: "detached" });
  assert.deepEqual(await lineGeometry(canvas), lines);
  await page.mouse.move(...await midpoint());
  await canvas.locator("[data-bond-highlight]").waitFor();
  await canvas.press("2");
  await bond.locator("line").nth(1).waitFor();
  assert.deepEqual(await lineGeometry(canvas), offset);

  for (const [key, side] of [["c", 0], ["l", -1], ["r", 1]]) {
    await page.mouse.move(...await midpoint());
    await canvas.locator("[data-bond-highlight]").waitFor();
    const previous = await bond.locator("line").last().getAttribute("x1");
    await canvas.press(key);
    await page.waitForFunction(({ id, previous }) =>
      document.querySelector(`[data-bond="${id}"] line:last-child`).getAttribute("x1") !== previous,
    { id: await bond.getAttribute("data-bond"), previous });
    const [main, secondary] = shifted(await lineGeometry(canvas));
    if (side) {
      near(main, 0, 1e-4);
      assert.ok(side * secondary > 0.1);
    } else {
      near(main + secondary, 0);
      near(Math.abs(secondary - main), Math.abs(inset));
    }
  }
});

test("terminal ethyl bonds follow the drawn axis with both clicks and shortcuts", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  const cases = [
    { at: [235, 202], along: [38, 0], angle: -60 },
    { at: [355, 202], along: [0, 38], angle: 30, key: "1" },
    { at: [475, 202], along: [-38, 0], angle: 120, key: "0" },
    { at: [235, 325], along: [0, -38], angle: -150 },
    { at: [355, 325], along: [33, -19], angle: 30, key: "1" },
    { at: [555, 325], along: [-33, -19], angle: 150 },
  ];
  for (const [i, { at, along, angle, key }] of cases.entries()) {
    const index = 2 * i;
    await tool("Bond");
    await drag(at, [at[0] + along[0], at[1] + along[1]]);
    await countBonds(index + 1);
    const end = await lineEnd(canvas, index, 2);
    if (key) {
      await page.mouse.move(...end);
      await canvas.press(key);
    } else {
      await page.mouse.click(...end);
    }
    await countBonds(index + 2);
    const [first, second] = (await lineGeometry(canvas)).slice(index);
    assert.deepEqual(second.slice(0, 2), first.slice(2));
    near(bondLength(second), bondLength(first), 1e-4);
    near(Math.atan2(second[3] - second[1], second[2] - second[0]) * 180 / Math.PI, angle, 1e-3);
  }

  await tool("Benzene");
  await click(755, 270);
  const last = cases.length * 2 + 6;
  await countBonds(last);
  const ringEnds = await canvas.locator("[data-bond]").evaluateAll(bonds =>
    bonds.slice(-6).flatMap(bond => {
      const line = bond.querySelector("line");
      return [1, 2].map(i => {
        const p = new DOMPoint(line[`x${i}`].baseVal.value, line[`y${i}`].baseVal.value)
          .matrixTransform(line.getScreenCTM());
        return [p.x, p.y];
      });
    }).sort(([x1], [x2]) => x1 - x2));
  await tool("Bond");
  await page.mouse.click(...ringEnds[0]);
  await countBonds(last + 1);
  const lines = await canvas.locator("[data-bond]").nth(last).locator("line");
  const end = await lines.evaluate(line => {
    const p = new DOMPoint(line.x2.baseVal.value, line.y2.baseVal.value).matrixTransform(line.getScreenCTM());
    return [p.x, p.y];
  });
  await page.mouse.click(...end);
  await countBonds(last + 2);
  const ethyl = (await lineGeometry(canvas)).slice(-2);
  assert.deepEqual(ethyl[0].slice(2), ethyl[1].slice(0, 2));
  near(ethyl[0][1], ethyl[0][3]);
  assert.ok(ethyl[1][2] < ethyl[1][0] && ethyl[1][3] > ethyl[1][1]);

  await tool("Select");
  await canvas.press("Escape");
  await screenshot(page, "terminal-ethyl.png");
  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption("cdxml");
  const [download] = await Promise.all([
    page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save CDXML", exact: true }).click(),
  ]);
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await download.saveAs(resolve(folder, "terminal-ethyl-browser.cdxml"));
  const original = await lineGeometry(canvas);
  await page.reload();
  await countBonds(last + 2);
  assert.deepEqual(await lineGeometry(canvas), original);
});

test("a rotated terminal bond snaps to the local zigzag and joins the snapped atom", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  await tool("Benzene");
  await click(300, 260);
  await countBonds(6);
  await tool("5-ring");
  await drag([300, 229], [300, 185]);
  await countBonds(10);
  const branchIndex = await canvas.locator("[data-bond] line").count();

  await tool("Bond");
  await page.keyboard.down("Alt");
  await drag([336, 260], [370, 250]);
  await page.keyboard.up("Alt");
  await countBonds(11);
  const first = (await lineGeometry(canvas))[branchIndex];
  const root = await lineEnd(canvas, branchIndex, 1);
  const terminal = await lineEnd(canvas, branchIndex, 2);
  const localDirection = Math.atan2(root[1] - terminal[1], root[0] - terminal[0]) - 2 * Math.PI / 3;
  const along = distance => [
    terminal[0] + Math.cos(localDirection) * distance,
    terminal[1] + Math.sin(localDirection) * distance,
  ];
  const pull = async distance => {
    await page.mouse.move(...terminal);
    await page.mouse.down();
    await page.mouse.move(...along(distance), { steps: 4 });
  };
  await pull(51);
  await page.mouse.up();
  await countBonds(12);
  const second = (await lineGeometry(canvas))[branchIndex + 1];
  const fromJunction = [first[0] - first[2], first[1] - first[3]];
  const toNext = [second[2] - second[0], second[3] - second[1]];
  const cosine = (fromJunction[0] * toNext[0] + fromJunction[1] * toNext[1]) /
    (Math.hypot(...fromJunction) * Math.hypot(...toNext));
  near(cosine, -0.5, 1e-4);
  const snapSite = await lineEnd(canvas, branchIndex + 1, 2);
  await canvas.press("Control+z");
  await countBonds(11);

  await tool("Oxygen (O)");
  await page.mouse.click(...snapSite);
  await canvas.locator("text").filter({ hasText: /^H2O$/ }).waitFor();
  await tool("Bond");
  await pull(78);
  const contact = canvas.locator("[data-connect-to]");
  await contact.waitFor();
  await page.keyboard.down("Alt");
  await contact.waitFor({ state: "detached" });
  await page.keyboard.up("Alt");
  await contact.waitFor();
  await screenshot(page, "local-bond-snap-preview.png");
  await page.mouse.up();
  await countBonds(12);
  await canvas.locator("text").filter({ hasText: /^(OH|HO)$/ }).waitFor();
  await canvas.press("Control+z");
  await countBonds(11);
  await canvas.locator("text").filter({ hasText: /^H2O$/ }).waitFor();
  await canvas.press("Control+Shift+z");
  await countBonds(12);
  await tool("Select");
  await click(750, 350);
  await screenshot(page, "local-bond-snap.png");

  const fileMenu = tools.getByText("File", { exact: true });
  async function save(format) {
    await fileMenu.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const filename = `local-bond-snap.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, filename));
    return { name: filename, buffer: await readFile(await download.path()) };
  }
  const identity = "OCc1cccc2c1CCC2";
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  for (const format of ["cdxml", "cdx"]) {
    const { name, buffer } = await save(format);
    await fileMenu.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await fileMenu.click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(12);
    assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  }
});

test("a terminal double bond continues the zigzag through its only junction", async t => {
  const { page, canvas, tool, drag, countBonds } = await drawing(t);
  await tool("Chain");
  await drag([300, 265], [410, 265]);
  await countBonds(4);
  const singles = await lineGeometry(canvas);
  const [x1, y1] = await lineEnd(canvas, 3, 1);
  const [x2, y2] = await lineEnd(canvas, 3, 2);
  const target = [(x1 + x2) / 2, (y1 + y2) / 2];
  const terminal = canvas.locator("[data-bond]").nth(3);
  const secondary = terminal.locator("line").nth(1);
  await tool("Double bond");
  await page.mouse.click(...target);
  await secondary.waitFor();
  const doubled = await lineGeometry(canvas);
  assert.deepEqual(doubled.slice(0, 4), singles);
  const axial = doubled[3];
  const inset = doubled[4];
  assert.deepEqual(axial.slice(0, 2), singles[2].slice(2));
  assert.ok(bondLength(inset) < bondLength(axial));
  const side = ([x, y]) => (axial[2] - axial[0]) * (y - axial[1]) - (axial[3] - axial[1]) * (x - axial[0]);
  assert.ok(side(inset) * side(singles[2]) > 0);

  await tool("Select");
  await canvas.press("Control+z");
  await secondary.waitFor({ state: "detached" });
  assert.deepEqual(await lineGeometry(canvas), singles);
  await page.mouse.move(...target);
  await canvas.locator("[data-bond-highlight]").waitFor();
  await canvas.press("2");
  await secondary.waitFor();
  assert.deepEqual(await lineGeometry(canvas), doubled);
  await canvas.press("Escape");
  await screenshot(page, "standalone-terminal-alkene.png");
});

test("drag a terminal ethyl with Chain using the same junction as Bond", async t => {
  const { page, canvas, tool, click, countBonds } = await drawing(t);
  await tool("Benzene");
  await click(420, 240);
  await countBonds(6);
  const tip = await canvas.locator("[data-bond] line").evaluateAll(lines => {
    const ends = lines.flatMap(line => [1, 2].map(i =>
      new DOMPoint(line[`x${i}`].baseVal.value, line[`y${i}`].baseVal.value)
        .matrixTransform(line.getScreenCTM())));
    const { x, y } = ends.sort((a, b) => b.x - a.x)[0];
    return [x, y];
  });
  const direction = ([x1, y1, x2, y2]) => Math.atan2(y2 - y1, x2 - x1) * 180 / Math.PI;
  async function dragEthyl(from, angle = 0, modifier) {
    const radians = angle * Math.PI / 180;
    await page.mouse.move(...from);
    await page.mouse.down();
    if (modifier) await page.keyboard.down(modifier);
    await page.mouse.move(from[0] + 62 * Math.cos(radians), from[1] + 62 * Math.sin(radians), { steps: 5 });
    await page.mouse.up();
    if (modifier) await page.keyboard.up(modifier);
  }
  await tool("Chain");
  await dragEthyl(tip);
  await countBonds(8);
  const [first, second] = (await lineGeometry(canvas)).slice(-2);
  near(direction(first), 0, 1e-3);
  near(direction(second), -60, 1e-3);
  near(bondLength(first), bondLength(second), 1e-4);

  await canvas.press("Control+z");
  await countBonds(6);
  await dragEthyl(tip, 0, "Shift");
  await countBonds(8);
  const [fixed, mirrored] = (await lineGeometry(canvas)).slice(-2);
  assert.deepEqual(fixed, first);
  near(direction(mirrored), 60, 1e-3);
  near(bondLength(mirrored), bondLength(first), 1e-4);

  await canvas.press("Control+z");
  await countBonds(6);
  await dragEthyl(tip, 0, "Alt");
  await countBonds(8);
  const [free] = (await lineGeometry(canvas)).slice(-2);
  near(Math.abs(direction(free)), 30, 1e-3);

  await canvas.press("Control+z");
  await countBonds(6);
  await tool("Bond");
  await page.mouse.click(...tip);
  await countBonds(7);
  await page.mouse.click(...await lineEnd(canvas, -1, 2));
  await countBonds(8);
  const fromClicks = (await lineGeometry(canvas)).slice(-2);
  fromClicks.forEach((bond, i) => bond.forEach((coordinate, j) => near(coordinate, [first, second][i][j], 1e-4)));

  await tool("Chain");
  await dragEthyl(await lineEnd(canvas, -1, 2), 0);
  await countBonds(10);
  const [third, fourth] = (await lineGeometry(canvas)).slice(-2);
  near(direction(third), 0, 1e-3);
  near(direction(fourth), -60, 1e-3);
  near(bondLength(third), bondLength(first), 1e-4);
  near(bondLength(fourth), bondLength(first), 1e-4);
  await page.reload();
  await countBonds(10);
  assert.deepEqual((await lineGeometry(canvas)).slice(-2), [third, fourth]);
  await screenshot(page, "terminal-ethyl-chain.png");
});

test("keep the lasso preview and its selection in sync when a trace doubles back", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  await tool("Benzene");
  await click(340, 280);
  await tool("Ring");
  await click(650, 280);
  await countBonds(12);
  const bonds = await lineGeometry(canvas);
  await tool("Lasso");

  const highlights = canvas.locator("[data-atom-highlight]");
  const region = canvas.locator('polygon[fill="#367d80"][fill-opacity="0.06"]');
  const center = await point([340, 280]);
  const visibleFill = () => region.evaluate((polygon, [x, y]) => {
    const local = new DOMPoint(x, y).matrixTransform(polygon.getScreenCTM().inverse());
    return polygon.isPointInFill(local);
  }, center);
  const corners = await Promise.all([[250, 200], [430, 200], [430, 370], [250, 370]].map(point));
  const circuit = async () => {
    for (const corner of [...corners.slice(1), corners[0]]) await page.mouse.move(...corner, { steps: 5 });
  };
  await page.mouse.move(...corners[0]);
  await page.mouse.down();
  await circuit();
  await highlights.nth(5).waitFor();
  assert.equal(await visibleFill(), true);
  await circuit();
  await highlights.first().waitFor({ state: "detached" });
  assert.equal(await visibleFill(), false);
  await screenshot(page, "lasso-doubled-back.png");
  await circuit();
  await highlights.nth(5).waitFor();
  assert.equal(await visibleFill(), true);
  await page.mouse.up();

  await canvas.locator("[data-transform-frame]").waitFor();
  await canvas.press("Control+g");
  const selected = canvas.locator("[data-group-id]");
  await selected.waitFor();
  assert.equal(await selected.locator("[data-bond]").count(), 6);
  assert.deepEqual(await lineGeometry(canvas), bonds);
  const saved = await saveChainFixture(page, tools, "doubled-back-lasso", "cdxml");
  const file = tools.getByText("File", { exact: true });
  await file.click();
  await tool("New drawing");
  await countBonds(0);
  await file.click();
  await tools.locator('input[type="file"]').setInputFiles(saved);
  await countBonds(12);
  await selected.waitFor();
  assert.equal(await selected.locator("[data-bond]").count(), 6);
});

test("lasso a mechanism arrow closely, add a molecule with Shift and move them together", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  await tool("Ring");
  await click(158, 309);
  await click(435, 310);
  await countBonds(12);
  await arrowStyle(tools, "Curved arrow");
  await drag([300, 310], [570, 310]);
  const bend = canvas.locator('[data-arrow-handle=":bend"]');
  await bend.waitFor();
  await canvas.press("Escape");
  await tool("Lasso");

  const frame = canvas.locator("[data-transform-frame]");
  const highlights = canvas.locator("[data-atom-highlight]");
  const trace = async () => {
    const route = [[266, 276], [309, 276], [322, 314], [351, 333], [390, 346], [435, 353], [481, 344],
      [523, 329], [549, 303], [563, 275], [602, 278], [602, 331], [555, 365], [503, 389], [435, 399],
      [374, 393], [322, 369], [278, 331], [266, 276]];
    await page.mouse.move(...await point(route[0]));
    await page.mouse.down();
    for (const corner of route.slice(1)) await page.mouse.move(...await point(corner));
    await bend.waitFor();
    assert.equal(await highlights.count(), 0);
  };

  await trace();
  await screenshot(page, "standalone-concave-arrow-lasso.png");
  await page.mouse.up();
  await page.getByRole("button", { name: "Reaction steps…" }).waitFor();
  assert.equal(await frame.count(), 0);

  await page.mouse.dblclick(...await lineEnd(canvas, 0, 1));
  await frame.waitFor();
  await trace();
  await page.keyboard.down("Shift");
  await highlights.nth(5).waitFor();
  await page.keyboard.up("Shift");
  await highlights.first().waitFor({ state: "detached" });
  await canvas.press("Escape");
  await page.mouse.up();
  await frame.waitFor();
  await bend.waitFor({ state: "detached" });

  await trace();
  await page.keyboard.down("Shift");
  await highlights.nth(5).waitFor();
  await page.mouse.up();
  await page.keyboard.up("Shift");
  await frame.waitFor();
  await canvas.press("Control+g");
  const group = canvas.locator("[data-group-id]");
  await group.waitFor();
  assert.equal(await group.locator("[data-bond]").count(), 6);
  const shaft = group.locator('path[fill="none"]').first();
  const originalPath = await shaft.getAttribute("d");
  const original = await lineGeometry(canvas);
  const [x, y] = await shaft.evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() * 0.5).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  const { x: left, y: top } = await canvas.boundingBox();
  await drag([x - left, y - top], [x - left + 55, y - top + 78]);
  await page.waitForFunction(d => document.querySelector('[data-group-id] path[fill="none"]').getAttribute("d") !== d,
    originalPath);
  const movedPath = await shaft.getAttribute("d");
  const moved = await lineGeometry(canvas);
  assert.deepEqual(moved.slice(6), original.slice(6));
  const delta = moved[0].slice(0, 2).map((value, axis) => value - original[0][axis]);
  assert.ok(delta.every(value => value > 10));
  moved.slice(0, 6).forEach((line, i) => line.forEach((value, coord) =>
    near(value - original[i][coord], delta[coord % 2], 1e-4)));

  await canvas.press("Control+z");
  await page.waitForFunction(d => document.querySelector('[data-group-id] path[fill="none"]').getAttribute("d") === d,
    originalPath);
  assert.deepEqual(await lineGeometry(canvas), original);
  await canvas.press("Control+Shift+z");
  await page.waitForFunction(d => document.querySelector('[data-group-id] path[fill="none"]').getAttribute("d") === d,
    movedPath);

  await tools.getByText("File", { exact: true }).click();
  const [download] = await Promise.all([
    page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save editable drawing" }).click(),
  ]);
  const saved = await readFile(await download.path());
  await tools.getByText("File", { exact: true }).click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({name: "lasso-group.molsketch", mimeType: "application/json", buffer: saved});
  await countBonds(12);
  assert.equal(await group.locator("[data-bond]").count(), 6);
  assert.deepEqual(await lineGeometry(canvas), moved);
  assert.equal(await shaft.getAttribute("d"), movedPath);
});

test("align a caption to stationary artwork with a canvas preview", async t => {
  const { page, canvas, tools, tool, click, countBonds } = await drawing(t);
  await tool("Benzene");
  await click(460, 260);
  await countBonds(6);
  await tool("Text");
  await click(630, 365);
  const editor = page.getByRole("dialog", { name: "Place caption" });
  await editor.getByRole("textbox", { name: "Caption" }).fill("Phenyl precursor");
  await textSettings(editor);
  await editor.getByLabel("Caption alignment").selectOption("middle");
  await editor.getByRole("button", { name: "Place", exact: true }).click();
  await tool("Select");

  const caption = canvas.locator("text").filter({ hasText: "Phenyl precursor" });
  const captionX = async () => Number(await caption.getAttribute("x"));
  const originalX = await captionX();
  const originalBonds = await lineGeometry(canvas);
  const guide = canvas.locator("[data-alignment-guide]");
  const controls = page.getByRole("group", { name: "Align to artwork" });
  const ringPoint = await lineEnd(canvas, 0, 1);
  const begin = async () => {
    await caption.click();
    await tools.getByText("Edit", { exact: true }).click();
    await tools.getByLabel("Arrange selection", { exact: true }).selectOption("align-to");
    await controls.waitFor();
  };

  await begin();
  await controls.getByLabel("Align by").selectOption("left");
  await page.mouse.move(...ringPoint);
  await guide.waitFor({ state: "attached" });
  const leftGuide = Number(await guide.getAttribute("x1"));
  assert.ok(await captionX() < originalX);
  assert.deepEqual(await lineGeometry(canvas), originalBonds);
  await canvas.press("Escape");
  await controls.waitFor({ state: "detached" });
  await guide.waitFor({ state: "detached" });
  near(await captionX(), originalX);

  await begin();
  await click(975, 400);
  await controls.waitFor({ state: "detached" });
  near(await captionX(), originalX);

  await begin();
  await page.mouse.move(...ringPoint);
  await guide.waitFor({ state: "attached" });
  const centreGuide = Number(await guide.getAttribute("x1"));
  assert.ok(centreGuide > leftGuide);
  const alignedX = await captionX();
  await screenshot(page, "align-caption-preview.png");
  await page.mouse.click(...ringPoint);
  await controls.waitFor({ state: "detached" });
  await guide.waitFor({ state: "detached" });
  near(await captionX(), alignedX);
  assert.deepEqual(await lineGeometry(canvas), originalBonds);

  await canvas.press("Control+z");
  await page.waitForFunction(x => Number(document.querySelector("svg.canvas text").getAttribute("x")) === x, originalX);
  assert.deepEqual(await lineGeometry(canvas), originalBonds);
  await canvas.press("Control+Shift+z");
  await page.waitForFunction(x => Number(document.querySelector("svg.canvas text").getAttribute("x")) === x, alignedX);

  await click(975, 400);
  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption("cdxml");
  const [download] = await Promise.all([
    page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save CDXML", exact: true }).click(),
  ]);
  const source = await readFile(await download.path());
  const xml = new DOMParser().parseFromString(source.toString("utf8"), "application/xml");
  const xs = Array.from(xml.getElementsByTagName("n"), atom => Number(atom.getAttribute("p").split(" ")[0]));
  const [l, , r] = xml.getElementsByTagName("t").item(0).getAttribute("BoundingBox").split(" ").map(Number);
  near((l + r) / 2, (Math.min(...xs) + Math.max(...xs)) / 2, 0.001);
  const name = "aligned-caption.cdxml";
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await download.saveAs(resolve(folder, name));
  await tools.getByText("File", { exact: true }).click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer: source });
  await countBonds(6);
  await caption.waitFor();
  near(await captionX(), alignedX, 0.001);
});

test("align a molecule from the canvas and keep its mechanism arrow clear", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  const oxygen = [602, 410], carbon = [566, 410];
  await tool("Ring");
  await click(370, 270);
  await click(850, 370);
  await tool("Double bond");
  await drag(carbon, oxygen);
  await tool("Bond");
  await drag(carbon, [548, 379]);
  await drag(carbon, [548, 441]);
  await countBonds(15);
  await tool("Select");
  await page.mouse.move(...await point(oxygen));
  await canvas.press("t");
  const input = page.getByRole("textbox", { name: "Atom or label" });
  await input.fill("¹⁸O");
  await input.press("Enter");
  const isotope = canvas.locator("text").filter({ hasText: /^18O$/ });
  await isotope.waitFor();

  await arrowStyle(tools, "Curved arrow");
  await page.getByRole("slider", { name: "New arrow bend" }).fill("5");
  await page.mouse.move(...await point([606, 370]));
  await page.mouse.down();
  await page.mouse.move(...await point(oxygen), { steps: 5 });
  await canvas.locator("[data-curve-contact]").waitFor();
  await page.mouse.up();
  await tool("Select");
  const shaft = canvas.locator('path[fill="none"][stroke-width]');
  const head = canvas.locator('path[stroke-width][fill]:not([fill="none"])');
  await head.waitFor();
  const geometry = async () => ({
    lines: await lineGeometry(canvas),
    shaft: await shaft.getAttribute("d"),
    head: await head.getAttribute("d"),
  });
  const tail = () => shaft.evaluate(path => {
    const p = path.getPointAtLength(0);
    return [p.x, p.y];
  });
  const arrowGap = async () => {
    const box = await isotope.boundingBox();
    const tip = await head.evaluate(path => path.getPointAtLength(0).matrixTransform(path.getScreenCTM()).x);
    return tip - (box.x + box.width);
  };
  const file = tools.getByText("File", { exact: true });
  const save = (format, name = "aligned-mechanism") => saveChainFixture(page, tools, name, format);
  if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) await save("cdxml", "unaligned-mechanism");

  const original = await geometry();
  const originalTail = await tail();
  const leftRing = await lineEnd(canvas, 0, 1);
  const rightRing = await lineEnd(canvas, 6, 1);
  const controls = page.getByRole("group", { name: "Align to artwork" });
  const guide = canvas.locator("[data-alignment-guide]");
  async function begin() {
    await page.mouse.dblclick(...await point(carbon));
    await tools.getByText("Edit", { exact: true }).click();
    await tools.getByLabel("Arrange selection", { exact: true }).selectOption("align-to");
    await controls.waitFor();
    await page.mouse.move(...leftRing);
    await guide.waitFor({ state: "attached" });
    const gap = await arrowGap();
    assert.ok(gap > -1 && gap < 12, `arrowhead gap at the isotope label: ${gap}px`);
    (await tail()).forEach((coordinate, i) => near(coordinate, originalTail[i]));
    assert.deepEqual((await lineGeometry(canvas)).slice(0, 12), original.lines.slice(0, 12));
  }
  await begin();
  const aligned = await geometry();
  assert.notDeepEqual(aligned.lines, original.lines);
  await screenshot(page, "align-mechanism-preview.png");

  await controls.getByLabel("Align by").selectOption("middle");
  await page.mouse.move(...rightRing);
  await page.getByRole("status").getByText("Leave more space between the attached mechanism arrow ends",
    { exact: true }).waitFor();
  assert.deepEqual(await geometry(), original);
  await controls.getByLabel("Align by").selectOption("center");
  await page.mouse.move(...leftRing);
  await guide.waitFor({ state: "attached" });
  assert.deepEqual(await geometry(), aligned);
  await canvas.press("Escape");
  await controls.waitFor({ state: "detached" });
  assert.deepEqual(await geometry(), original);

  await begin();
  await page.mouse.click(...leftRing);
  await controls.waitFor({ state: "detached" });
  assert.deepEqual(await geometry(), aligned);
  await canvas.press("Control+z");
  await page.getByRole("status").getByText("Undone", { exact: true }).waitFor();
  assert.deepEqual(await geometry(), original);
  await canvas.press("Control+Shift+z");
  await page.getByRole("status").getByText("Redone", { exact: true }).waitFor();
  assert.deepEqual(await geometry(), aligned);

  for (const format of ["cdx", "cdxml", "svg"]) {
    const saved = await save(format);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(saved);
    await page.getByRole("status").getByText(`Opened ${saved.name}`, { exact: false }).waitFor();
    await countBonds(15);
    assert.ok(await arrowGap() > -1);
    const exported = (await save("cdxml", `aligned-mechanism-${format}-reopened`)).buffer;
    const xml = new DOMParser().parseFromString(exported.toString(), "application/xml");
    const atom = [...xml.getElementsByTagName("n")].find(node => node.getAttribute("Isotope") === "18");
    const arrow = xml.getElementsByTagName("arrow").item(0);
    assert.ok([...atom.getElementsByTagName("objecttag")].some(tag =>
      tag.getAttribute("Name") === `/molsketch/arrow-anchor/to/${arrow.getAttribute("id")}`));
    assert.equal((await save("smiles")).buffer.toString().trim(), "C1CCCCC1.C1CCCCC1.CC(C)=[18O]");
  }
});

test("space and align linked arrows with their own conditions", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const middle = (index, screen = true) => shafts.nth(index).evaluate((path, screen) => {
    const point = path.getPointAtLength(path.getTotalLength() / 2);
    const p = screen ? point.matrixTransform(path.getScreenCTM()) : point;
    return [p.x, p.y];
  }, screen);
  const captionY = label => canvas.getByText(label, { exact: true }).evaluate(text => text.y.baseVal.getItem(0).value);
  const positions = async () => Promise.all([middle(0, false), middle(1, false), captionY("Pd/C"), captionY("Heat")]);
  const choose = async action => {
    await tools.getByText("Edit", { exact: true }).click();
    await tools.getByLabel("Arrange selection", { exact: true }).selectOption(action);
  };
  for (const [name, x] of [["Benzene", 200], ["Ring", 560], ["5-ring", 920]]) {
    await tool(name);
    await click(x, 305);
  }
  await countBonds(17);
  await tool("Arrow");
  for (const x of [200, 560]) await drag([x, 305], [x + 360, 305]);
  await tool("Text");
  const placement = page.getByRole("dialog", { name: "Add reaction condition" });
  const entry = placement.getByRole("textbox", { name: "Reaction condition", exact: true });
  for (const [index, text, side] of [[0, "Pd/C", "above"], [1, "Heat", "below"]]) {
    await page.mouse.click(...await middle(index));
    await entry.fill(text);
    await textSettings(placement);
    await placement.getByLabel("Condition position").selectOption(side);
    await entry.press("Enter");
    await placement.waitFor({ state: "detached" });
    await canvas.getByText(text, { exact: true }).waitFor();
  }
  await tool("Select");
  const before = await positions();
  const molecules = await lineGeometry(canvas);
  const file = tools.getByText("File", { exact: true });
  async function save(format, prefix = "arranged-reaction-captions") {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool("Save " + format.toUpperCase())]);
    const name = prefix + "." + format;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  const spacing = page.getByRole("dialog", { name: "Space vertically", exact: true });
  const gap = spacing.getByLabel("Gap (pt)");
  const beginSpacing = async () => {
    await page.mouse.click(...await middle(0));
    await page.keyboard.down("Shift");
    await page.mouse.click(...await middle(1));
    await page.keyboard.up("Shift");
    await choose("space-y");
    await gap.fill("18");
    await page.waitForFunction(() => {
      const guides = [...document.querySelectorAll('[data-spacing-guide="y"] [data-gap-line]')];
      return guides.length === 1 && Math.abs(guides[0].y2.baseVal.value - guides[0].y1.baseVal.value - 18) < 0.001;
    });
  };
  await beginSpacing();
  const [left, right, leftText, rightText] = await positions();
  assert.deepEqual(left, before[0]);
  near(leftText, before[2], 0.001);
  assert.ok(right[1] > before[1][1] + 18);
  near(right[1] - before[1][1], rightText - before[3], 0.01);
  assert.deepEqual(await lineGeometry(canvas), molecules);
  await screenshot(page, "spaced-reaction-arrows-preview.png");
  await gap.press("Escape");
  await spacing.waitFor({ state: "detached" });
  assert.deepEqual(await positions(), before);
  await click(1100, 525);
  await beginSpacing();
  await spacing.getByRole("button", { name: "Apply", exact: true }).click();
  await spacing.waitFor({ state: "detached" });
  const spaced = await positions();
  await canvas.press("ControlOrMeta+z");
  await page.getByText("Undone", { exact: true }).waitFor();
  assert.deepEqual(await positions(), before);
  await canvas.press("ControlOrMeta+Shift+z");
  await page.getByText("Redone", { exact: true }).waitFor();
  assert.deepEqual(await positions(), spaced);
  if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) await save("svg", "spaced-reaction-captions");

  const controls = page.getByRole("group", { name: "Align to artwork" });
  const align = async () => {
    await page.mouse.click(...await middle(1));
    await choose("align-to");
    await controls.getByLabel("Align by").selectOption("top");
    await page.mouse.move(...await middle(0));
    await canvas.locator("[data-alignment-guide]").waitFor({ state: "attached" });
  };
  await align();
  const aligned = await positions();
  near(aligned[1][1], before[0][1], 0.01);
  near(aligned[3], before[3], 0.02);
  await canvas.press("Escape");
  await controls.waitFor({ state: "detached" });
  assert.deepEqual(await positions(), spaced);
  await align();
  await page.mouse.click(...await middle(0));
  await controls.waitFor({ state: "detached" });
  assert.deepEqual(await positions(), aligned);
  assert.deepEqual(await lineGeometry(canvas), molecules);
  await click(1100, 525);
  await screenshot(page, "arranged-reaction-captions.png");

  const native = resolve(import.meta.dirname, "../fixtures/native/arranged-reaction-captions.cdx");
  const copies = [await save("cdxml"), await save("cdx"), await save("svg"), native];
  for (const copy of copies) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(copy);
    await countBonds(17);
    const saved = await positions();
    near(saved[1][1] - saved[0][1], 0, 0.02);
    near(saved[3] - saved[2], aligned[3] - aligned[2], 0.02);
    assert.equal((await save("smiles")).buffer.toString().trim(), "c1ccccc1>>C1CCCCC1\nC1CCCCC1>>C1CCCC1");
  }
});

test("orient a chiral reactant by a bond while its product stays fixed", async t => {
  const { page, canvas, tools, tool, drag, countBonds, point } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const bonds = canvas.locator("[data-bond]");
  const controls = page.getByRole("group", { name: "Orient by bond" });
  const guide = canvas.locator("[data-alignment-guide]");
  const reference = canvas.locator("[data-orientation-reference]");
  const shaft = canvas.locator('path[fill="none"][stroke-width]').first();
  const measure = bond => bond.locator("line").first().evaluate(line =>
    [line.x1.baseVal.value, line.y1.baseVal.value, line.x2.baseVal.value, line.y2.baseVal.value]);
  const middle = bond => bond.locator("line").first().evaluate(line => {
    const p = new DOMPoint((line.x1.baseVal.value + line.x2.baseVal.value) / 2,
      (line.y1.baseVal.value + line.y2.baseVal.value) / 2).matrixTransform(line.getScreenCTM());
    return [p.x, p.y];
  });
  const axis = ([x1, y1, x2, y2]) => [x2 - x1, y2 - y1];
  const alignmentError = (left, right) => {
    const [dx, dy] = axis(left);
    const [ex, ey] = axis(right);
    return (dx * ey - dy * ex) / (bondLength(left) * bondLength(right));
  };
  const centre = ([x1, y1, x2, y2]) => [(x1 + x2) / 2, (y1 + y2) / 2];
  const save = async (format, label) => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `${label ?? "oriented-reactant"}.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && format !== "smiles") await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  };
  const smiles = async () => (await save("smiles")).buffer.toString().trim();
  const atomGroups = buffer => Array.from(new DOMParser()
    .parseFromString(buffer.toString(), "application/xml").getElementsByTagName("fragment"),
  fragment => Array.from(fragment.getElementsByTagName("n"), node =>
    [node.getAttribute("id"), node.getAttribute("p").split(/\s+/).map(Number)]));

  await tool("Ring");
  await page.keyboard.down("Alt");
  await drag([280, 280], [339, 305]);
  await page.keyboard.up("Alt");
  await countBonds(6);
  const [vx, vy] = await lineEnd(canvas, 0, 1);
  await tool("Select");
  await page.mouse.move(...await lineEnd(canvas, 0, 2));
  await canvas.press("n");
  await canvas.getByText(/^(NH|HN)$/, { exact: true }).waitFor();
  await tool("Wedge bond");
  const [[cx, cy], [x0, y0]] = await Promise.all([point([280, 280]), point([0, 0])]);
  const span = Math.hypot(vx - cx, vy - cy);
  const wedgeEnd = [vx + (vx - cx) * 36 / span, vy + (vy - cy) * 36 / span];
  await page.keyboard.down("Alt");
  await drag([vx - x0, vy - y0], [wedgeEnd[0] - x0, wedgeEnd[1] - y0]);
  await page.keyboard.up("Alt");
  await countBonds(7);
  await tool("Select");
  await page.mouse.move(...wedgeEnd);
  await canvas.press("b");
  await canvas.getByText("Br", { exact: true }).waitFor();

  await tool("5-ring");
  await page.keyboard.down("Alt");
  await drag([795, 280], [848, 255]);
  await page.keyboard.up("Alt");
  await countBonds(12);
  await tool("Arrow");
  await drag([280, 280], [795, 280]);
  await page.getByRole("status").getByText("Reaction step linked", { exact: true }).waitFor();
  await tool("Select");
  const moving = bonds.nth(3);
  const fixed = bonds.nth(7);
  const aId = await moving.getAttribute("data-bond");
  const bId = await fixed.getAttribute("data-bond");
  const initial = await measure(moving);
  const pivot = centre(initial);
  const product = (await lineGeometry(canvas)).slice(6);
  const baselineShaft = await shaft.getAttribute("d");
  const identity = await smiles();
  assert.match(identity, /Br\[C@@?H\].*>>C1CCCC1/);
  const before = await save("cdxml", "before-orienting-reactant");

  const open = async () => {
    await page.mouse.click(...await middle(moving), { button: "right" });
    await page.getByRole("menuitem", { name: "Orient by this bond…" }).click();
    await controls.waitFor();
    await guide.waitFor({ state: "attached" });
  };
  const waitForPose = vector => page.waitForFunction(({ id, vector }) => {
    const line = document.querySelector(`svg.canvas [data-bond="${id}"] line`);
    return line && ["x1", "y1", "x2", "y2"].every((key, i) => Math.abs(line[key].baseVal.value - vector[i]) < 1e-6);
  }, { id: aId, vector });
  await open();
  near(axis(await measure(moving))[1], 0);
  const horizontal = await measure(moving);
  assert.ok((await controls.boundingBox()).height < 42);
  await canvas.press("v");
  await controls.getByRole("button", { name: "Vertical", exact: true, pressed: true }).waitFor();
  near(axis(await measure(moving))[0], 0);
  await canvas.press("Escape");
  await controls.waitFor({ state: "detached" });
  await waitForPose(initial);

  await open();
  await controls.getByRole("button", { name: "Apply", exact: true }).click();
  await controls.waitFor({ state: "detached" });
  await waitForPose(horizontal);
  await canvas.press("Control+z");
  await waitForPose(initial);

  await open();
  await canvas.press("p");
  await page.mouse.move(...await middle(moving));
  await page.getByRole("status").getByText("Choose a bond in stationary artwork", { exact: false }).waitFor();
  const target = await middle(fixed);
  await page.mouse.move(...target);
  await reference.waitFor({ state: "attached" });
  const preview = await measure(moving);
  near(alignmentError(preview, await measure(fixed)), 0, 1e-6);
  centre(preview).forEach((value, i) => near(value, pivot[i]));
  near(bondLength(preview), bondLength(initial));
  assert.deepEqual((await lineGeometry(canvas)).slice(6), product);
  const previewShaft = await shaft.getAttribute("d");
  assert.notEqual(previewShaft, baselineShaft);
  await screenshot(page, "parallel-bond-orientation-preview.png");
  await page.mouse.click(...target);
  await controls.waitFor({ state: "detached" });
  await waitForPose(preview);
  assert.equal(await shaft.getAttribute("d"), previewShaft);
  assert.equal(await smiles(), identity);
  await canvas.press("Control+z");
  await waitForPose(initial);
  await canvas.press("Control+Shift+z");
  await waitForPose(preview);

  const output = [await save("cdxml"), await save("cdx")];
  const laidOut = new Map(atomGroups(output[0].buffer).flat());
  for (const fragment of atomGroups(before.buffer)) {
    for (const [id, one] of fragment) {
      for (const [other, two] of fragment) {
        near(Math.hypot(one[0] - two[0], one[1] - two[1]),
          Math.hypot(laidOut.get(id)[0] - laidOut.get(other)[0], laidOut.get(id)[1] - laidOut.get(other)[1]), 0.002);
      }
    }
  }
  for (const payload of output) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(payload);
    await countBonds(12);
    near(alignmentError(await measure(canvas.locator(`[data-bond="${aId}"]`)),
      await measure(canvas.locator(`[data-bond="${bId}"]`))), 0, 1e-5);
    assert.equal(await smiles(), identity);
  }
});

test("preview and apply exact spacing between three drawn molecules", async t => {
  const { page, canvas, tools, tool, click, countBonds } = await drawing(t);
  for (const [name, x, y] of [["Benzene", 370, 220], ["5-ring", 412, 330], ["Ring", 460, 435]]) {
    await tool(name);
    await click(x, y);
  }
  await countBonds(17);
  const initial = await lineGeometry(canvas);
  const gaps = lines => {
    const lumps = [lines.slice(0, 9), lines.slice(9, 14), lines.slice(14)];
    const xs = lump => lump.flatMap(([x1, , x2]) => [x1, x2]);
    return lumps.slice(1).map((lump, index) => Math.min(...xs(lump)) - Math.max(...xs(lumps[index])));
  };
  assert.ok(gaps(initial).every(gap => gap < 0));
  if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) await save("cdx", "before-spacing");
  await tool("Select");
  await canvas.press("Control+a");
  const choose = async name => {
    await tools.getByText("Edit", { exact: true }).click();
    await tools.getByRole("combobox", { name: "Arrange selection" }).selectOption(name);
  };
  const dialog = page.getByRole("dialog", { name: "Space horizontally", exact: true });
  const gap = dialog.getByRole("spinbutton", { name: "Gap (pt)", exact: true });
  const guides = canvas.locator('[data-spacing-guide="x"] [data-gap-line]');
  const measure = () => guides.evaluateAll(lines => lines.map(line => line.x2.baseVal.value - line.x1.baseVal.value));
  const waitForGeometry = lines => page.waitForFunction(x => {
    const lines = document.querySelectorAll("svg.canvas [data-bond] line");
    return lines[lines.length - 1]?.x1.baseVal.value === x;
  }, lines.at(-1)[0]);
  await choose("space-x");
  await dialog.waitFor();
  await guides.nth(1).waitFor({ state: "attached" });
  assert.ok((await dialog.boundingBox()).height <= 44, "the spacing preview uses one row");
  for (const value of [...gaps(await lineGeometry(canvas)), ...await measure()]) near(value, 7.19921875, 0.00003);
  await gap.fill("-2");
  await dialog.getByRole("alert").getByText("Enter a nonnegative gap in points").waitFor();
  assert.equal(await dialog.getByRole("button", { name: "Apply", exact: true }).isDisabled(), true);
  await gap.fill("24");
  const waitForExactGap = () => page.waitForFunction(() => {
    const lines = Array.from(document.querySelectorAll("[data-spacing-guide] [data-gap-line]"));
    return lines.length === 2 && lines.every(line => Math.abs(line.x2.baseVal.value - line.x1.baseVal.value - 24) < 0.001);
  });
  await waitForExactGap();
  const exact = await lineGeometry(canvas);
  assert.deepEqual(exact.slice(0, 9), initial.slice(0, 9));
  for (const value of gaps(exact)) near(value, 24, 0.00003);
  exact.forEach((line, i) => near(bondLength(line), bondLength(initial[i]), 0.00004));
  await screenshot(page, "spacing-preview.png");
  await page.setViewportSize({ width: 360, height: 650 });
  assert.ok((await dialog.boundingBox()).height <= 44, "the preview uses one row at 360 px");
  await page.setViewportSize({ width: 1280, height: 850 });
  await gap.press("Escape");
  await dialog.waitFor({ state: "detached" });
  assert.deepEqual(await lineGeometry(canvas), initial);

  await choose("space-x");
  await dialog.waitFor();
  await click(1050, 600);
  await dialog.waitFor({ state: "detached" });
  assert.deepEqual(await lineGeometry(canvas), initial);

  await choose("space-x");
  await gap.fill("24");
  await waitForExactGap();
  await dialog.getByRole("button", { name: "Apply", exact: true }).click();
  await dialog.waitFor({ state: "detached" });
  await canvas.press("Control+z");
  await waitForGeometry(initial);
  assert.deepEqual(await lineGeometry(canvas), initial);
  await canvas.press("Control+Shift+z");
  await waitForGeometry(exact);
  assert.deepEqual(await lineGeometry(canvas), exact);
  await canvas.press("Control+a");
  await choose("middle");
  await click(1080, 570);
  for (const value of gaps(await lineGeometry(canvas))) near(value, 24, 0.00003);
  await screenshot(page, "spaced-molecules.png");

  async function save(format, artifact) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && artifact) await download.saveAs(resolve(folder, `${artifact}.${format}`));
    return readFile(await download.path());
  }
  const files = [["cdxml", await save("cdxml", "spaced-molecules")], ["cdx", await save("cdx", "spaced-molecules")]];
  for (const [format, buffer] of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name: `spaced-molecules.${format}`,
      mimeType: "application/octet-stream", buffer });
    await countBonds(17);
    for (const value of gaps(await lineGeometry(canvas))) near(value, 24, 0.00006);
    const identity = (await save("smiles")).toString().trim().split(".").sort();
    assert.deepEqual(identity, ["C1CCCC1", "C1CCCCC1", "c1ccccc1"]);
  }

  const reopened = await lineGeometry(canvas);
  await canvas.press("Control+a");
  await tools.getByText("Tools", { exact: true }).click();
  await tools.getByRole("button", { name: "Commands…" }).click();
  const panel = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = panel.getByRole("textbox", { name: "Drawing snapshot" });
  const before = JSON.parse(await snapshot.inputValue());
  await panel.getByRole("textbox", { name: "Command plan" }).fill(JSON.stringify({
    version: 1, base: before.revision, commands: [{ op: "distribute", axis: "x", gap: 18 }],
  }));
  await panel.getByRole("button", { name: "Preview commands" }).click();
  await panel.getByRole("img", { name: "After commands" }).waitFor();
  assert.equal(JSON.parse(await snapshot.inputValue()).revision, before.revision);
  await panel.getByRole("button", { name: "Apply commands" }).click();
  await panel.getByRole("button", { name: "Close drawing commands" }).click();
  const expected = reopened.map((line, i) => line.map((v, j) => j % 2 ? v : v - (i < 9 ? 0 : i < 14 ? 6 : 12)));
  await waitForGeometry(expected);
  for (const value of gaps(await lineGeometry(canvas))) near(value, 18, 0.00006);
  await canvas.press("Control+z");
  await waitForGeometry(reopened);
  assert.deepEqual(await lineGeometry(canvas), reopened);
});

test("draw linear and branched repeat units and reopen both ChemDraw formats", async t => {
  const { page, canvas, tools, tool, drag, countBonds } = await drawing(t);
  await tool("Chain");
  await drag([145, 255], [255, 255]);
  await countBonds(4);
  await drag([430, 255], [510, 255]);
  await countBonds(7);
  await tool("Bond");
  await page.mouse.click(...await lineEnd(canvas, 4, 2));
  await countBonds(8);

  const inspector = page.getByRole("dialog", { name: "Repeat unit" });
  const brackets = canvas.locator("[data-repeat-bracket]");
  async function pickInterior(first, second) {
    await tool("Select");
    await page.mouse.click(...await lineEnd(canvas, first, 2));
    await page.keyboard.down("Shift");
    await page.mouse.click(...await lineEnd(canvas, second, 2));
    await page.keyboard.up("Shift");
  }
  await pickInterior(0, 1);
  await tools.getByText("Edit", { exact: true }).click();
  await tools.getByRole("button", { name: "Repeat unit…", exact: true }).click();
  await brackets.nth(1).waitFor();
  await inspector.getByRole("button", { name: "Apply", exact: true }).click();

  await pickInterior(4, 5);
  await canvas.press("Shift+p");
  await inspector.getByLabel("Repeat label").fill("m");
  await inspector.getByLabel("Bracket shape").selectOption("round");
  await inspector.getByLabel("Connectivity").selectOption("head-to-head");
  await brackets.nth(3).waitFor();
  await screenshot(page, "standalone-repeat-preview.png");
  await inspector.getByRole("button", { name: "Apply", exact: true }).click();
  await inspector.waitFor({ state: "detached" });
  await canvas.press("Control+z");
  await brackets.nth(2).waitFor({ state: "detached" });
  await canvas.press("Control+Shift+z");
  await brackets.nth(3).waitFor();
  assert.deepEqual(await brackets.evaluateAll(shapes => shapes.map(el => el.getAttribute("data-repeat-bracket"))),
    ["square", "square", "round", "round"]);
  const labelRight = await canvas.getByText("m", { exact: true }).evaluate(el => {
    const { x, width } = el.closest("text").getBBox();
    return x + width;
  });
  const [, , , , , , , branch] = await lineGeometry(canvas);
  assert.ok(labelRight < Math.min(branch[0], branch[2]) - 0.25);
  const repeatLabel = canvas.getByText("m", { exact: true });
  const bondGeometry = await lineGeometry(canvas);
  await tool("Bond");
  await repeatLabel.hover({ force: true });
  await canvas.press("-");
  const charge = brackets.locator("[data-bracket-annotation]");
  await charge.getByText("−", { exact: true }).waitFor();
  await canvas.press("Shift+g");
  await charge.getByText("‡ −", { exact: true }).waitFor();
  await tool("Select");
  await repeatLabel.hover({ force: true });
  await canvas.press("Enter");
  await inspector.getByText("Edit repeat unit", { exact: true }).waitFor();
  await inspector.getByLabel("Repeat label").fill("p");
  await inspector.getByRole("button", { name: "Apply", exact: true }).click();
  await canvas.getByText("p", { exact: true }).waitFor();
  await canvas.press("ControlOrMeta+z");
  await repeatLabel.waitFor();
  assert.deepEqual(await lineGeometry(canvas), bondGeometry);
  const repeatStroke = brackets.nth(3).locator("path").first();
  const pointOnBracket = await repeatStroke.evaluate(path => {
    const local = path.getPointAtLength(path.getTotalLength() * 0.15);
    const screen = local.matrixTransform(path.getScreenCTM());
    return [screen.x, screen.y];
  });
  await page.mouse.dblclick(...pointOnBracket);
  await inspector.getByText("Edit repeat unit", { exact: true }).waitFor();
  await inspector.getByRole("button", { name: "Cancel", exact: true }).click();
  await inspector.waitFor({ state: "detached" });
  await canvas.locator("[data-transform-frame]").waitFor({ state: "detached" });
  await page.mouse.click(...pointOnBracket, { button: "right" });
  await page.getByRole("menu", { name: "Bracket options" }).getByRole("menuitem", { name: "Edit repeat unit…" }).click();
  await inspector.getByText("Edit repeat unit", { exact: true }).waitFor();
  await inspector.getByRole("button", { name: "Cancel", exact: true }).click();
  await inspector.waitFor({ state: "detached" });
  await page.mouse.move(750, 450);
  await screenshot(page, "standalone-repeat-units.png");

  const files = new Map();
  for (const format of ["cdxml", "cdx", "svg"]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `annotated-repeat-unit.${format}`));
    files.set(format, await readFile(await download.path()));
  }
  const xml = new DOMParser().parseFromString(files.get("cdxml").toString(), "application/xml");
  const groups = Array.from(xml.getElementsByTagName("bracketedgroup"));
  assert.deepEqual(groups.map(group => group.getAttribute("SRULabel")), ["n", "m"]);
  assert.deepEqual(groups.map(group => group.getAttribute("PolymerRepeatPattern")), ["HeadToTail", "HeadToHead"]);
  assert.deepEqual(groups.map(group => Array.from(group.getElementsByTagName("bracketattachment"),
    attachment => attachment.getElementsByTagName("crossingbond").length).sort()), [[1, 1], [1, 2]]);
  const marks = Array.from(xml.getElementsByTagName("graphic"));
  assert.deepEqual(marks.map(mark => mark.getAttribute("BracketUsage") || null), [null, "SRU", null, "SRU"]);
  const tags = [...xml.getElementsByTagName("objecttag")];
  assert.deepEqual(tags.filter(tag => tag.getAttribute("Name") === "bracketusage").map(tag => [tag.getAttribute("Name"), tag.textContent]),
    [["bracketusage", "n"], ["bracketusage", "m"]]);
  const annotated = tags.filter(tag => tag.getAttribute("Name")?.startsWith("/molsketch/bracket-annotation/"));
  assert.equal(annotated.length, 1);
  assert.equal(annotated[0].parentNode.textContent, "‡ −");
  assert.ok([...xml.getElementsByTagName("n")].every(atom => !Number(atom.getAttribute("Charge"))));

  files.set("native.cdxml", await readFile(new URL("../fixtures/native/repeat-units-roundtrip.cdxml", import.meta.url)));
  files.set("native-annotated.cdxml", await readFile(new URL("../fixtures/native/annotated-repeat-unit.cdxml", import.meta.url)));
  for (const [format, buffer] of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name: `repeat-units.${format}`, mimeType: "application/octet-stream", buffer });
    await countBonds(8);
    await brackets.nth(3).waitFor();
    await canvas.getByText("n", { exact: true }).waitFor();
    await canvas.getByText("m", { exact: true }).waitFor();
    if (format !== "native.cdxml") await charge.getByText("‡ −", { exact: true }).waitFor();
    await pickInterior(4, 5);
    await canvas.press("Shift+p");
    await inspector.getByText("Edit repeat unit", { exact: true }).waitFor();
    assert.equal(await inspector.getByLabel("Connectivity").inputValue(), "head-to-head");
    await inspector.getByRole("button", { name: "Cancel", exact: true }).click();
  }
});

test("define a named R-group from a drawn query and two detached alternatives", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  const group = canvas.locator("[data-alternative-frame]");
  const markers = canvas.locator("[data-attachment-point]");
  const pick = page.getByRole("region", { name: "Define R-group" });
  const define = pick.getByRole("button", { name: "Define R-group", exact: true });
  const status = page.getByRole("status");
  const file = tools.getByText("File", { exact: true });
  const end = (index, number) => canvas.locator("[data-bond]").nth(index).locator("line").first().evaluate((line, n) => {
    const {x, y} = new DOMPoint(line[`x${n}`].baseVal.value, line[`y${n}`].baseVal.value).matrixTransform(line.getScreenCTM());
    return [x, y];
  }, number);
  const menuItem = name => page.getByRole("menuitem", { name, exact: true });
  const changeElement = async (index, number, name) => {
    await page.mouse.click(...await end(index, number), { button: "right" });
    await menuItem(name).click();
  };

  await tool("Benzene");
  await click(218, 340);
  await countBonds(6);
  const vertices = await Promise.all(Array.from({length: 6}, (_, i) => end(i, 1)));
  const ringRight = vertices.reduce((best, vertex) => vertex[0] > best[0] ? vertex : best);
  await tool("Bond");
  await page.mouse.click(...ringRight);
  await countBonds(7);
  await drag([530, 340], [566, 340]);
  await countBonds(8);
  await drag([630, 340], [666, 340]);
  await countBonds(9);
  await page.mouse.click(...await end(8, 2));
  await countBonds(10);
  await tool("Select");
  await changeElement(7, 2, "Fluorine");
  await changeElement(8, 2, "Oxygen");
  const start = async () => {
    const ends = await Promise.all([end(6, 1), end(6, 2)]);
    const leaf = ends[0][0] > ends[1][0] ? ends[0] : ends[1];
    await page.mouse.click(...leaf, { button: "right" });
    await menuItem("Define R-group…").click();
    await pick.waitFor();
  };
  await start();
  assert.ok(await define.isDisabled());
  const portSites = canvas.locator("[data-r-group-site]");
  assert.equal(await portSites.count(), 4);
  const selectPort = async (bond, n = 1) => page.mouse.click(...await end(bond, n));
  await selectPort(7);
  await markers.first().waitFor();
  assert.ok(await define.isDisabled());
  await selectPort(7);
  await group.waitFor({ state: "detached" });
  await selectPort(7);
  await group.waitFor();
  await canvas.press("Escape");
  await pick.waitFor({ state: "detached" });
  await group.waitFor({ state: "detached" });
  assert.equal(await canvas.locator("text").filter({ hasText: /^R1$/ }).count(), 0);

  await start();
  await selectPort(7);
  await selectPort(8);
  await status.getByText("2 picked", { exact: false }).waitFor();
  await screenshot(page, "r-group-definition-preview.png");
  await define.click();
  await status.getByText("Defined R1 with 2 alternatives", { exact: true }).waitFor();
  assert.deepEqual(await markers.allTextContents(), ["1", "1"]);
  await canvas.press("Control+z");
  await group.waitFor({ state: "detached" });
  await countBonds(10);
  await canvas.press("Control+Shift+z");
  await group.waitFor();
  assert.equal(await canvas.locator("text").filter({ hasText: /^R1$/ }).count(), 2);
  await click(920, 450);
  await screenshot(page, "authored-r-group.png");

  async function save(format) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tools.getByRole("button", {
      name: `Save ${format.toUpperCase()}`, exact: true,
    }).click()]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `authored-r-group.${format}`));
    return readFile(await download.path());
  }
  const files = new Map();
  for (const format of ["cdxml", "cdx", "svg"]) files.set(format, await save(format));
  const xml = new DOMParser().parseFromString(files.get("cdxml").toString(), "application/xml");
  const nativeGroup = xml.getElementsByTagName("altgroup")[0];
  const query = Array.from(xml.getElementsByTagName("n")).find(n => n.getAttribute("NodeType") === "NamedAlternativeGroup");
  const alternatives = Array.from(nativeGroup.getElementsByTagName("fragment"));
  assert.equal(query.getAttribute("AltGroupID"), nativeGroup.getAttribute("id"));
  assert.equal(query.textContent, "R1");
  assert.equal(nativeGroup.getAttribute("Valence"), "1");
  assert.deepEqual(alternatives.map(fragment => fragment.getElementsByTagName("b").length), [1, 2]);
  for (const fragment of alternatives) {
    const ports = Array.from(fragment.getElementsByTagName("n")).filter(n => n.getAttribute("NodeType") === "ExternalConnectionPoint");
    assert.deepEqual(ports.map(n => n.getAttribute("ExternalConnectionNum")), ["1"]);
  }

  for (const [format, buffer] of files) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator('input[type=file]').setInputFiles({ name: `authored-r-group.${format}`, mimeType: "application/octet-stream", buffer });
    await countBonds(10);
    await group.waitFor();
    assert.deepEqual(await markers.allTextContents(), ["1", "1"]);
    assert.equal(await canvas.locator("text").filter({ hasText: /^R1$/ }).count(), 2);
  }
});

test("rank both attachments on an R-group query and its drawn alternatives", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  const picker = page.getByRole("region", { name: "Define R-group" });
  const apply = picker.getByRole("button", { name: "Define R-group", exact: true });
  const file = tools.getByText("File", { exact: true });
  const status = page.getByRole("status");
  const frame = canvas.locator("[data-alternative-frame]");
  const queryRanks = canvas.locator("[data-query-attachment-rank]");
  const alternativeRanks = canvas.locator("[data-attachment-point]");
  const menu = name => page.getByRole("menuitem", { name, exact: true });
  const end = (index, n) => lineEnd(canvas, index, n);
  const add = async (x, y, index) => {
    await drag([x, y], [x + 36, y]);
    await countBonds(index + 1);
    await page.mouse.click(...await end(index, 2));
    await countBonds(index + 2);
  };

  await tool("Bond");
  await add(225, 300, 0);
  await add(525, 300, 2);
  await add(525, 385, 4);
  await page.mouse.click(...await end(5, 2));
  await countBonds(7);
  await tool("Select");
  for (const [index, n, name] of [[1, 2, "Nitrogen"], [4, 2, "Oxygen"]]) {
    await page.mouse.click(...await end(index, n), { button: "right" });
    await menu(name).click();
  }
  const queryPoint = await end(0, 2);
  const endpoints = await Promise.all([[2, 1], [3, 2], [4, 1], [6, 2]].map(([i, n]) => end(i, n)));
  const queryBonds = await canvas.locator("[data-bond]").evaluateAll(bonds => bonds.slice(0, 2).map(b => b.getAttribute("data-bond")));
  const start = async () => {
    await page.mouse.click(...queryPoint, { button: "right" });
    await menu("Define R-group…").click();
    await picker.waitFor();
  };
  const rank = id => canvas.locator(`[data-r-group-query-bond="${id}"]`).evaluate(line => {
    const middle = n => (line[`${n}1`].baseVal.value + line[`${n}2`].baseVal.value) / 2;
    const p = new DOMPoint(middle("x"), middle("y")).matrixTransform(line.getScreenCTM());
    return [p.x, p.y];
  }).then(p => page.mouse.click(...p));
  await start();
  await status.getByText("pick bond 1", { exact: false }).waitFor();
  await rank(queryBonds[0]);
  await status.getByText("pick bond 2", { exact: false }).waitFor();
  await picker.getByRole("button", { name: "Reset ranks" }).click();
  await status.getByText("pick bond 1", { exact: false }).waitFor();
  await rank(queryBonds[1]);
  await rank(queryBonds[0]);
  await status.getByText("0 complete", { exact: false }).waitFor();
  assert.deepEqual(await queryRanks.allTextContents(), ["1", "2"]);

  for (const i of [0, 3, 1]) await page.mouse.click(...endpoints[i]);
  await status.getByText("1 complete", { exact: false }).waitFor();
  assert.ok(await apply.isDisabled());
  await page.mouse.click(...endpoints[2]);
  await status.getByText("2 complete", { exact: false }).waitFor();
  assert.ok(await apply.isEnabled());
  await screenshot(page, "r-group-rank-preview.png");
  await canvas.press("Escape");
  await picker.waitFor({ state: "detached" });
  assert.equal(await frame.count(), 0);

  await start();
  await rank(queryBonds[1]);
  await rank(queryBonds[0]);
  for (const i of [0, 3, 1, 2]) await page.mouse.click(...endpoints[i]);
  await canvas.press("Enter");
  await status.getByText("Defined R1 with 2 alternatives", { exact: true }).waitFor();
  assert.deepEqual(await queryRanks.allTextContents(), ["1", "2"]);
  assert.deepEqual(await alternativeRanks.allTextContents(), ["1", "2", "2", "1"]);
  await canvas.press("Control+z");
  await frame.waitFor({ state: "detached" });
  await canvas.press("Control+Shift+z");
  await frame.waitFor();
  await click(970, 500);
  await screenshot(page, "ranked-r-group.png");

  const downloads = [];
  for (const format of ["cdxml", "cdx", "svg"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tools.getByRole("button", {
      name: `Save ${format.toUpperCase()}`, exact: true,
    }).click()]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `ranked-r-group.${format}`));
    downloads.push([format, await readFile(await download.path())]);
  }
  const doc = new DOMParser().parseFromString(downloads[0][1].toString(), "application/xml");
  const group = doc.getElementsByTagName("altgroup")[0];
  const query = Array.from(doc.getElementsByTagName("n")).find(n => n.hasAttribute("AltGroupID"));
  const savedQueryBonds = Array.from(query.parentNode.getElementsByTagName("b")).map(b => b.getAttribute("id"));
  assert.equal(group.getAttribute("Valence"), "2");
  assert.equal(query.getAttribute("BondOrdering"), `${queryBonds[1]} ${queryBonds[0]}`);
  assert.deepEqual(savedQueryBonds, queryBonds.toReversed());
  for (const fragment of Array.from(group.getElementsByTagName("fragment"))) {
    const ports = Array.from(fragment.getElementsByTagName("n"))
      .filter(n => n.hasAttribute("ExternalConnectionNum"));
    assert.deepEqual(ports.map(n => n.getAttribute("ExternalConnectionNum")), ["1", "2"]);
    assert.equal(fragment.getAttribute("ConnectionOrder"), ports.map(n => n.getAttribute("id")).join(" "));
  }

  for (const [format, buffer] of downloads) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator('input[type=file]').setInputFiles({ name: `ranked-r-group.${format}`, mimeType: "application/octet-stream", buffer });
    await countBonds(7);
    await frame.waitFor();
    assert.deepEqual(await queryRanks.allTextContents(), ["1", "2"]);
    assert.deepEqual(await alternativeRanks.allTextContents(), ["1", "2", "2", "1"]);
  }
});

test("a selected ChemDraw query carries its R-group definition through copy and drop", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const original = await readFile(new URL("../fixtures/native/named-r-group.cdxml", import.meta.url));
  const open = async (name, buffer) => {
    await file.click();
    await tools.locator('input[type=file]').setInputFiles({ name, mimeType: "application/octet-stream", buffer });
  };
  const save = async (stem, format, selection = false) => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${selection ? "selection as " : ""}${format.toUpperCase()}`, exact: true }).click()]);
    const name = `${stem}.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, buffer: await readFile(await download.path()) };
  };
  const checkGroups = (buffer, count) => {
    const xml = new DOMParser().parseFromString(buffer.toString(), "application/xml");
    const groups = Array.from(xml.getElementsByTagName("altgroup"));
    const atoms = Array.from(xml.getElementsByTagName("n"));
    const queries = atoms.filter(atom => atom.getAttribute("NodeType") === "NamedAlternativeGroup");
    assert.equal(groups.length, count);
    assert.equal(queries.length, count);
    assert.deepEqual(queries.map(atom => atom.getAttribute("AltGroupID")).sort(),
      groups.map(group => group.getAttribute("id")).sort());
    return groups.map(group => {
      const query = queries.find(atom => atom.getAttribute("AltGroupID") === group.getAttribute("id"));
      const pair = attribute => group.getAttribute(attribute).split(/\s+/).map(Number);
      const [x, y] = query.getAttribute("p").split(/\s+/).map(Number);
      assert.equal(group.getElementsByTagName("fragment").length, 2);
      const ports = Array.from(group.getElementsByTagName("n"))
        .filter(atom => atom.getAttribute("NodeType") === "ExternalConnectionPoint");
      assert.deepEqual(ports.map(atom => atom.getAttribute("ExternalConnectionNum")), ["1", "1"]);
      assert.equal(group.getAttribute("Valence"), "1");
      const title = Array.from(group.childNodes).find(node => node.nodeName === "t");
      assert.equal(title?.textContent, "R1");
      const textFrame = pair("TextFrame");
      const groupFrame = pair("GroupFrame");
      for (const [actual, expected] of [[textFrame, [50.06, -19, 140.06, -1]],
        [groupFrame, [50.06, -1, 140.06, 36]]]) {
        for (let i = 0; i < expected.length; i++) near(actual[i] - (i % 2 ? y : x), expected[i], 0.002);
      }
      return textFrame[0];
    });
  };

  await open("named-r-group.cdxml", original);
  await countBonds(5);
  await canvas.getByText("Unrelated caption", { exact: true }).waitFor();
  const parentBond = canvas.locator('[data-bond="5"] line').first();
  const target = await parentBond.evaluate(line => {
    const p = new DOMPoint((line.x1.baseVal.value + line.x2.baseVal.value) / 2,
      (line.y1.baseVal.value + line.y2.baseVal.value) / 2).matrixTransform(line.getScreenCTM());
    return [p.x, p.y];
  });
  await page.mouse.dblclick(...target);
  await page.context().grantPermissions(["clipboard-read", "clipboard-write"]);
  await file.click();
  await tools.getByRole("button", { name: "Copy vector artwork", exact: true }).click();
  await page.getByRole("status").getByText(/SVG (artwork|link) copied/).waitFor();
  assert.match(await page.evaluate(() => navigator.clipboard.readText()), /^data:image\/svg\+xml;base64,/);
  const xml = await save("selected-r-group", "cdxml", true);
  checkGroups(xml.buffer, 1);
  assert.doesNotMatch(xml.buffer.toString(), /Unrelated caption/);
  const cdx = await save("selected-r-group", "cdx", true);
  await open(cdx.name, cdx.buffer);
  await countBonds(5);
  await canvas.getByText("Unrelated caption", { exact: true }).waitFor({ state: "detached" });
  checkGroups((await save("reopened-r-group", "cdxml")).buffer, 1);

  await file.click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  await tool("Bond");
  await click(100, 170);
  await countBonds(1);
  await tool("Select");
  for (const [index, sample] of [cdx, xml].entries()) {
    const at = [400 + index * 540, 350];
    const [clientX, clientY] = await point(at);
    await canvas.evaluate((element, { name, bytes, clientX, clientY }) => {
      const dataTransfer = new DataTransfer();
      dataTransfer.items.add(new File([new Uint8Array(bytes)], name, { type: "application/octet-stream" }));
      element.dispatchEvent(new DragEvent("drop", { bubbles: true, cancelable: true,
        dataTransfer, clientX, clientY, shiftKey: true }));
    }, { name: sample.name, bytes: [...sample.buffer], clientX, clientY });
    await page.getByRole("status").getByText(/Click or press Enter to place/).waitFor();
    await click(...at);
    await countBonds(6 + index * 5);
  }
  await canvas.press("Control+z");
  await countBonds(6);
  await canvas.press("Control+Shift+z");
  await countBonds(11);
  await click(1130, 450);
  await screenshot(page, "composed-r-group-queries.png");
  const placed = await save("composed-r-group-queries", "cdxml");
  const [first, second] = checkGroups(placed.buffer, 2).sort((a, b) => a - b);
  near(second - first, 216, 0.01);
  const compound = await save("composed-r-group-queries", "cdx");
  await open(compound.name, compound.buffer);
  await countBonds(11);
  checkGroups((await save("reopened-composed-r-groups", "cdxml")).buffer, 2);
  await page.mouse.move(...await point([670, 548]));
  await canvas.press(process.platform === "darwin" ? "Meta+v" : "Control+v");
  await countBonds(16);
  checkGroups((await save("pasted-r-group", "cdxml")).buffer, 3);
});

test("drag a visible R-group frame without moving its query molecule", async t => {
  const { page, canvas, tools, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const name = "named-r-group.cdxml";
  await file.click();
  await tools.locator('input[type=file]').setInputFiles({ name, mimeType: "application/xml",
    buffer: await readFile(new URL(`../fixtures/native/${name}`, import.meta.url)) });
  await countBonds(5);

  const frame = canvas.locator("[data-alternative-frame]");
  await frame.waitFor();
  const ports = canvas.locator("[data-attachment-point]");
  assert.deepEqual(await ports.allTextContents(), ["1", "1"]);
  const position = () => frame.evaluate(element => {
    const {x, y, width, height} = element.getBBox();
    return [x, y, width, height];
  });
  assert.deepEqual(await position(), [125, 47, 90, 55]);
  const sourceBond = await lineEnd(canvas, 0, 1);
  const portBoxes = () => ports.evaluateAll(elements => elements.map(element => {
    const {x, y} = element.getBBox();
    return [x, y];
  }));
  const before = await portBoxes();
  const [grip, zoom] = await frame.evaluate(element => {
    const {x, y, width} = element.getBBox();
    const matrix = element.getScreenCTM();
    const point = new DOMPoint(x + width / 2, y).matrixTransform(matrix);
    return [[point.x, point.y], matrix.a];
  });
  const delta = [12, 20];
  await page.mouse.move(...grip);
  await page.mouse.down();
  await page.mouse.move(...grip.map((value, i) => value + zoom * delta[i]), { steps: 5 });
  await page.mouse.up();
  const moved = await position();
  near(moved[0], 125 + delta[0], 0.05);
  near(moved[1], 47 + delta[1], 0.05);
  assert.deepEqual(moved.slice(2), [90, 55]);
  assert.deepEqual(await lineEnd(canvas, 0, 1), sourceBond);
  for (const [index, point] of (await portBoxes()).entries()) {
    point.forEach((value, i) => near(value - before[index][i], delta[i], 0.05));
  }
  await canvas.press("Control+z");
  await page.waitForFunction(() => document.querySelector('[data-alternative-frame]').getBBox().x === 125);
  await canvas.press("Control+Shift+z");
  await page.waitForFunction(x => Math.abs(document.querySelector('[data-alternative-frame]').getBBox().x - x) < 0.001, moved[0]);
  const title = canvas.locator("text").filter({ hasText: /^R1$/ }).last();
  const titleBox = await title.boundingBox();
  await page.mouse.move(titleBox.x + titleBox.width / 2, titleBox.y + titleBox.height / 2);
  await canvas.press("t");
  const nameField = page.getByRole("textbox", { name: "R-group name" });
  await nameField.fill("");
  await page.getByRole("alert").getByText("Enter a name for the R-group").waitFor();
  await nameField.fill("R12");
  await nameField.press("Control+Enter");
  await nameField.waitFor({ state: "detached" });
  assert.equal(await canvas.locator("text").filter({ hasText: /^R12$/ }).count(), 2);
  await screenshot(page, "moved-r-group-frame.png");

  for (const format of ["svg", "cdxml", "cdx"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tools.getByRole("button", {
      name: `Save ${format.toUpperCase()}`, exact: true,
    }).click()]);
    const name = `moved-r-group-frame.${format}`;
    const buffer = await readFile(await download.path());
    if (format === "cdxml") {
      const xml = new DOMParser().parseFromString(buffer.toString(), "application/xml");
      const group = xml.getElementsByTagName("altgroup")[0];
      const query = Array.from(xml.getElementsByTagName("n")).find(atom => atom.getAttribute("NodeType") === "NamedAlternativeGroup");
      assert.equal(query.getAttribute("AltGroupID"), group.getAttribute("id"));
      assert.equal(query.getElementsByTagName("t")[0].textContent, "R12");
    }
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator('input[type=file]').setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(5);
    (await position()).forEach((value, i) => near(value, moved[i], 0.002));
    assert.deepEqual(await ports.allTextContents(), ["1", "1"]);
    assert.equal(await canvas.locator("text").filter({ hasText: /^R12$/ }).count(), 2);
  }
});

test("choose an imported atom and ring bond to attach and fuse native drawings", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  await tool("Benzene");
  await click(250, 280);
  await click(640, 280);
  await countBonds(12);

  const choose = page.getByRole("button", { name: "Choose join site…", exact: true });
  const picker = page.getByRole("dialog", { name: "Imported join site" });
  async function preview(filename, source) {
    const [clientX, clientY] = await point([940, 260]);
    await canvas.evaluate((element, { filename, source, clientX, clientY }) => {
      const dataTransfer = new DataTransfer();
      dataTransfer.items.add(new File([source], filename, { type: "application/xml" }));
      element.dispatchEvent(new DragEvent("drop", { bubbles: true, cancelable: true,
        dataTransfer, clientX, clientY, shiftKey: true }));
    }, { filename, source, clientX, clientY });
    await choose.click();
    await picker.waitFor();
  }
  async function save(format, selection = false) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${selection ? "selection as " : ""}${format.toUpperCase()}`, exact: true }).click(),
    ]);
    return download;
  }
  const cdxml = body => `<CDXML BondLength="14.3984375" LineWidth="0.907073974609375" LabelFont="3" LabelSize="10">
    <page id="20"><fragment id="21">${body}</fragment></page></CDXML>`;
  await preview("methanol.cdxml", cdxml(`
    <n id="1" p="40 65" Element="6"/>
    <n id="2" p="54.3984375 65" Element="8" NumHydrogens="1">
      <t p="51 68" BoundingBox="51 59 66 69"><s font="3" face="96">OH</s></t>
    </n><b id="3" B="1" E="2" Order="1"/>`));
  await screenshot(page, "import-join-site.png");
  await picker.getByRole("button", { name: "O atom 2", exact: true }).press("Enter");
  await picker.waitFor({ state: "detached" });
  await click(940, 260);
  await choose.waitFor();
  const host = await lineEnd(canvas, 0, 1);
  await page.mouse.move(...host);
  await countBonds(14);
  await page.mouse.click(...host);
  await choose.waitFor({ state: "detached" });
  await canvas.getByText("O", { exact: true }).waitFor();
  assert.equal((await readFile(await (await save("smiles", true)).path(), "utf8")).trim(), "COc1ccccc1");

  await canvas.press("Control+z");
  await countBonds(12);
  await canvas.press("Control+Shift+z");
  await countBonds(14);
  await preview("pyridine.cdxml", cdxml(`
    <n id="1" p="78 61" Element="7"/><n id="2" p="90.469406 68.199219"/>
    <n id="3" p="90.469406 82.597656"/><n id="4" p="78 89.796875"/>
    <n id="5" p="65.530594 82.597656"/><n id="6" p="65.530594 68.199219"/>
    <b id="7" B="1" E="2" Order="2"/><b id="8" B="2" E="3"/>
    <b id="9" B="3" E="4" Order="2"/><b id="10" B="4" E="5"/>
    <b id="11" B="5" E="6" Order="2"/><b id="12" B="6" E="1"/>`));
  await picker.getByRole("button", { name: "Ring bond 3–4", exact: true }).click();
  await picker.waitFor({ state: "detached" });
  const hostEdge = await canvas.locator("[data-bond]").evaluateAll(groups => {
    const target = groups.slice(6, 12).find(group => group.querySelectorAll("line").length === 2).querySelector("line");
    const p = new DOMPoint((target.x1.baseVal.value + target.x2.baseVal.value) / 2,
      (target.y1.baseVal.value + target.y2.baseVal.value) / 2).matrixTransform(target.getScreenCTM());
    return [p.x, p.y];
  });
  await page.mouse.move(...hostEdge);
  await countBonds(19);
  await page.mouse.click(...hostEdge);
  await choose.waitFor({ state: "detached" });
  await canvas.getByText("N", { exact: true }).waitFor();
  assert.equal((await readFile(await (await save("smiles", true)).path(), "utf8")).trim(), "c1ccc2cnccc2c1");

  await canvas.press("Escape");
  await canvas.locator("[data-transform-frame]").waitFor({ state: "detached" });
  await screenshot(page, "import-joined-molecules.png");
  for (const format of ["cdxml", "cdx"]) {
    const download = await save(format);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `import-joined-molecules.${format}`));
    if (format === "cdxml") {
      const xml = new DOMParser().parseFromString(await readFile(await download.path(), "utf8"), "application/xml");
      const fragments = Array.from(xml.getElementsByTagName("fragment"));
      assert.deepEqual(fragments.map(fragment => fragment.getElementsByTagName("b").length).sort((a, b) => a - b), [8, 11]);
      const oxygen = Array.from(xml.getElementsByTagName("n")).find(atom => atom.getAttribute("Element") === "8");
      assert.equal(oxygen.getAttribute("NumHydrogens"), "0");
    }
  }
});

test("join two native molecules with one bond and save one editable connection table", async t => {
  const { page, canvas, tools, tool, click, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  async function save(format, prefix = "joined-native-rings") {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool("Save " + format.toUpperCase())]);
    const name = prefix + "." + format;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  const open = async (copy, count) => {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(copy);
    await page.getByRole("status").getByText("Opened " + copy.name, { exact: false }).waitFor();
    await countBonds(count);
  };
  const check = (file, fragments, bonds) => {
    const xml = new DOMParser().parseFromString(file.buffer.toString(), "application/xml");
    const tables = Array.from(xml.getElementsByTagName("fragment"));
    assert.equal(tables.length, fragments);
    assert.equal(xml.getElementsByTagName("n").length, 12);
    assert.equal(xml.getElementsByTagName("b").length, bonds);
    for (const fragment of tables) {
      const children = Array.from(fragment.childNodes);
      const ids = new Set(children.filter(node => node.nodeName === "n").map(node => node.getAttribute("id")));
      for (const bond of children.filter(node => node.nodeName === "b")) {
        assert.ok(ids.has(bond.getAttribute("B")) && ids.has(bond.getAttribute("E")));
      }
    }
    return tables;
  };

  await tool("Benzene");
  await click(315, 300);
  await tool("Ring");
  await click(425, 300);
  await countBonds(12);
  const source = await save("cdxml", "separate-native-rings");
  const [left, right] = check(source, 2, 12);
  const positions = table => Array.from(table.getElementsByTagName("n"), atom =>
    atom.getAttribute("p").split(" ").map(Number)).sort(([x], [xx]) => x - xx);
  const ends = [positions(left).at(-1), positions(right)[0]];
  const screen = ([x, y]) => canvas.locator("[data-canvas-layer]").evaluate((layer, [x, y]) => {
    const point = new DOMPoint(x, y).matrixTransform(layer.getScreenCTM());
    return [point.x, point.y];
  }, [x, y]);
  await open(source, 12);
  const before = await lineGeometry(canvas);
  await tool("Bond");
  const [start, end] = await Promise.all(ends.map(screen));
  await page.mouse.move(...start);
  await page.mouse.down();
  await page.mouse.move(...end, { steps: 4 });
  await page.mouse.up();
  await countBonds(13);
  assert.deepEqual((await lineGeometry(canvas)).slice(0, before.length), before);
  await canvas.press("ControlOrMeta+z");
  await countBonds(12);
  check(await save("cdxml", "unjoined-native-rings"), 2, 12);
  await canvas.press("ControlOrMeta+Shift+z");
  await countBonds(13);
  await tool("Select");
  await click(900, 460);
  await screenshot(page, "joined-native-rings.png");

  const xml = await save("cdxml");
  check(xml, 1, 13);
  const identity = "c1ccc(C2CCCCC2)cc1";
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  for (const output of [xml, await save("cdx"), await save("svg")]) {
    await open(output, 13);
    assert.equal((await save("smiles")).buffer.toString().trim(), identity);
    check(await save("cdxml", "reopened-native-rings"), 1, 13);
  }
  const middle = ends[0].map((value, index) => (value + ends[1][index]) / 2);
  await page.mouse.move(...await screen(middle));
  await canvas.press("Delete");
  await countBonds(12);
  assert.deepEqual((await save("smiles")).buffer.toString().trim().split(".").sort(), ["C1CCCCC1", "c1ccccc1"]);
});

test("find heterocycle templates and join quinoline through a written amine", async t => {
  const { page, canvas, tools, tool, click, countBonds } = await drawing(t);
  const library = page.getByRole("dialog", { name: "Drawing templates" });
  const search = library.getByRole("searchbox", { name: "Search templates" });
  const choose = page.getByRole("button", { name: "Choose join site…", exact: true });
  const picker = page.getByRole("dialog", { name: "Template join site" });
  await page.setViewportSize({ width: 420, height: 700 });
  await canvas.press("Shift+t");
  await search.fill("not a template");
  await library.getByText("No matching templates").waitFor();
  await search.fill("INDOLE");
  await library.getByRole("button", { name: "Indole", exact: true }).waitFor();
  assert.equal(await library.locator(".template-card").count(), 1);
  await screenshot(page, "template-search-compact.png");
  await search.press("Enter");
  await library.waitFor({ state: "detached" });
  await page.setViewportSize({ width: 1280, height: 850 });
  await choose.waitFor();
  await click(380, 235);
  await countBonds(10);
  await choose.waitFor({ state: "detached" });

  // The single bond adjacent to C3 meets it without a clipped end.
  const c3 = await canvas.locator('[data-bond="16"] line').evaluate(line => {
    const p = new DOMPoint(line.x2.baseVal.value, line.y2.baseVal.value).matrixTransform(line.getScreenCTM());
    return [p.x, p.y];
  });
  await tool("Bond");
  await page.mouse.click(...c3);
  await countBonds(11);
  const endpoint = await lineEnd(canvas, -1, 2);
  await page.mouse.move(...endpoint);
  await canvas.press("t");
  const field = page.getByRole("textbox", { name: "Atom or label" });
  await field.fill("NH2");
  await field.press("Enter");
  await field.waitFor({ state: "detached" });
  const primary = canvas.locator("text").filter({ hasText: /^(NH2|H2N)$/ });
  await primary.waitFor();
  const original = await lineGeometry(canvas);
  const labelCentre = async () => {
    const { x, y, width, height } = await primary.boundingBox();
    return [x + width / 2, y + height / 2];
  };

  await canvas.press("Shift+t");
  await search.fill("quinoline");
  await library.getByRole("button", { name: "Quinoline", exact: true }).waitFor();
  await library.getByRole("button", { name: "Indole", exact: true }).waitFor({ state: "detached" });
  assert.equal(await library.locator(".template-card").count(), 2);
  await library.getByRole("button", { name: "Quinoline", exact: true }).press("Enter");
  await choose.click();
  await picker.getByRole("button", { name: "C atom 9", exact: true }).press("Enter");
  await picker.waitFor({ state: "detached" });
  await page.mouse.move(...await labelCentre());
  await page.getByText("Click or press Enter to attach · Replaces 1 hydrogen", { exact: true }).waitFor();
  await countBonds(23);
  await primary.waitFor({ state: "detached" });
  await screenshot(page, "template-quinoline-amine-preview.png");
  await canvas.press("Escape");
  await countBonds(11);
  assert.deepEqual(await lineGeometry(canvas), original);

  await canvas.press("Shift+t");
  await search.fill("quinoline");
  await library.getByRole("button", { name: "Quinoline", exact: true }).press("Enter");
  await choose.click();
  await picker.getByRole("button", { name: "C atom 9", exact: true }).click();
  await picker.waitFor({ state: "detached" });
  const target = await labelCentre();
  await page.mouse.move(...target);
  await page.getByText("Click or press Enter to attach · Replaces 1 hydrogen", { exact: true }).waitFor();
  await countBonds(23);
  await page.mouse.click(...target);
  await choose.waitFor({ state: "detached" });
  const finished = await lineGeometry(canvas);
  await canvas.press("Control+z");
  await countBonds(11);
  await primary.waitFor();
  assert.deepEqual(await lineGeometry(canvas), original);
  await canvas.press("Control+Shift+z");
  await countBonds(23);
  assert.deepEqual(await lineGeometry(canvas), finished);
  await click(920, 435);
  await screenshot(page, "template-quinoline-amine.png");

  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `template-quinoline-amine.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  const identity = "c1ccc2nc(Nc3c[nH]c4ccccc34)ccc2c1";
  const xml = await save("cdxml");
  const cdx = await save("cdx");
  const tree = new DOMParser().parseFromString(xml.buffer.toString("utf8"), "application/xml");
  const atoms = Array.from(tree.getElementsByTagName("n"));
  assert.equal(atoms.length, 20);
  assert.equal(atoms.filter(atom => atom.getAttribute("Element") === "7").length, 3);
  assert.ok(atoms.some(atom => atom.getAttribute("Element") === "7" && atom.getAttribute("NumHydrogens") === "1"));
  assert.equal((await save("smiles")).buffer.toString("utf8").trim(), identity);
  for (const file of [xml, cdx]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(23);
    assert.equal((await save("smiles")).buffer.toString("utf8").trim(), identity);
  }
});

test("assemble three chairs without overlapping neighbouring rings", async t => {
  const { page, canvas, tools, tool, click, countBonds } = await drawing(t);
  const library = page.getByRole("dialog", { name: "Drawing templates" });
  const choose = page.getByRole("button", { name: "Choose join site…", exact: true });
  const status = page.getByRole("status");
  const attach = status.getByText("Click or press Enter to attach", { exact: true });
  const blocked = status.getByText("Template overlaps nearby artwork", { exact: false });

  async function chair(name) {
    await canvas.press("Shift+t");
    await library.getByRole("searchbox").fill(name);
    // Click the thumbnail the same way as the name. Neither should choose a join site.
    await library.getByRole("button", { name, exact: true }).locator("svg").click();
    await choose.waitFor();
  }

  await chair("Cyclohexane chair");
  await click(320, 250);
  await countBonds(6);
  const oxygens = [];
  for (const [edge, label] of [[3, "OH"], [0, "HO"]]) {
    await page.mouse.move(...await lineEnd(canvas, edge, 1));
    await canvas.press("0");
    await countBonds(7 + oxygens.length);
    const end = await lineEnd(canvas, -1, 2);
    await page.mouse.move(...end);
    await canvas.press("o");
    await canvas.getByText(label, { exact: true }).waitFor();
    oxygens.push(end);
  }
  for (const [x, y] of [[475, 231], [441, 158]]) {
    await tool("Ring");
    await click(x, y);
    await tool("Select");
  }
  await countBonds(20);
  const original = await lineGeometry(canvas);
  const [right, left] = oxygens;
  await chair("Oxane chair");
  await page.mouse.move(...right);
  await attach.waitFor();
  await countBonds(27);
  const automatic = await lineGeometry(canvas);
  await screenshot(page, "three-chair-attachment-preview.png");

  // Deliberately aim into a stationary ring. Changing the modifier updates the same drag.
  await page.mouse.down();
  await page.mouse.move(right[0] + 68, right[1] - 25, { steps: 5 });
  await blocked.waitFor();
  await countBonds(20);
  await page.keyboard.down("Control");
  await countBonds(27);
  await page.keyboard.up("Control");
  await blocked.waitFor();
  await page.mouse.up();
  // The selected template may preview on the pointer after a rejected drag.
  await page.mouse.move(10, 10);
  await countBonds(20);
  assert.deepEqual(await lineGeometry(canvas), original);

  await page.mouse.move(...right);
  await attach.waitFor();
  await page.mouse.click(...right);
  await choose.waitFor({ state: "detached" });
  await countBonds(27);
  assert.deepEqual(await lineGeometry(canvas), automatic);
  await canvas.press("Control+z");
  await countBonds(20);
  assert.deepEqual(await lineGeometry(canvas), original);
  await canvas.press("Control+Shift+z");
  await countBonds(27);
  assert.deepEqual(await lineGeometry(canvas), automatic);

  await chair("Oxane chair");
  await choose.click();
  const picker = page.getByRole("dialog", { name: "Template join site" });
  await picker.getByRole("button", { name: "C atom 4", exact: true }).click();
  await picker.waitFor({ state: "detached" });
  await page.mouse.move(...left);
  await attach.waitFor();
  await page.mouse.down();
  await page.mouse.move(left[0] - 60, left[1] + 45, { steps: 5 });
  await status.getByText("Release to attach", { exact: true }).waitFor();
  await page.mouse.up();
  await choose.waitFor({ state: "detached" });
  await countBonds(34);
  await click(840, 520);
  await canvas.locator("[data-transform-frame]").waitFor({ state: "detached" });
  await screenshot(page, "three-chair-attachment.png");

  const fileMenu = tools.getByText("File", { exact: true });
  async function save(format) {
    await fileMenu.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `three-chair-attachment.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, buffer: await readFile(await download.path()) };
  }
  function geometry(buffer) {
    const xml = new DOMParser().parseFromString(buffer.toString(), "application/xml");
    return Array.from(xml.getElementsByTagName("fragment")).map(fragment => {
      const positions = new Map(Array.from(fragment.getElementsByTagName("n"))
        .map(node => [node.getAttribute("id"), node.getAttribute("p").split(" ").map(Number)]));
      return Array.from(fragment.getElementsByTagName("b"))
        .map(bond => ["B", "E"].map(end => positions.get(bond.getAttribute(end))));
    });
  }
  const side = ([x, y], [a, b], [c, d]) => (a - x) * (d - y) - (b - y) * (c - x);
  const cross = ([a, b], [c, d]) => side(a, b, c) * side(a, b, d) < -1e-6 &&
    side(c, d, a) * side(c, d, b) < -1e-6;
  const files = [await save("cdxml"), await save("cdx")];
  const [connected, ...neighbours] = geometry(files[0].buffer);
  assert.equal(connected.length, 22);
  assert.deepEqual(neighbours.map(ring => ring.length), [6, 6]);
  for (const ring of neighbours) {
    assert.ok(ring.every(edge => connected.every(bond => !cross(edge, bond))));
    for (const [a, b] of ring) near(Math.hypot(a[0] - b[0], a[1] - b[1]), 14.3984, 0.001);
  }
  const identity = "C1CCC(OC2CCC(OC3CCCOC3)CC2)OC1.C1CCCCC1.C1CCCCC1";
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  for (const file of files) {
    await fileMenu.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await fileMenu.click();
    await tools.locator("input[type=file]").setInputFiles({ ...file, mimeType: "application/octet-stream" });
    await countBonds(34);
    assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  }
});

test("assemble Kanamycin A from chair templates and share two glycosidic oxygens", async t => {
  const { page, canvas, tools, tool, click, countBonds } = await drawing(t);
  const library = page.getByRole("dialog", { name: "Drawing templates" });
  const commands = page.getByRole("dialog", { name: "Drawing commands" });
  const status = page.getByRole("status");
  async function snapshot() {
    await tools.getByText("Tools", { exact: true }).click();
    await tool("Commands…");
    const result = JSON.parse(await commands.getByRole("textbox", { name: "Drawing snapshot" }).inputValue());
    await commands.getByRole("button", { name: "Close drawing commands" }).click();
    await commands.waitFor({ state: "detached" });
    return result;
  }
  for (const [query, name, x, y, bonds] of [
    ["2-deoxystreptamine", "2-Deoxystreptamine", 460, 340, 11],
    ["3-amino", "3-Amino-3-deoxy-α-D-glucopyranose", 225, 150, 23],
    ["6-amino", "6-Amino-6-deoxy-α-D-glucopyranose", 725, 150, 35],
  ]) {
    await canvas.press("Shift+t");
    await library.getByRole("searchbox").fill(query);
    await library.getByRole("button", { name, exact: true }).click();
    await library.waitFor({ state: "detached" });
    await click(x, y);
    await countBonds(bonds);
  }
  const placed = await snapshot();
  const ports = new Map();
  for (const id of [7, 9, 29, 53]) {
    const { pos, elem } = placed.nodes.find(node => node.id === id);
    assert.equal(elem, "O");
    ports.set(id, await canvas.locator("[data-canvas-layer]").evaluate((layer, pos) => {
      const p = new DOMPoint(...pos).matrixTransform(layer.getScreenCTM());
      return [p.x, p.y];
    }, pos));
  }
  // Cover both a written OH pair and a written OH facing an inferred hydroxyl.
  for (const id of [7, 29, 53]) {
    await page.mouse.move(...ports.get(id));
    await canvas.press("t");
    const field = page.getByRole("textbox", { name: "Atom or label" });
    await field.fill("OH");
    await field.press("Enter");
    await field.waitFor({ state: "detached" });
  }
  await tool("Select");
  async function dragToJoin(from, to) {
    await page.mouse.dblclick(...ports.get(from));
    await page.mouse.move(...ports.get(from));
    await page.mouse.down();
    await page.mouse.move(...ports.get(to), { steps: 8 });
    await status.getByText("Release to join atoms", { exact: false }).waitFor();
  }
  const before = await snapshot();
  await dragToJoin(29, 7);
  await screenshot(page, "kanamycin-first-glycosidic-join.png");
  await canvas.press("Escape");
  await page.mouse.up();
  assert.deepEqual((await snapshot()).nodes, before.nodes);

  await dragToJoin(29, 7);
  await page.mouse.up();
  await status.getByText("Atoms joined", { exact: true }).waitFor();
  const firstJoin = await snapshot();
  assert.equal(firstJoin.nodes.length, 34);
  assert.equal(firstJoin.nodes.find(node => node.id === 7)["hydrogen-count"], 0);
  await dragToJoin(53, 9);
  await page.mouse.up();
  await status.getByText("Atoms joined", { exact: true }).waitFor();
  const assembled = await snapshot();
  assert.equal(assembled.nodes.length, 33);
  assert.equal(assembled.bonds.length, 35);
  assert.equal(assembled.bonds.filter(bond => /wedge|hash/.test(bond.display)).length, 15);
  assert.equal(assembled.bonds.filter(bond => bond.display === "bold").length, 3);
  for (const id of [7, 9]) {
    assert.deepEqual(assembled.nodes.find(node => node.id === id).pos, before.nodes.find(node => node.id === id).pos);
    assert.equal(assembled.bonds.filter(bond => bond.ends.includes(id)).length, 2);
  }
  await canvas.press("Control+z");
  const undone = await snapshot();
  assert.deepEqual(undone.nodes, firstJoin.nodes);
  assert.deepEqual(undone.bonds, firstJoin.bonds);
  await canvas.press("Control+Shift+z");
  assert.deepEqual((await snapshot()).nodes, assembled.nodes);
  await click(980, 570);
  await canvas.locator("[data-transform-frame]").waitFor({ state: "detached" });
  await screenshot(page, "kanamycin-assembled.png");

  const name = "browser-kanamycin";
  const fileMenu = tools.getByText("File", { exact: true });
  async function save(format) {
    await fileMenu.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tool(`Save ${format.toUpperCase()}`),
    ]);
    const filename = `${name}.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, filename));
    return { name: filename, buffer: await readFile(await download.path()), mimeType: "application/octet-stream" };
  }
  // ChEBI:17630, independently assigned stereochemistry for the neutral compound.
  const identity = "NC[C@H]1O[C@H](O[C@H]2[C@H](O)[C@@H](O[C@H]3O[C@H](CO)[C@@H](O)[C@H](N)[C@H]3O)[C@H](N)C[C@@H]2N)[C@H](O)[C@@H](O)[C@@H]1O";
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  const files = [];
  for (const format of ["cdx", "cdxml", "svg", "sdf"]) files.push(await save(format));
  for (const file of files) {
    await fileMenu.click();
    await tool("New drawing");
    await countBonds(0);
    await fileMenu.click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(35);
    assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  }
});

test("copy an editable ChemDraw route without the neighbouring drawing", async t => {
  const { page, canvas, tools, tool, click, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const status = page.getByRole("status");
  const copied = () => page.evaluate(() => navigator.clipboard.readText());
  const parse = text => new DOMParser().parseFromString(text, "application/xml");
  await page.context().grantPermissions(["clipboard-read", "clipboard-write"]);
  const source = await readFile(new URL("../fixtures/transfer/branched-cycle.cdxml", import.meta.url));
  await file.click();
  await tools.locator("input[type=file]").setInputFiles({ name: "branched-cycle.cdxml", buffer: source,
    mimeType: "application/xml" });
  await countBonds(33);
  const firstShaft = canvas.locator('path[fill="none"][stroke-width]').first();
  const arrow = await firstShaft.evaluate(path => {
    const point = path.getPointAtLength(path.getTotalLength() * 0.5).matrixTransform(path.getScreenCTM());
    return [point.x, point.y];
  });
  await tool("5-ring");
  await click(1140, 680);
  await countBonds(38);
  await canvas.press("Escape");
  await file.click();
  await tool("Copy for ChemDraw");
  await status.getByText(/^CDXML copied\./).waitFor();
  assert.equal(parse(await copied()).getElementsByTagName("b").length, 38);
  await page.mouse.move(...arrow);
  await canvas.press("Shift+Space");
  await status.getByText("Reaction route selected", { exact: true }).waitFor();
  // Option-C produces ç on a Mac. The physical key still invokes the shortcut.
  await canvas.dispatchEvent("keydown", { key: "ç", code: "KeyC", altKey: true, metaKey: true });
  await status.getByText(/^CDXML copied\./).waitFor();
  const payload = await copied();
  const xml = parse(payload);
  assert.equal(xml.getElementsByTagName("b").length, 33);
  const steps = [...xml.getElementsByTagName("step")];
  assert.equal(steps.length, 5);
  assert.equal(steps.filter(step => (step.getAttribute("ReactionStepAtomMap") ?? "").trim()).length, 1);
  const texts = [...xml.getElementsByTagName("s")].map(run => run.textContent);
  for (const condition of ["Ring reduction", "Side product", "Starting material"]) assert.ok(texts.includes(condition));
  await countBonds(38);
  assert.equal(await canvas.locator("[data-transform-frame]").count(), 1);
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await writeFile(resolve(folder, "copied-for-chemdraw.cdxml"), payload);

  await file.click();
  await tool("New drawing");
  await countBonds(0);
  await canvas.press("Control+Alt+c");
  await status.getByText(/Draw or select artwork first/).waitFor();
  assert.equal(await copied(), payload);
  await canvas.evaluate((element, xml) => {
    const data = new DataTransfer();
    data.setData("text/plain", xml);
    element.dispatchEvent(new ClipboardEvent("paste", { clipboardData: data, bubbles: true, cancelable: true }));
  }, payload);
  await countBonds(33);
  await canvas.getByText("Ring reduction", { exact: true }).waitFor();
  await canvas.press("ControlOrMeta+Shift+k");
  const snapshot = JSON.parse(await page.getByRole("textbox", { name: "Drawing snapshot" }).inputValue());
  assert.equal(snapshot.schemes[0].steps.length, 5);
  assert.equal(snapshot.schemes[0].steps.flatMap(step => step["atom-map"]).length, 1);
});

test("copy and edit ChemDraw stereocentres stored without drawn wedges", async t => {
  const { page, canvas, tools, tool, click, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const status = page.getByRole("status");
  const source = await readFile(new URL("../fixtures/transfer/ordered-stereocentres.cdxml", import.meta.url));
  const identity = "F[C@@](Cl)(Br)I.F[C@H](Cl)Br";
  const markedBonds = canvas.locator("[data-bond] polygon");
  const atomMenu = page.getByRole("menu", { name: "Atom options" });
  await page.context().grantPermissions(["clipboard-read", "clipboard-write"]);
  async function open(name, buffer) {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles({ name, buffer, mimeType: "application/octet-stream" });
    await countBonds(7);
  }
  async function copySMILES(expected) {
    await file.click();
    await tool("Copy SMILES");
    await page.waitForFunction(expected => navigator.clipboard.readText().then(text => text.trim() === expected), expected);
  }
  async function save(format) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tool(`Save ${format.toUpperCase()}`),
    ]);
    const name = `ordered-stereocentres.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, buffer: await readFile(await download.path()) };
  }
  await open("ordered-stereocentres.cdxml", source);
  assert.equal(await markedBonds.count(), 0);
  await copySMILES(identity);
  await file.click();
  await tool("Copy for ChemDraw");
  await status.getByText(/^CDXML copied\./).waitFor();
  const copiedXML = await page.evaluate(() => navigator.clipboard.readText());
  const copied = new DOMParser().parseFromString(copiedXML, "application/xml");
  assert.equal([...copied.getElementsByTagName("b")].filter(bond =>
    /^(?:Wedge|WedgedHash)(?:Begin|End)$/.test(bond.getAttribute("Display") ?? "")).length, 3);
  assert.equal(await markedBonds.count(), 0);
  await copySMILES(identity);
  await screenshot(page, "ordered-stereocentres-open.png");
  const saved = [];
  for (const format of ["cdx", "cdxml", "sdf"]) saved.push(await save(format));

  const centre = await canvas.locator("[data-canvas-layer]").evaluate(layer => {
    const p = new DOMPoint(65, 75).matrixTransform(layer.getScreenCTM());
    return [p.x, p.y];
  });
  await page.mouse.click(...centre, { button: "right" });
  await atomMenu.getByRole("menuitem", { name: "Invert stereocentre", exact: true }).click();
  await status.getByText("Stereocentre inverted", { exact: true }).waitFor();
  await click(930, 560);
  await copySMILES("F[C@@](Cl)(Br)I.F[C@@H](Cl)Br");
  await canvas.press("Control+z");
  await markedBonds.first().waitFor({ state: "detached" });
  await copySMILES(identity);

  await page.mouse.click(...centre, { button: "right" });
  await atomMenu.getByRole("menuitem", { name: "Mark stereochemistry unknown", exact: true }).click();
  await status.getByText("Stereochemistry marked unknown", { exact: true }).waitFor();
  await click(930, 560);
  await copySMILES("FC(Cl)Br.F[C@@](Cl)(Br)I");
  await canvas.press("Control+z");
  await copySMILES(identity);

  await file.click();
  await tool("Copy vector artwork");
  await status.getByText(/SVG (artwork|link) copied/).waitFor();
  await file.click();
  await tool("New drawing");
  await countBonds(0);
  const clipboardSVG = await page.evaluate(() => navigator.clipboard.readText());
  assert.match(clipboardSVG, /^data:image\/svg\+xml;base64,/);
  await canvas.evaluate((element, text) => {
    const clipboardData = new DataTransfer();
    clipboardData.setData("text/plain", text);
    element.dispatchEvent(new ClipboardEvent("paste", { clipboardData, bubbles: true, cancelable: true }));
  }, clipboardSVG);
  await countBonds(7);
  assert.equal(await markedBonds.count(), 0);
  await click(1040, 580);
  await copySMILES(identity);

  for (const { name, buffer } of saved) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await open(name, buffer);
    await copySMILES(identity);
    if (!name.endsWith(".sdf")) assert.equal(await markedBonds.count(), 0);
  }
});

test("optionally draw stored stereobonds for ChemDraw in an export copy", async t => {
  const { page, canvas, tools, tool, click, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const option = tools.getByRole("checkbox", { name: "Add stereobonds for ChemDraw", exact: true });
  const source = await readFile(new URL("../fixtures/transfer/ordered-stereocentres.cdxml", import.meta.url));
  async function open(name, buffer) {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles({ name, buffer, mimeType: "application/octet-stream" });
    await countBonds(7);
  }
  async function download(label, name) {
    const [download] = await Promise.all([page.waitForEvent("download"), tool(label)]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && name) await download.saveAs(resolve(folder, name));
    return await readFile(await download.path());
  }
  const xml = buffer => new DOMParser().parseFromString(buffer.toString(), "application/xml");
  const marked = document => Array.from(document.getElementsByTagName("b"))
    .filter(bond => /Wedge|WedgedHash/.test(bond.getAttribute("Display") ?? ""));
  const showFormat = async format => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
  };

  await open("ordered-stereocentres.cdxml", source);
  const original = await lineGeometry(canvas);
  await showFormat("cdxml");
  assert.equal(await option.isChecked(), false);
  const plain = xml(await download("Save CDXML"));
  assert.equal(marked(plain).length, 0);

  await showFormat("cdxml");
  await option.click();
  await tools.locator('input[type="checkbox"]:checked').waitFor();
  await screenshot(page, "chemdraw-stereobonds-option.png");
  const cdxml = await download("Save CDXML", "ordered-chemdraw.cdxml");
  const prepared = xml(cdxml);
  assert.equal(marked(prepared).length, 3);
  const fourLigands = marked(prepared).filter(bond => {
    const end = bond.getAttribute("Display").endsWith("End") ? "E" : "B";
    return bond.getAttribute(end) === "9";
  });
  assert.deepEqual(fourLigands.map(bond => bond.getAttribute("Display").replace(/Begin|End/, "")).sort(),
    ["Wedge", "WedgedHash"]);
  const coordinates = document => Array.from(document.getElementsByTagName("n"), node => node.getAttribute("p"));
  assert.deepEqual(coordinates(prepared), coordinates(plain));
  await showFormat("cdx");
  assert.ok(await option.isChecked());
  const cdx = await download("Save CDX", "ordered-chemdraw.cdx");
  assert.deepEqual(await lineGeometry(canvas), original);
  assert.equal(await canvas.locator("[data-bond] polygon").count(), 0);

  const centre = await canvas.locator("[data-canvas-layer]").evaluate(layer => {
    const p = new DOMPoint(65, 75).matrixTransform(layer.getScreenCTM());
    return [p.x, p.y];
  });
  await page.mouse.dblclick(...centre);
  await showFormat("cdxml");
  const selected = xml(await download("Save selection as CDXML"));
  assert.equal(selected.getElementsByTagName("n").length, 4);
  assert.equal(marked(selected).length, 1);
  await click(950, 500);
  await showFormat("svg");
  await option.waitFor({ state: "detached" });
  assert.equal(xml(await download("Save SVG")).getElementsByTagName("polygon").length, 0);

  for (const [name, data] of [["prepared.cdx", cdx], ["prepared.cdxml", cdxml]]) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await open(name, data);
    assert.ok(await canvas.locator("[data-bond] polygon").count() >= 3);
    await showFormat("smiles");
    assert.equal((await download("Save SMILES")).toString().trim(), "F[C@@](Cl)(Br)I.F[C@H](Cl)Br");
  }
});

test("assemble the reference ouabain by sharing a template oxygen directly", async t => {
  const { page, canvas, tools, click, countBonds } = await drawing(t);
  await page.context().grantPermissions(["clipboard-read", "clipboard-write"]);
  const library = page.getByRole("dialog", { name: "Drawing templates" });
  const status = page.getByRole("status");
  const file = tools.getByText("File", { exact: true });
  const share = page.getByRole("button", { name: "Share atom", exact: true });
  const identity = "[H][C@@]12CC[C@]3(O)C[C@@H](O[C@@H]4O[C@@H](C)[C@H](O)[C@@H](O)[C@H]4O)C[C@@H](O)[C@]3(CO)[C@@]1([H])[C@H](O)C[C@]1(C)[C@@H](C3=CC(=O)OC3)CC[C@]21O";
  const pick = async (query, label) => {
    await canvas.press("Shift+t");
    await library.getByRole("searchbox").fill(query);
    await library.getByRole("button", { name: label, exact: true }).click();
    await library.waitFor({ state: "detached" });
  };
  const hydroxyl = () => canvas.locator("text").evaluateAll(labels => {
    const oxygen = labels.filter(label => /^(HO|OH)$/.test(label.textContent)).map(label => {
      const box = label.getExtentOfChar(label.textContent.indexOf("O"));
      const p = new DOMPoint(box.x + box.width / 2, box.y + box.height / 2).matrixTransform(label.getScreenCTM());
      return [p.x, p.y];
    });
    return oxygen.reduce((left, point) => point[0] < left[0] ? point : left);
  });

  const chooseSugar = () => pick("rhamnose", "α-L-Rhamnopyranose");
  const copySmiles = async () => {
    await file.click();
    await tools.getByRole("button", { name: "Copy SMILES", exact: true }).click();
    await page.waitForFunction(expected => navigator.clipboard.readText().then(s => s.trim() === expected), identity);
  };

  await pick("ouabagenin", "Ouabagenin");
  await click(600, 390);
  await countBonds(37);
  const at = await hydroxyl();
  const hover = () => page.mouse.move(...at);
  const host = await canvas.locator("[data-bond]").evaluateAll(bonds => bonds.map(b => b.outerHTML));
  await chooseSugar();
  await share.waitFor();
  assert.equal(await share.getAttribute("aria-pressed"), "true");
  await hover();
  await status.getByText("share the atom · Replaces 1 hydrogen", { exact: false }).waitFor();
  await countBonds(48);
  await screenshot(page, "share-rhamnose-preview.png");
  await share.click();
  await hover();
  await status.getByText("Click or press Enter to attach", { exact: false }).waitFor();
  await countBonds(49);
  await canvas.press("Escape");
  await countBonds(37);
  assert.deepEqual(await canvas.locator("[data-bond]").evaluateAll(bonds => bonds.map(b => b.outerHTML)), host);

  await chooseSugar();
  await page.mouse.click(...at);
  await status.getByText("Joined α-L-Rhamnopyranose", { exact: true }).waitFor();
  await countBonds(48);
  await canvas.press("Control+z");
  await countBonds(37);
  await canvas.press("Control+Shift+z");
  await countBonds(48);
  await click(995, 620);
  await copySmiles();
  await screenshot(page, "ouabain-assembly.png");

  const downloads = [];
  for (const format of ["cdxml", "cdx", "svg", "sdf"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tools.getByRole("button", {
      name: `Save ${format.toUpperCase()}`, exact: true,
    }).click()]);
    const name = `ouabain-assembly.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    downloads.push({ name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) });
  }
  const doc = new DOMParser().parseFromString(downloads[0].buffer.toString(), "application/xml");
  const nodes = doc.getElementsByTagName("n");
  assert.equal(nodes.length, 43);
  const wedgeBonds = Array.from(doc.getElementsByTagName("b")).filter(b => /Wedge/i.test(b.getAttribute("Display")));
  assert.equal(wedgeBonds.length, 15);
  for (const payload of downloads) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(payload);
    await countBonds(48);
    await copySmiles();
  }
});

test("link three imported rings through two oxygen atoms", async t => {
  const { page, canvas, tools, point, drag, click, countBonds } = await drawing(t);
  await page.context().grantPermissions(["clipboard-read", "clipboard-write"]);
  const status = page.getByRole("status");
  const preview = canvas.locator("[data-bridge-preview]");
  const bridgeOptions = page.getByRole("group", { name: "Bridge options" });
  const file = tools.getByText("File", { exact: true });
  const oxygenCount = count => page.waitForFunction(n =>
    [...document.querySelectorAll("svg.canvas text")].filter(text => text.textContent === "O").length === n, count);
  const checkSmiles = async () => {
    await file.click();
    await tools.getByRole("button", { name: "Copy SMILES", exact: true }).click();
    await page.waitForFunction(() => navigator.clipboard.readText()
      .then(value => value.trim() === "c1ccc(Oc2cccc(Oc3ccccc3)c2)cc1"));
  };

  await tools.getByLabel("Ring options", { exact: true }).click();
  await tools.getByRole("switch", { name: "Alternating double bonds" }).click();
  await tools.getByRole("button", { name: "6-membered ring" }).click();
  for (const x of [313, 438, 563]) await drag([x, 278], [x + 40, 255]);
  await countBonds(18);
  const rx = 36 * Math.cos(Math.PI / 6);
  const sites = await Promise.all([313 + rx, 438 - rx, 438 + rx, 563 - rx].map(x => point([x, 260])));
  const layer = canvas.locator("[data-canvas-layer]");
  const transformSites = (sites, toModel) => layer.evaluate((layer, { sites, toModel }) => {
    const viewport = layer.getScreenCTM();
    const transform = toModel ? viewport.inverse() : viewport;
    return sites.map(([x, y]) => {
      const position = new DOMPoint(x, y).matrixTransform(transform);
      return [position.x, position.y];
    });
  }, { sites, toModel });
  const anchors = await transformSites(sites, true);
  const source = await saveChainFixture(page, tools, "separate-aryl-rings", "cdx");
  await file.click();
  await tools.locator("input[type=file]").setInputFiles(source);
  await status.getByText("Opened separate-aryl-rings.cdx", { exact: false }).waitFor();
  await countBonds(18);
  const unchanged = await canvas.locator("[data-bond]").evaluateAll(bonds => bonds.map(bond => bond.outerHTML));
  const [left, centreLeft, centreRight, right] = await transformSites(anchors, false);

  await page.getByRole("button", { name: "Build bridge", exact: true }).click();
  await page.mouse.move(...left);
  await page.mouse.down();
  await page.mouse.move(...centreLeft, { steps: 4 });
  await preview.waitFor();
  await countBonds(20);
  await oxygenCount(0);
  await page.keyboard.press("o");
  await oxygenCount(1);
  await status.getByText("Release to place the link", { exact: true }).waitFor();
  await screenshot(page, "aryl-ether-link-preview.png");
  await page.keyboard.press("Escape");
  await page.mouse.up();
  await preview.waitFor({ state: "detached" });
  await countBonds(18);
  await oxygenCount(0);

  async function startLink() {
    await page.mouse.move(...await point([800, 500]));
    await canvas.press("Shift+b");
    await bridgeOptions.waitFor();
    assert.equal(await bridgeOptions.getByLabel("Bridge element").inputValue(), "O");
  }
  await startLink();
  await page.mouse.move(...left);
  await page.mouse.down();
  await page.mouse.move(...centreLeft, { steps: 4 });
  await preview.waitFor();
  await page.mouse.up();
  await status.getByText("Structures linked", { exact: true }).waitFor();
  await countBonds(20);
  await oxygenCount(1);

  await startLink();
  await page.mouse.click(...centreRight);
  await page.mouse.move(...right);
  await preview.waitFor();
  await page.mouse.click(...right);
  const place = bridgeOptions.getByRole("button", { name: "Place bridge" });
  assert.ok(await place.isEnabled());
  const proposed = await preview.innerHTML();
  await bridgeOptions.getByRole("button", { name: "Flip bridge" }).click();
  await page.waitForFunction(html => document.querySelector("[data-bridge-preview]")?.innerHTML !== html, proposed);
  await bridgeOptions.getByRole("button", { name: "Flip bridge" }).click();
  await page.waitForFunction(html => document.querySelector("[data-bridge-preview]")?.innerHTML === html, proposed);
  await place.click();
  await preview.waitFor({ state: "detached" });
  await countBonds(22);
  await oxygenCount(2);

  await canvas.press("Control+z");
  await countBonds(20);
  await oxygenCount(1);
  const afterUndo = await saveChainFixture(page, tools, "aryl-ether-after-undo", "cdxml");
  const undoXML = new DOMParser().parseFromString(afterUndo.buffer.toString(), "application/xml");
  assert.equal(undoXML.getElementsByTagName("fragment").length, 2);
  await canvas.press("Control+Shift+z");
  await countBonds(22);
  await click(800, 500);
  assert.deepEqual(await canvas.locator("[data-bond]").evaluateAll(bonds => bonds.slice(0, 18)
    .map(bond => bond.outerHTML)), unchanged);
  await checkSmiles();
  await screenshot(page, "aryl-ether-links.png");

  const downloads = [];
  for (const format of ["cdxml", "cdx", "svg"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `aryl-ether-links.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    downloads.push({ name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) });
  }
  const xml = new DOMParser().parseFromString(downloads[0].buffer.toString(), "application/xml");
  assert.equal(xml.getElementsByTagName("fragment").length, 1);
  assert.equal(xml.getElementsByTagName("n").length, 20);
  const ids = new Set(Array.from(xml.getElementsByTagName("n"), node => node.getAttribute("id")));
  for (const bond of Array.from(xml.getElementsByTagName("b"))) {
    assert.ok(ids.has(bond.getAttribute("B")) && ids.has(bond.getAttribute("E")));
  }
  const native = await Promise.all(["cdxml", "cdx"].map(async format => {
    const name = `aryl-ether-links-resaved.${format}`;
    const buffer = await readFile(new URL(`../fixtures/native/${name}`, import.meta.url));
    return { name, buffer, mimeType: "application/octet-stream" };
  }));
  const centeredAtoms = document => {
    const atoms = Array.from(document.getElementsByTagName("n"), node => ({
      element: node.getAttribute("Element") || "6",
      pos: node.getAttribute("p").split(" ").map(Number),
    }));
    const centre = [0, 1].map(axis => atoms.reduce((sum, atom) => sum + atom.pos[axis], 0) / atoms.length);
    return atoms.map(({ element, pos: [x, y] }) => ({ element, x: x - centre[0], y: y - centre[1] }));
  };
  const control = new DOMParser().parseFromString(native[0].buffer.toString(), "application/xml");
  const expected = centeredAtoms(control);
  assert.equal(expected.length, 20);
  for (const { element, x, y } of centeredAtoms(xml)) {
    const offsets = expected.filter(atom => atom.element === element)
      .map(atom => Math.hypot(x - atom.x, y - atom.y));
    near(Math.min(...offsets), 0, 0.006);
  }
  for (const payload of [...downloads, ...native]) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(payload);
    await countBonds(22);
    await oxygenCount(2);
    await checkSmiles();
  }
});

test("build, adjust, export and reopen a bridged alcohol with the pointer", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  assert.ok((await tools.boundingBox()).height <= 46);
  await tool("Ring");
  await click(365, 250);
  await countBonds(6);
  await page.getByRole("button", { name: "Build bridge", exact: true }).click();
  const bridge = page.getByRole("group", { name: "Bridge options" });
  const place = bridge.getByRole("button", { name: "Place bridge" });
  assert.ok(await place.isDisabled());
  await click(329, 250);
  await canvas.locator('[data-bridgehead="start"]').waitFor();
  await page.mouse.move(...await point([401, 250]));
  const ghost = canvas.locator("[data-bridge-preview]");
  await ghost.waitFor();
  await countBonds(8);
  await click(401, 250);
  await place.and(bridge.locator("button:enabled")).waitFor();
  const original = await ghost.innerHTML();
  await bridge.getByRole("button", { name: "Flip bridge" }).click();
  await page.waitForFunction(original => {
    const preview = document.querySelector("[data-bridge-preview]");
    return preview && preview.innerHTML !== original;
  }, original);
  await bridge.getByLabel("New atoms").selectOption("2");
  await countBonds(9);
  await bridge.getByLabel("New atoms").selectOption("1");
  await countBonds(8);
  await bridge.getByLabel("Bridge element").selectOption("O");
  const oxygens = canvas.locator("text").filter({ hasText: "O" });
  await oxygens.first().waitFor();
  await screenshot(page, "bridged-alcohol-preview.png");
  await place.click();
  await ghost.waitFor({ state: "detached" });
  await countBonds(8);
  for (const [action, count] of [["Undo", 6], ["Redo", 8]]) {
    await tools.getByText("Edit", { exact: true }).click();
    await tools.getByRole("button", { name: action, exact: true }).click();
    await countBonds(count);
  }

  await tool("Wedge bond");
  await drag([383, 219], [401, 188]);
  await countBonds(9);
  await tool("Oxygen (O)");
  await click(401, 188);
  await oxygens.nth(1).waitFor();
  await tool("Select");
  await click(600, 250);
  const alcohol = await lineGeometry(canvas);
  await page.keyboard.down("Alt");
  await drag([347, 219], [338, 212]);
  await page.keyboard.up("Alt");
  const distorted = await lineGeometry(canvas);
  assert.notDeepEqual(distorted, alcohol);
  await tools.getByText("Tools", { exact: true }).click();
  await tool("Clean geometry…");
  const cleanup = page.getByRole("region", { name: "Geometry cleanup preview" });
  const apply = cleanup.getByRole("button", { name: "Apply cleanup", exact: true });
  await apply.and(cleanup.locator("button:enabled")).waitFor();
  const balanced = await lineGeometry(canvas);
  assert.notDeepEqual(balanced, distorted);
  const before = cleanup.getByRole("button", { name: "Before", exact: true });
  await before.click();
  await before.and(cleanup.locator('button[aria-pressed="true"]')).waitFor();
  assert.deepEqual(await lineGeometry(canvas), distorted);
  await cleanup.getByRole("button", { name: "After", exact: true }).click();
  await apply.click();
  await canvas.press("ControlOrMeta+z");
  await page.getByRole("status").getByText("Undone", { exact: true }).waitFor();
  assert.deepEqual(await lineGeometry(canvas), distorted);
  await canvas.press("ControlOrMeta+Shift+z");
  await page.getByRole("status").getByText("Redone", { exact: true }).waitFor();
  assert.deepEqual(await lineGeometry(canvas), balanced);
  await screenshot(page, "bridged-alcohol.png");

  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption("cdxml");
  const [download] = await Promise.all([
    page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save CDXML" }).click(),
  ]);
  const file = await readFile(await download.path());
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await download.saveAs(resolve(folder, "bridged-alcohol-cleaned.cdxml"));
  const xml = new DOMParser().parseFromString(file.toString(), "application/xml");
  const fragments = xml.getElementsByTagName("fragment");
  assert.equal(fragments.length, 1);
  const fragment = fragments.item(0);
  const atoms = Array.from(fragment.getElementsByTagName("n"));
  const bonds = Array.from(fragment.getElementsByTagName("b"));
  assert.equal(atoms.length, 8);
  assert.equal(bonds.length, 9);
  const oxygenIds = atoms.filter(atom => atom.getAttribute("Element") === "8").map(atom => atom.getAttribute("id"));
  assert.equal(oxygenIds.length, 2);
  const degree = id => bonds.filter(bond => ["B", "E"].some(end => bond.getAttribute(end) === id)).length;
  assert.deepEqual(oxygenIds.map(degree).sort(), [1, 2]);
  const wedges = bonds.filter(bond => /^Wedge/.test(bond.getAttribute("Display")));
  assert.equal(wedges.length, 1);
  assert.ok(oxygenIds.some(id => wedges[0].getAttribute("E") === id && degree(id) === 1));
  const position = new Map(atoms.map(atom => [atom.getAttribute("id"), atom.getAttribute("p").split(" ").map(Number)]));
  const ends = bond => ["B", "E"].map(key => bond.getAttribute(key));
  const bridgeAtom = oxygenIds.find(id => degree(id) === 2);
  const [left, right] = bonds.map(ends).filter(ids => ids.includes(bridgeAtom))
    .map(ids => position.get(ids.find(id => id !== bridgeAtom)));
  near(left[1], right[1], 0.001);
  const rim = bonds.map(ends).filter(ids => ids.every(id => !oxygenIds.includes(id)));
  assert.equal(rim.length, 6);
  for (const [a, b] of rim) near(Math.hypot(...position.get(a).map((value, i) => value - position.get(b)[i])), 14.3984375, 0.001);

  const native = await readFile(new URL("../fixtures/native/cleaned-bridged-alcohol.cdxml", import.meta.url));
  for (const [name, buffer] of [["bridged-alcohol.cdxml", file], ["native-cleaned-bridged-alcohol.cdxml", native]]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/xml", buffer });
    await countBonds(9);
    await oxygens.nth(1).waitFor();
  }
});

test("bridge two explicit NH labels and retain both nitrogen bridgeheads", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  await tool("Ring");
  await click(365, 250);
  await countBonds(6);
  const label = page.getByRole("textbox", { name: "Atom or label" });
  for (const x of [329, 401]) {
    await page.mouse.move(...await point([x, 250]));
    await canvas.press("t");
    await label.fill("NH");
    await label.press("Enter");
    await label.waitFor({ state: "detached" });
  }
  await tool("Select");
  const original = await lineGeometry(canvas);
  const amines = canvas.locator("text").filter({ hasText: /^(NH|HN)$/ });
  const nitrogens = canvas.locator("text").filter({ hasText: /^N$/ });
  await amines.nth(1).waitFor();
  const centres = await amines.evaluateAll(labels => labels.map(label => {
    const box = label.getBoundingClientRect();
    return [box.x + box.width / 2, box.y + box.height / 2];
  }).sort(([a], [b]) => a - b));

  await tool("Ring");
  await page.getByRole("button", { name: "Build bridge", exact: true }).click();
  await page.mouse.click(...centres[0]);
  await canvas.locator('[data-bridgehead="start"]').waitFor();
  await page.mouse.move(...centres[1]);
  const preview = canvas.locator("[data-bridge-preview]");
  await preview.waitFor();
  const status = page.getByRole("status");
  await status.getByText("Replaces 2 hydrogens", { exact: false }).waitFor();
  await countBonds(8);
  await nitrogens.nth(1).waitFor();
  await amines.first().waitFor({ state: "detached" });
  const highlightLines = await preview.locator("line").evaluateAll(lines => lines.map(line =>
    ["x1", "y1", "x2", "y2"].map(key => line[key].baseVal.value)));
  assert.deepEqual(highlightLines, (await lineGeometry(canvas)).slice(-2));
  assert.equal(await canvas.locator("[data-bridgehead] rect").count(), 2);
  await screenshot(page, "explicit-bridgeheads-preview.png");
  await page.mouse.click(...centres[1]);
  await canvas.locator('[data-bridgehead="end"]').waitFor();
  await page.getByRole("button", { name: "Place bridge", exact: true }).click();
  await preview.waitFor({ state: "detached" });
  await countBonds(8);

  await canvas.press("Control+z");
  await countBonds(6);
  await amines.nth(1).waitFor();
  assert.deepEqual(await lineGeometry(canvas), original);
  await canvas.press("Control+Shift+z");
  await countBonds(8);
  await nitrogens.nth(1).waitFor();
  await click(660, 350);
  await screenshot(page, "explicit-bridgeheads.png");

  const menu = tools.getByText("File", { exact: true });
  async function save(format) {
    await menu.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `explicit-bridgeheads.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, buffer: await readFile(await download.path()) };
  }
  const identity = "C1CN2CCN1C2";
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  for (const format of ["cdxml", "cdx"]) {
    const { name, buffer } = await save(format);
    if (format === "cdxml") {
      const xml = new DOMParser().parseFromString(buffer.toString(), "application/xml");
      const ns = Array.from(xml.getElementsByTagName("n")).filter(node => node.getAttribute("Element") === "7");
      assert.deepEqual(ns.map(node => node.getAttribute("NumHydrogens")), ["0", "0"]);
    }
    await menu.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await menu.click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(8);
    await nitrogens.nth(1).waitFor();
    assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  }
});

test("link aromatic rings or share a spiro atom from the same tool", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const ghost = canvas.locator("[data-ring-preview]");
  const link = canvas.locator("[data-ring-link-preview]");
  const mode = page.getByLabel("On an atom", { exact: true });

  await tool("Benzene");
  await click(300, 230);
  await countBonds(6);
  await page.mouse.move(...await point([336, 230]));
  await ghost.waitFor();
  await link.waitFor({ state: "attached" });
  near(await link.evaluate(line => line.x2.baseVal.value - line.x1.baseVal.value), 14.3984375);
  await page.getByText("Click to attach by a single bond", { exact: false }).waitFor();
  await screenshot(page, "ring-link-preview.png");
  await click(336, 230);
  await countBonds(13);

  await tool("Ring");
  await click(300, 355);
  await countBonds(19);
  await tool("5-ring");
  await mode.selectOption("link");
  await page.mouse.move(...await point([336, 355]));
  await link.waitFor({ state: "attached" });
  await mode.selectOption("share");
  await page.mouse.move(...await point([336, 355]));
  await ghost.waitFor();
  await link.waitFor({ state: "detached" });
  await page.getByText("Click to share this atom", { exact: false }).waitFor();
  await click(336, 355);
  await countBonds(24);

  await tool("Select");
  await click(700, 320);
  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption("smiles");
  const [download] = await Promise.all([
    page.waitForEvent("download", { timeout: 10000 }),
    tools.getByRole("button", { name: "Save SMILES" }).click(),
  ]);
  const smiles = (await readFile(await download.path(), "utf8")).trim();
  assert.deepEqual(smiles.split(".").sort(), ["C1CCC2(CC1)CCCC2", "c1ccc(-c2ccccc2)cc1"]);
  await page.reload();
  await countBonds(24);
  await screenshot(page, "linked-and-spiro-rings.png");

  await tools.getByText("Tools", { exact: true }).click();
  await tools.getByRole("button", { name: "Commands…" }).click();
  const panel = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = JSON.parse(await panel.getByRole("textbox", { name: "Drawing snapshot" }).inputValue());
  await panel.getByRole("textbox", { name: "Command plan" }).fill(JSON.stringify({
    version: 1,
    base: snapshot.revision,
    commands: [{ op: "ring", "attach-to": snapshot.nodes[0].id, alternating: true }],
  }));
  await panel.getByRole("button", { name: "Preview commands" }).click();
  await panel.getByRole("img", { name: "After commands" }).waitFor();
  await countBonds(24);
  await panel.getByRole("button", { name: "Apply commands" }).click();
  await countBonds(31);
  await panel.getByRole("button", { name: "Close drawing commands" }).click();
  await tools.getByText("Edit", { exact: true }).click();
  await tools.getByRole("button", { name: "Undo", exact: true }).click();
  await countBonds(24);
});

test("click a crowded junction to place a ring at the first clear angle", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const junction = [336, 230];
  const blocked = canvas.locator('[data-ring-preview="blocked"]');
  const outline = canvas.locator("polygon[data-ring-preview]");
  const hoverJunction = async () => page.mouse.move(...await point(junction));

  await tool("Ring");
  await click(300, 230);
  await countBonds(6);
  await tool("Oxygen (O)");
  await click(366, 230);
  await tool("5-ring");
  await hoverJunction();
  await blocked.locator("[data-ring-enclosure]").waitFor();
  await page.getByRole("status").getByText(/Ring would enclose existing atoms/).waitFor();
  await canvas.press("Control+z");
  await blocked.waitFor({ state: "detached" });

  await tool("Bond");
  await drag([385, 180], [385, 216]);
  await countBonds(7);
  const before = await lineGeometry(canvas);
  await drag([385, 235], [385, 271]);
  await countBonds(8);
  await tool("5-ring");
  await hoverJunction();
  await blocked.waitFor();
  await blocked.locator("[data-ring-crossing]").first().waitFor({ state: "attached" });
  await screenshot(page, "crowded-spiro-blocked.png");
  await canvas.press("Control+z");
  await countBonds(7);
  await hoverJunction();
  await outline.waitFor();
  const vertices = await outline.evaluate(polygon => Array.from(polygon.points, point => [point.x, point.y]));
  const center = vertices.reduce(([x, y], [px, py]) => [x + px / 5, y + py / 5], [0, 0]);
  const [x, y] = vertices[0];
  near(Math.atan2(center[1] - y, center[0] - x) * 180 / Math.PI, 30, 0.001);
  await screenshot(page, "crowded-spiro-preview.png");

  await page.mouse.down();
  await page.mouse.move(...await point([372, 230]), { steps: 4 });
  await blocked.waitFor();
  await blocked.locator("[data-ring-crossing]").waitFor({ state: "attached" });
  await countBonds(7);
  await page.mouse.up();
  await countBonds(7);

  await hoverJunction();
  await outline.waitFor();
  await click(...junction);
  await countBonds(12);
  await blocked.waitFor({ state: "detached" });
  const after = await lineGeometry(canvas);
  assert.deepEqual(after.slice(0, 7), before);
  for (let i = 0; i < vertices.length; i++) {
    const from = vertices[i], to = vertices[(i + 1) % vertices.length];
    [...from, ...to].forEach((value, coordinate) => near(after[i + 7][coordinate], value, 0.002));
  }
  await canvas.press("Control+z");
  await countBonds(7);
  assert.deepEqual(await lineGeometry(canvas), before);
  await canvas.press("Control+Shift+z");
  await countBonds(12);
  assert.deepEqual(await lineGeometry(canvas), after);
  await tool("Select");
  await click(730, 445);
  await screenshot(page, "crowded-spiro-placed.png");

  const save = async format => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download", { timeout: 10000 }),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `crowded-spiro.${format}`));
    return readFile(await download.path());
  };
  for (const format of ["cdx", "cdxml"]) {
    const buffer = await save(format);
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name: `crowded-spiro.${format}`, mimeType: "application/octet-stream", buffer });
    await countBonds(12);
    assert.deepEqual((await save("smiles")).toString().trim().split(".").sort(), ["C1CCC2(CC1)CCCC2", "CC"]);
  }
});

test("keep one ring at an occupied outline and fuse on the clear side", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const status = page.getByRole("status");
  const occupied = status.getByText("A ring already occupies this position", { exact: true });
  const ghost = canvas.locator("[data-ring-preview]");
  await tool("Ring");
  await page.mouse.dblclick(...await point([420, 240]));
  await occupied.waitFor();
  assert.equal(await canvas.locator("[data-bond]").count(), 6);
  await ghost.waitFor({ state: "detached" });
  await screenshot(page, "occupied-ring-footprint.png");

  await click(421, 240);
  await occupied.waitFor();
  await countBonds(6);
  await page.mouse.move(...await point([580, 240]));
  await ghost.waitFor();
  await drag([420, 209], [420, 233]);
  await occupied.waitFor();
  await countBonds(6);
  await page.mouse.move(...await point([420, 209]));
  await canvas.press("Alt+6");
  await occupied.waitFor();
  await countBonds(6);

  await canvas.press("Control+z");
  await countBonds(0);
  await canvas.press("Control+Shift+z");
  await countBonds(6);
  await page.mouse.move(...await point([420, 209]));
  await page.mouse.down();
  await page.mouse.move(...await point([420, 233]));
  await occupied.waitFor();
  await page.mouse.move(...await point([420, 176]));
  await occupied.waitFor({ state: "hidden" });
  await countBonds(11);
  await page.mouse.up();
  await countBonds(11);
  await tool("Select");
  await click(720, 450);
  await canvas.locator("[data-transform-frame]").waitFor({ state: "detached" });
  await screenshot(page, "fused-after-occupied-ring.png");

  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `fused-after-occupied-ring.${format}`));
    return readFile(await download.path());
  }
  const verifyIdentity = async () =>
    assert.equal((await save("smiles")).toString().trim(), "C1CCC2CCCCC2C1");
  await verifyIdentity();
  for (const format of ["cdx", "cdxml"]) {
    const buffer = await save(format);
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({
      name: `fused-after-occupied-ring.${format}`, mimeType: "application/octet-stream", buffer,
    });
    await countBonds(11);
    await verifyIdentity();
  }
});

test("keep different ring sizes off the occupied side of a shared bond", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const status = page.getByRole("status");
  const blocked = canvas.locator('[data-ring-preview="blocked"]');
  const occupiedSide = blocked.locator("[data-ring-occupied-side]");
  await tool("Ring");
  await click(420, 240);
  await countBonds(6);
  const hexagon = await lineGeometry(canvas);
  const seam = await point([420, 209]);
  await page.mouse.move(...seam);
  await page.mouse.down();
  await page.mouse.move(...await point([420, 242]), { steps: 4 });
  await status.getByText("A ring already occupies this position", { exact: true }).waitFor();
  await page.keyboard.press("7");
  await status.getByText(/This side of the bond already bounds a ring/).waitFor();
  await occupiedSide.waitFor();
  await countBonds(6);
  await screenshot(page, "nested-ring-prevented.png");
  await page.mouse.up();
  await countBonds(6);
  assert.deepEqual(await lineGeometry(canvas), hexagon);

  await page.mouse.move(...seam);
  await page.mouse.down();
  await page.mouse.move(...await point([420, 242]), { steps: 4 });
  await occupiedSide.waitFor();
  await page.keyboard.down("Alt");
  await blocked.waitFor({ state: "detached" });
  await countBonds(12);
  await page.keyboard.up("Alt");
  await occupiedSide.waitFor();
  await page.mouse.move(...await point([420, 175]), { steps: 4 });
  await blocked.waitFor({ state: "detached" });
  await countBonds(12);
  await page.mouse.up();
  const fused = await lineGeometry(canvas);
  assert.deepEqual(fused.slice(0, 6), hexagon);
  await canvas.press("Control+z");
  await countBonds(6);
  await canvas.press("Control+Shift+z");
  await countBonds(12);
  assert.deepEqual(await lineGeometry(canvas), fused);
  await tool("Select");
  await click(740, 430);
  await screenshot(page, "ring-fusion-clear-side.png");

  const save = async format => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `ring-fusion-clear-side.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, buffer: await readFile(await download.path()) };
  };
  const formats = [await save("cdx"), await save("cdxml")];
  const aligned = lines => {
    const left = Math.min(...lines.flatMap(([x1, , x2]) => [x1, x2]));
    const top = Math.min(...lines.flatMap(([, y1, , y2]) => [y1, y2]));
    return lines.map(([x1, y1, x2, y2]) => [x1 - left, y1 - top, x2 - left, y2 - top]);
  };
  const expected = aligned(fused);
  const sameSegment = (a, b) => a.every((coordinate, i) => Math.abs(coordinate - b[i]) < 0.001);
  for (const { name, buffer } of formats) {
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await status.getByText(`Opened ${name}`, { exact: false }).waitFor();
    await countBonds(12);
    const reopened = aligned(await lineGeometry(canvas));
    for (const [x1, y1, x2, y2] of reopened) {
      assert.ok(expected.some(line => sameSegment(line, [x1, y1, x2, y2]) || sameSegment(line, [x2, y2, x1, y1])));
    }
    assert.equal((await save("smiles")).buffer.toString().trim(), "C1CCC2CCCCC2CC1");
  }
});

test("warn when a ring crosses existing bonds and recover in the same drag", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  const status = page.getByRole("status");
  const blocked = canvas.locator('[data-ring-preview="blocked"]');
  const crossed = canvas.locator("[data-ring-crossing]");
  await tool("Bond");
  await drag([400, 240], [436, 240]);
  await drag([418, 178], [418, 142]);
  await countBonds(2);
  const base = await lineGeometry(canvas);
  await tools.getByLabel("Ring options", { exact: true }).click();
  await tools.getByRole("button", { name: "7-membered ring", exact: true }).click();

  await page.mouse.move(...await point([418, 240]));
  const outline = canvas.locator("polygon[data-ring-preview]");
  await outline.waitFor();
  const ys = await outline.evaluate(polygon => Array.from(polygon.points, point => point.y));
  const seamY = base[0][1];
  assert.ok(ys.some(y => y > seamY) && ys.every(y => y >= seamY - 0.001));

  const startBlocked = async () => {
    await page.mouse.move(...await point([418, 240]));
    await page.mouse.down();
    await page.mouse.move(...await point([418, 216]), { steps: 5 });
  };
  await startBlocked();
  await countBonds(2);
  await blocked.waitFor();
  await crossed.first().waitFor({ state: "attached" });
  await status.getByText(/Ring would cross existing bonds/).waitFor();
  await screenshot(page, "ring-crossing-preview.png");
  await page.mouse.up();
  await countBonds(2);
  assert.deepEqual(await lineGeometry(canvas), base);

  await startBlocked();
  await blocked.waitFor();
  await page.keyboard.down("Alt");
  await blocked.waitFor({ state: "detached" });
  await countBonds(8);
  await page.keyboard.up("Alt");
  await blocked.waitFor();
  await countBonds(2);
  await page.mouse.move(...await point([418, 276]), { steps: 5 });
  await blocked.waitFor({ state: "detached" });
  await crossed.first().waitFor({ state: "detached" });
  await countBonds(8);
  await page.mouse.up();
  const fused = await lineGeometry(canvas);
  assert.deepEqual(fused.slice(0, 2), base);
  await canvas.press("Control+z");
  await countBonds(2);
  assert.deepEqual(await lineGeometry(canvas), base);
  await canvas.press("Control+Shift+z");
  await countBonds(8);
  assert.deepEqual(await lineGeometry(canvas), fused);
  await tool("Select");
  await click(780, 440);
  await screenshot(page, "ring-crossing-recovered.png");

  const save = async format => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `ring-crossing-recovered.${format}`));
    return readFile(await download.path());
  };
  for (const format of ["cdx", "cdxml"]) {
    const buffer = await save(format);
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({
      name: `ring-crossing-recovered.${format}`, mimeType: "application/octet-stream", buffer,
    });
    await countBonds(8);
    assert.equal((await save("smiles")).toString().trim(), "C1CCCCCC1.CC");
  }
});

test("preview and sprout a bond into the clear terminal direction", async t => {
  const { page, canvas, tools, tool, point, drag, countBonds } = await drawing(t);
  await tool("Bond");
  await drag([324, 270], [360, 270]);
  await countBonds(1);
  const oxygen = await lineEnd(canvas, 0, 2);
  await page.mouse.move(...oxygen);
  await canvas.press("o");
  await canvas.locator("text").filter({ hasText: /OH|HO/ }).waitFor();
  await tool("Bond");
  await page.mouse.click(...oxygen);
  await countBonds(2);
  const ordinary = (await lineGeometry(canvas))[1];
  const defaultSide = Math.sign(ordinary[3] - ordinary[1]);
  await canvas.press("ControlOrMeta+z");
  await countBonds(1);
  await tool("Bond");
  const blockerY = 270 + defaultSide * 12;
  await page.keyboard.down("Alt");
  await drag([220, blockerY], [540, blockerY]);
  await page.keyboard.up("Alt");
  await countBonds(2);
  const blocker = (await lineGeometry(canvas))[1];

  await page.mouse.click(...oxygen);
  await countBonds(3);
  const added = canvas.locator("[data-bond]").last();
  const inkCentreY = await added.evaluate(group => {
    const ink = group.getBBox();
    return ink.y + ink.height / 2;
  });
  assert.equal(Math.sign(inkCentreY - (await lineGeometry(canvas))[0][1]), -defaultSide,
    "The click should take the clear 120° continuation");
  const attached = (await lineGeometry(canvas))[2];
  assert.deepEqual((await lineGeometry(canvas))[1], blocker);
  await canvas.press("ControlOrMeta+z");
  await countBonds(2);

  await tool("Bond");
  await page.mouse.move(...oxygen);
  const ghost = canvas.locator("[data-bond-hover-preview] line");
  await ghost.waitFor();
  const proposed = await ghost.evaluate(line => ["x1", "y1", "x2", "y2"].map(key => line[key].baseVal.value));
  assert.deepEqual(proposed, attached);
  assert.equal(await canvas.locator("[data-bond]").count(), 2);
  await screenshot(page, "clear-bond-sprout-preview.png");
  await page.mouse.move(...await point([65, 60]));
  await ghost.waitFor({ state: "detached" });
  await page.mouse.move(...oxygen);
  await ghost.waitFor();
  await canvas.press("1");
  await countBonds(3);
  assert.deepEqual((await lineGeometry(canvas))[2], attached);

  const file = tools.getByText("File", { exact: true });
  async function save(format) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `clear-bond-sprout.${format}`;
    const directory = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (directory && format !== "smiles") await download.saveAs(resolve(directory, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  assert.equal((await save("smiles")).buffer.toString().trim(), "CC.COC");
  const native = { name: "native-clear-bond-sprout.cdxml", mimeType: "application/xml",
    buffer: await readFile(new URL("../fixtures/native/clear-bond-sprout.cdxml", import.meta.url)) };
  for (const [data, tolerance] of [[await save("cdxml"), 0.005], [await save("cdx"), 0.005], [native, 0.02]]) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(data);
    await countBonds(3);
    const lines = await lineGeometry(canvas);
    blocker.forEach((value, i) => near(lines[1][i], value, tolerance));
    attached.forEach((value, i) => near(lines[2][i], value, tolerance));
    assert.equal((await save("smiles")).buffer.toString().trim(), "CC.COC");
  }
});

test("resize a ring and change a bond brush during a drag without committing a second edit", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const keys = page.keyboard;
  const bonds = canvas.locator("[data-bond]");
  const status = page.getByRole("status");
  async function startDrag(from, to) {
    await page.mouse.move(...await point(from));
    await page.mouse.down();
    await page.mouse.move(...await point(to), { steps: 4 });
  }
  const fuse = () => startDrag([420, 209], [420, 177]);
  await tool("Ring");
  await click(420, 240);
  await countBonds(6);
  const base = await lineGeometry(canvas);

  await fuse();
  await countBonds(11);
  await keys.press("5");
  await countBonds(10);
  await status.getByText(/5-membered ring.*Release to place/).waitFor();
  await keys.press("Backspace");
  assert.equal(await bonds.count(), 10);
  await keys.press("Control+z");
  await countBonds(6);
  assert.deepEqual(await lineGeometry(canvas), base);
  await page.mouse.up();
  await keys.press("Control+z");
  await countBonds(0);
  await keys.press("Control+Shift+z");
  await countBonds(6);

  await fuse();
  await countBonds(10);
  await keys.press("7");
  await countBonds(12);
  await keys.press("5");
  await countBonds(10);
  await screenshot(page, "ring-live-size-preview.png");
  await page.mouse.up();
  const fused = await lineGeometry(canvas);
  assert.deepEqual(fused.slice(0, 6), base);

  await tool("Bond");
  await startDrag([438, 271], [438, 329]);
  await countBonds(11);
  const brushStroke = bonds.last();
  await keys.press("w");
  await brushStroke.locator("polygon").waitFor({ state: "attached" });
  await keys.press("2");
  await brushStroke.locator("line").nth(1).waitFor({ state: "attached" });
  await status.getByText(/Double bond.*Release to place/).waitFor();
  await page.mouse.up();
  assert.equal(await brushStroke.locator("line").count(), 2);
  const drawn = await lineGeometry(canvas);
  await keys.press("Control+z");
  await countBonds(10);
  assert.deepEqual(await lineGeometry(canvas), fused);
  await keys.press("Control+Shift+z");
  await countBonds(11);
  assert.deepEqual(await lineGeometry(canvas), drawn);
  await tool("Select");
  await click(770, 440);
  await screenshot(page, "ring-and-exocyclic-bond.png");

  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `ring-and-exocyclic-bond.${format}`));
    return readFile(await download.path());
  }
  const expected = "C=C1CCC2CCCC2C1";
  assert.equal((await save("smiles")).toString().trim(), expected);
  for (const format of ["cdx", "cdxml"]) {
    const buffer = await save(format);
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({
      name: `ring-and-exocyclic-bond.${format}`, mimeType: "application/octet-stream", buffer,
    });
    await countBonds(11);
    assert.equal(await bonds.last().locator("line").count(), 2);
    assert.equal((await save("smiles")).toString().trim(), expected);
  }
});

test("draw and edit a custom macrocycle from the ring drawer", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t, {
    viewport: { width: 360, height: 710 },
  });
  const options = tools.getByLabel("Ring options", { exact: true });
  const size = tools.getByRole("spinbutton", { name: "Ring size", exact: true });
  await options.click();
  await size.waitFor();
  const drawer = await tools.locator(".ring-picker").boundingBox();
  assert.ok(drawer.x >= 0 && drawer.x + drawer.width <= 360);
  await screenshot(page, "macrocycle-size-drawer.png");
  await size.fill("65");
  assert.equal(await size.evaluate(input => input.validity.rangeOverflow), true);
  await size.press("Enter");
  assert.ok(await size.isVisible());
  await countBonds(0);
  await size.fill("17");
  await size.press("Enter");
  await size.waitFor({ state: "hidden" });
  assert.ok(await canvas.evaluate(svg => document.activeElement === svg));

  const centre = [180, 290], direction = [226, 315];
  const waitForPreview = n => page.waitForFunction(n =>
    document.querySelector("svg.canvas polygon[data-ring-preview]")?.points.length === n, n);
  await page.mouse.move(...await point(centre));
  await waitForPreview(17);
  const startDrag = async () => {
    await page.mouse.move(...await point(centre));
    await page.mouse.down();
    await page.mouse.move(...await point(direction), { steps: 5 });
  };
  await startDrag();
  await canvas.press("]");
  await countBonds(18);
  await canvas.press("[");
  await countBonds(17);
  await canvas.press("]");
  await countBonds(18);
  await canvas.press("Escape");
  await page.mouse.up();
  await countBonds(0);

  await options.click();
  assert.equal(await size.inputValue(), "18");
  await tools.getByRole("button", { name: "Use size", exact: true }).click();
  await startDrag();
  await countBonds(18);
  const vertices = await canvas.locator("[data-bond] line").evaluateAll(lines =>
    lines.map(line => {
      const p = new DOMPoint(line.x1.baseVal.value, line.y1.baseVal.value).matrixTransform(line.getScreenCTM());
      return [p.x, p.y];
    }));
  await screenshot(page, "macrocycle-preview.png");
  await page.mouse.up();
  await countBonds(18);
  const geometry = await lineGeometry(canvas);
  assert.equal(geometry.length, 18);
  const length = bondLength(geometry[0]);
  for (const edge of geometry) near(bondLength(edge), length, 0.00003);
  await canvas.press("Control+z");
  await countBonds(0);
  await canvas.press("Control+Shift+z");
  await countBonds(18);
  assert.deepEqual(await lineGeometry(canvas), geometry);

  await tool("Oxygen (O)");
  for (const [i, vertex] of vertices.entries()) {
    if (i % 3 === 0) await page.mouse.click(...vertex);
  }
  const oxygens = canvas.getByText("O", { exact: true });
  await oxygens.nth(5).waitFor();
  assert.equal(await oxygens.count(), 6);
  await fillColour(tools, "#E7EEE1");
  await click(...centre);
  const fill = canvas.locator('[data-ring-fill][fill="#E7EEE1" i]');
  await fill.waitFor();
  const file = tools.getByText("File", { exact: true });
  const save = format => saveChainFixture(page, tools, "custom-ring-crown", format);
  assert.equal((await save("smiles")).buffer.toString().trim(), "C1COCCOCCOCCOCCOCCO1");

  // Fuse opposite C–C edges so the oxygen spacing stays symmetric.
  const y = (await point(centre))[1];
  const end = vertices.map((vertex, index) =>
    [index, Math.abs((vertex[1] + vertices[(index + 1) % 18][1]) / 2 - y)])
    .filter(([index]) => index % 3 === 1).sort((a, b) => b[1] - a[1])[0][0];
  for (const [i, index] of [end, (end + 9) % 18].entries()) {
    const a = vertices[index], b = vertices[(index + 1) % 18];
    await tool("Benzene");
    await page.mouse.click((a[0] + b[0]) / 2, (a[1] + b[1]) / 2);
    await countBonds(18 + 5 * (i + 1));
  }
  await fill.waitFor();
  await tool("Select");
  await page.mouse.move(...await point([330, 450]));
  await screenshot(page, "crown-ether-drawn.png");

  const identity = "c1ccc2c(c1)OCCOCCOc1ccccc1OCCOCCO2";
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  for (const format of ["cdx", "cdxml", "svg"]) {
    const saved = await save(format);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(saved);
    await page.getByRole("status").getByText(`Opened ${saved.name}`, { exact: false }).waitFor();
    await countBonds(28);
    await fill.waitFor();
    assert.equal(await oxygens.count(), 6);
    assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  }
});

test("size picker uses its own bond pattern and previews new double strokes", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const buffer = await readFile(new URL("../fixtures/native/condition-linked-route.cdxml", import.meta.url));
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({ name: "condition-linked-route.cdxml",
    mimeType: "application/xml", buffer });
  await countBonds(21);
  const edge = () => canvas.locator('[data-bond="11"] line').first().evaluate(line => {
    const p = new DOMPoint((line.x1.baseVal.value + line.x2.baseVal.value) / 2,
      (line.y1.baseVal.value + line.y2.baseVal.value) / 2).matrixTransform(line.getScreenCTM());
    return [p.x, p.y];
  });
  const ghost = canvas.locator("[data-ring-preview]");
  const doubles = canvas.locator("[data-ring-double-preview]");
  const openPicker = () => tools.getByRole("button", { name: "Ring", exact: true }).press("ArrowDown");
  const alternating = tools.getByRole("switch", { name: "Alternating double bonds", exact: true });
  const five = tools.getByRole("button", { name: "5-membered ring", exact: true });

  await tool("Benzene");
  await page.mouse.move(...await point([900, 490]));
  await doubles.nth(2).waitFor({ state: "attached" });
  await countBonds(21);
  await openPicker();
  assert.equal(await alternating.getAttribute("aria-checked"), "false");
  await five.click();
  await page.mouse.move(...await edge());
  await ghost.waitFor();
  await doubles.first().waitFor({ state: "detached" });
  await page.keyboard.down("Shift");
  await doubles.first().waitFor({ state: "attached" });
  await screenshot(page, "ring-picker-shift-preview.png");
  await page.keyboard.up("Shift");
  await doubles.first().waitFor({ state: "detached" });
  await page.mouse.click(...await edge());
  await countBonds(25);
  const seam = await canvas.locator('[data-bond="11"] line').evaluateAll(lines => lines.map(line => line.y1.baseVal.value));
  assert.equal(seam.length, 2);
  assert.ok(seam[1] > seam[0], "the fusion stroke stays inside benzene");
  await tool("Select");
  await click(1070, 690);
  await screenshot(page, "ring-picker-native-fusion.png");

  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `ring-picker-fusion.${format}`));
    return readFile(await download.path());
  }
  assert.equal((await save("smiles")).toString().trim(), "c1ccc2c(c1)CCC2>>Oc1ccccc1\nOc1ccccc1>>COc1ccccc1");
  await save("cdxml");
  await save("cdx");

  await canvas.press("Control+z");
  await countBonds(21);
  await openPicker();
  await alternating.click();
  await five.click();
  await tool("5-ring");
  await page.mouse.move(...await edge());
  await ghost.waitFor();
  await doubles.first().waitFor({ state: "detached" });
  await openPicker();
  assert.equal(await alternating.getAttribute("aria-checked"), "true");
  await five.click();
  await page.mouse.move(...await edge());
  await doubles.first().waitFor({ state: "attached" });
  assert.equal(await doubles.count(), 1);
  await canvas.press("Escape");
  await doubles.first().waitFor({ state: "detached" });
  await countBonds(21);
});

test("pick and edit the shared double bond of a zoomed-out fused ring", async t => {
  const { page, canvas, tools, tool, click, countBonds } = await drawing(t);
  await tool("Benzene");
  await click(340, 255);
  await tool("5-ring");
  await click(340, 224);
  await countBonds(10);
  await tool("Select");
  await canvas.press("Escape");
  const seam = canvas.locator('[data-bond="11"] line');
  const midpoint = index => seam.nth(index).evaluate(line => {
    const start = new DOMPoint(line.x1.baseVal.value, line.y1.baseVal.value).matrixTransform(line.getScreenCTM());
    const end = new DOMPoint(line.x2.baseVal.value, line.y2.baseVal.value).matrixTransform(line.getScreenCTM());
    return [(start.x + end.x) / 2, (start.y + end.y) / 2, Math.hypot(end.x - start.x, end.y - start.y)];
  });
  let [x, y] = await midpoint(0);
  await page.mouse.move(x, y);
  await page.mouse.wheel(0, 1400);
  await page.waitForFunction(() => document.querySelector('[data-canvas-layer]')?.getScreenCTM().a < 0.7);
  const [innerX, innerY] = await midpoint(1);
  const [, , scale] = await midpoint(0);
  assert.ok(scale < 10);
  await page.mouse.move(innerX, innerY);
  await canvas.locator('[data-bond-highlight="11"]').waitFor();
  await page.mouse.click(innerX, innerY, { button: "right" });
  const menu = page.getByRole("menu", { name: "Bond options", exact: true });
  await menu.getByRole("menuitem", { name: "Single", exact: true }).click();
  await seam.nth(1).waitFor({ state: "detached" });
  await countBonds(10);

  await canvas.press("Control+z");
  await seam.nth(1).waitFor({ state: "attached" });
  const axisY = await seam.first().evaluate(line => line.y1.baseVal.value);
  [x, y] = await midpoint(0);
  await page.mouse.move(x, y);
  await canvas.locator('[data-bond-highlight="11"]').waitFor();
  await canvas.press("c");
  const centre = () => seam.evaluateAll(lines => lines.map(line => line.y1.baseVal.value));
  const waitForCentred = () => page.waitForFunction(axis => {
    const [above, below] = document.querySelectorAll('[data-bond="11"] line');
    return above && below && Math.abs(above.y1.baseVal.value + below.y1.baseVal.value - 2 * axis) < 0.0001;
  }, axisY);
  await waitForCentred();
  const authored = await centre();
  assert.notEqual(authored[0], authored[1]);
  await countBonds(10);
  await canvas.press("Escape");
  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption("cdxml");
  const [download] = await Promise.all([
    page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save CDXML", exact: true }).click(),
  ]);
  const buffer = await readFile(await download.path());
  const saved = new DOMParser().parseFromString(buffer.toString(), "application/xml");
  const fused = Array.from(saved.getElementsByTagName("b")).find(bond => bond.getAttribute("id") === "11");
  assert.equal(fused.getAttribute("DoublePosition"), "Center");
  assert.equal(saved.getElementsByTagName("n").length, 9);
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await download.saveAs(resolve(folder, "zoomed-fusion.cdxml"));
  await tools.getByText("File", { exact: true }).click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({ name: "zoomed-fusion.cdxml", mimeType: "application/xml", buffer });
  await countBonds(10);
  await waitForCentred();
  (await centre()).forEach((stroke, index) => near(stroke, authored[index], 0.00002));
  await screenshot(page, "zoomed-fusion-reopened.png");
});

test("choose a hidden crossing bond and a caption from the same point", async t => {
  const { page, canvas, tools, tool, point, click, drag, countBonds } = await drawing(t);
  await page.context().grantPermissions(["clipboard-read", "clipboard-write"]);
  const file = tools.getByText("File", { exact: true });
  const popup = page.locator(".item-menu");
  const bondOptions = page.getByRole("menu", { name: "Bond options", exact: true });
  const targetPreview = canvas.locator("[data-menu-item]");
  const crossing = await point([390, 260]);
  const copySmiles = async expected => {
    await file.click();
    await tools.getByRole("button", { name: "Copy SMILES", exact: true }).click();
    await page.waitForFunction(value => navigator.clipboard.readText().then(text => text.trim() === value), expected);
  };

  await tool("Bond");
  await page.keyboard.down("Alt");
  await drag([350, 260], [430, 260]);
  await drag([390, 219], [390, 301]);
  await page.keyboard.up("Alt");
  await countBonds(2);
  await page.mouse.move(...await point([390, 301]));
  await canvas.press("o");
  await canvas.locator("text").filter({ hasText: /^(HO|OH)$/ }).waitFor();
  await tool("Select");

  await page.mouse.click(...await point([365, 260]), { button: "right" });
  await bondOptions.waitFor();
  assert.equal(await popup.getByRole("menuitemradio").count(), 0);
  await popup.getByRole("menuitem").first().press("Escape");
  await popup.waitFor({ state: "detached" });

  await page.mouse.move(...crossing);
  await canvas.press("Shift+F10");
  const front = popup.getByRole("menuitemradio", { name: "Single C–O bond", exact: true });
  const behind = popup.getByRole("menuitemradio", { name: "Single C–C bond", exact: true });
  await front.waitFor();
  assert.equal(await front.getAttribute("aria-checked"), "true");
  const frontId = await front.getAttribute("data-target-id");
  const behindId = await behind.getAttribute("data-target-id");
  await canvas.locator(`[data-menu-item="${frontId}"]`).waitFor({ state: "attached" });
  await page.keyboard.press("ArrowDown");
  assert.equal(await behind.evaluate(item => item === document.activeElement), true);
  await canvas.locator(`[data-menu-item="${behindId}"]`).waitFor({ state: "attached" });
  await page.keyboard.press("Escape");
  await popup.waitFor({ state: "detached" });
  await targetPreview.waitFor({ state: "detached" });
  await copySmiles("CC.CO");

  await page.mouse.click(...crossing, { button: "right" });
  await behind.hover();
  await canvas.locator(`[data-menu-item="${behindId}"]`).waitFor({ state: "attached" });
  await behind.click();
  await behind.and(popup.locator('[aria-checked="true"]')).waitFor();
  const inspectorVisible = await bondOptions.getByRole("menuitem", { name: "Edit bond…", exact: true }).evaluate(button =>
    button.getBoundingClientRect().bottom <= button.closest("[role=menu]").getBoundingClientRect().bottom);
  assert.ok(inspectorVisible);
  await screenshot(page, "crossing-bond-menu.png");
  await bondOptions.getByRole("menuitem", { name: "Double", exact: true }).click();
  await popup.waitFor({ state: "detached" });
  await click(840, 520);
  await copySmiles("C=C.CO");
  await canvas.press("Control+z");
  await copySmiles("CC.CO");
  await canvas.press("Control+Shift+z");
  await copySmiles("C=C.CO");

  await tool("Text");
  await click(385, 265);
  const place = page.getByRole("dialog", { name: "Place caption", exact: true });
  const entry = place.getByRole("textbox", { name: "Caption", exact: true });
  await entry.fill("Note");
  await entry.press("Control+Enter");
  await place.waitFor({ state: "detached" });
  await tool("Select");
  await page.mouse.click(...crossing, { button: "right" });
  const captionChoice = popup.getByRole("menuitemradio", { name: "Note", exact: true });
  await captionChoice.click();
  await page.getByRole("menu", { name: "Caption options" }).getByRole("menuitem", { name: "Edit caption…" }).click();
  const edit = page.getByRole("dialog", { name: "Edit caption", exact: true });
  const caption = edit.getByRole("textbox", { name: "Caption", exact: true });
  assert.equal(await caption.innerText(), "Note");
  await caption.fill("Edited");
  await caption.press("Control+Enter");
  await edit.waitFor({ state: "detached" });
  const artwork = canvas.locator("text").filter({ hasText: /^Edited$/ });
  await artwork.waitFor();
  await click(840, 520);

  const exports = [];
  for (const format of ["cdxml", "cdx", "svg"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `edited-crossing.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    exports.push({ name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) });
  }
  for (const payload of exports) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(payload);
    await countBonds(2);
    await artwork.waitFor();
    await copySmiles("C=C.CO");
  }
});

test("swap the visible bond at one crossing and preserve its other crossing", async t => {
  const { page, canvas, tools, tool, point, countBonds, drag } = await drawing(t);
  const popup = page.getByRole("menu", { name: "Bond options" });
  const body = page.getByRole("status");
  const file = tools.getByText("File", { exact: true });
  const c = await point([365, 280]), d = await point([450, 280]);
  await tool("Bond");
  await page.keyboard.down("Alt");
  await drag([310, 280], [495, 280]);
  await drag([365, 230], [365, 340]);
  await drag([450, 224], [450, 339]);
  await page.keyboard.up("Alt");
  await countBonds(3);
  await page.mouse.move(...await point([365, 340]));
  await canvas.press("o");
  await page.mouse.move(...await point([450, 339]));
  await canvas.press("n");
  await tool("Select");
  await page.mouse.move(...c);
  await canvas.press("Shift+F10");
  const idAt = async name => Number(await popup.getByRole("menuitemradio", {name, exact: true}).getAttribute("data-target-id"));
  const horizontal = await idAt("Single C–C bond");
  const oxygenBond = await idAt("Single C–O bond");
  await popup.getByRole("menuitem", {name: "Send bond behind", exact: true}).press("Enter");
  await popup.waitFor({state: "detached"});
  await body.getByText("Crossing order changed").waitFor();
  await page.mouse.click(...d, {button: "right"});
  const nitrogenBond = await idAt("Single C–N bond");
  await popup.getByRole("menuitem", {name: "Send bond behind", exact: true}).waitFor();
  await page.keyboard.press("Escape");

  const sites = await canvas.locator(`[data-bond="${horizontal}"]`).evaluate((group, points) => {
    const inverse = group.getScreenCTM().inverse();
    return points.map(([x, y]) => {
      const p = new DOMPoint(x, y).matrixTransform(inverse);
      return [p.x, p.y];
    });
  }, [c, d]);
  // Inspect the exported paths' actual painted ink in each crossing.
  const fronts = (first, second) => page.waitForFunction(({first, second, sites}) => {
    const paint = ([x, y], id) => {
      const group = document.querySelector(`svg.canvas [data-bond="${id}"]`);
      if (!group) return false;
      const local = new DOMPoint(x, y);
      return [...group.children].some(el => el.isPointInFill(local) || el.isPointInStroke(local));
    };
    return first.every(([id, visible]) => paint(sites[0], id) === visible)
      && second.every(([id, visible]) => paint(sites[1], id) === visible);
  }, {
    first: [[horizontal, first], [oxygenBond, !first]],
    second: [[horizontal, second], [nitrogenBond, !second]], sites,
  });
  await fronts(true, false);
  await canvas.press("ControlOrMeta+z");
  await fronts(false, false);
  await canvas.press("ControlOrMeta+Shift+z");
  await fronts(true, false);

  await canvas.press("Control+Shift+k");
  const panel = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = JSON.parse(await panel.getByLabel("Drawing snapshot").inputValue());
  assert.deepEqual(snapshot.crossings.map(({over, under}) => [over, under]).sort(),
    [[horizontal, oxygenBond], [nitrogenBond, horizontal]].sort());
  await panel.getByLabel("Command plan").fill(JSON.stringify({ version: 1, base: snapshot.revision,
    commands: [{ op: "crossing-order", over: horizontal, under: nitrogenBond }] }));
  await panel.getByRole("button", { name: "Preview commands" }).click();
  await panel.getByRole("img", { name: "After commands" }).waitFor();
  await panel.getByRole("button", { name: "Apply commands" }).click();
  await panel.getByRole("button", { name: "Close drawing commands", exact: true }).click();
  await fronts(true, true);
  await canvas.press("ControlOrMeta+z");
  await fronts(true, false);
  await screenshot(page, "crossing-order.png");
  const outputs = [];
  for (const format of ["cdxml", "cdx", "svg", "smiles"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const name = `crossing-order.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    const buffer = await readFile(await download.path());
    if (format === "smiles") assert.equal(buffer.toString().trim(), "CC.CN.CO");
    else {
      if (folder) await download.saveAs(resolve(folder, name));
      outputs.push({name, mimeType: "application/octet-stream", buffer});
    }
  }
  outputs.push({name: "native-crossing-order.cdxml", mimeType: "application/xml",
    buffer: await readFile(new URL("../fixtures/native/crossing-order.cdxml", import.meta.url))});
  for (const output of outputs) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(output);
    await countBonds(3);
    await fronts(true, false);
  }
});

test("reflect a fused ring and fishhook with their painted sides intact", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  await tool("Benzene");
  await click(340, 255);
  await tool("5-ring");
  await click(340, 224);
  await countBonds(10);
  await tool("Select");
  const seamLine = '[data-bond="11"] line';
  const seam = canvas.locator(seamLine);
  const midpoint = await seam.first().evaluate(line => {
    const point = new DOMPoint((line.x1.baseVal.value + line.x2.baseVal.value) / 2, line.y1.baseVal.value)
      .matrixTransform(line.getScreenCTM());
    return [point.x, point.y];
  });
  await page.mouse.move(...midpoint);
  await canvas.press("l");
  const signedGap = () => seam.evaluateAll(([primary, second]) => {
    const x = primary.x2.baseVal.value - primary.x1.baseVal.value;
    const y = primary.y2.baseVal.value - primary.y1.baseVal.value;
    return (x * (second.y1.baseVal.value - primary.y1.baseVal.value) -
            y * (second.x1.baseVal.value - primary.x1.baseVal.value)) / Math.hypot(x, y);
  });
  await arrowStyle(tools, "Fishhook arrow");
  await drag([398, 246], [548, 265]);
  await tool("Select");
  const barb = canvas.locator('path[stroke="none"][stroke-width="0.05"]');
  const barbSide = async () => {
    const [tip, , , wing, , , back] = pathPoints(await barb.getAttribute("d"));
    return Math.sign((tip[0] - back[0]) * (wing[1] - back[1]) - (tip[1] - back[1]) * (wing[0] - back[0]));
  };
  const gap = await signedGap(), side = await barbSide();
  assert.ok(Math.abs(gap) > 2 && side !== 0);
  const save = async (format, name) => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [file] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && name) await file.saveAs(resolve(folder, name));
    return readFile(await file.path());
  };
  const identity = (await save("smiles")).toString().trim();
  await save("cdxml", "fused-artwork-before-reflection.cdxml");
  await screenshot(page, "fused-artwork-before-reflection.png");
  const initialX = await seam.first().getAttribute("x1");
  const waitForOriginalPosition = initial => page.waitForFunction(({ seamLine, initialX, initial }) => {
    const x = document.querySelector(seamLine)?.getAttribute("x1");
    return x && (x === initialX) === initial;
  }, { seamLine, initialX, initial });
  await canvas.press("Control+a");
  await tools.getByText("Edit", { exact: true }).click();
  await tools.getByLabel("Arrange selection").selectOption("flip-x");
  await waitForOriginalPosition(false);
  near(await signedGap(), -gap);
  assert.equal(await barbSide(), -side);
  await canvas.press("Control+z");
  await waitForOriginalPosition(true);
  near(await signedGap(), gap);
  assert.equal(await barbSide(), side);
  await canvas.press("Control+Shift+z");
  await waitForOriginalPosition(false);
  near(await signedGap(), -gap);
  assert.equal(await barbSide(), -side);
  await click(700, 420);
  await screenshot(page, "fused-artwork-after-reflection.png");
  const files = [];
  for (const format of ["cdxml", "cdx"]) {
    const name = `fused-artwork-reflected.${format}`;
    files.push({ name, mimeType: "application/octet-stream", buffer: await save(format, name) });
  }
  const native = await readFile(new URL("../fixtures/native/reflected-fused-artwork.cdxml", import.meta.url));
  files.push({ name: "native-reflection.cdxml", mimeType: "application/xml", buffer: native });
  for (const file of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(10);
    near(await signedGap(), -gap, 0.003);
    assert.equal(await barbSide(), -side);
    const expected = file.buffer === native ? `${identity}>>` : identity;
    assert.equal((await save("smiles")).toString().trim(), expected);
  }
});

test("reflect both shafts of a linked asymmetric equilibrium arrow", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  const shafts = canvas.locator('path[fill="none"][stroke-width]:not([stroke="none"])');
  const painted = () => shafts.first().evaluate(path =>
    [...path.parentNode.querySelectorAll("path[d]")].map(part => part.getAttribute("d")));
  const points = paths => paths.flatMap(pathPoints);
  const sameArtwork = (before, after, reflect = false, tolerance = 1e-5) => {
    assert.equal(after.length, before.length);
    const expected = points(before).map(([x, y]) => [x, reflect ? -y : y]);
    const actual = points(after);
    assert.equal(actual.length, expected.length);
    const [dx, dy] = actual[0].map((value, axis) => value - expected[0][axis]);
    actual.forEach(([x, y], i) => {
      near(x, expected[i][0] + dx, tolerance);
      near(y, expected[i][1] + dy, tolerance);
    });
  };

  await tool("Benzene");
  await click(245, 276);
  await tool("Ring");
  await click(658, 276);
  await countBonds(12);
  await arrowStyle(tools, "Equilibrium arrows");
  await drag([245, 276], [658, 276]);
  await tool("Select");
  const selectShaft = async () => page.mouse.click(...await shafts.first().evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  }));
  await selectShaft();
  const balance = page.getByRole("combobox", { name: "Balance", exact: true });
  await balance.selectOption({ label: "Forward longer" });
  await page.waitForFunction(() => {
    const [a, b] = document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]:not([stroke="none"])');
    return a.getTotalLength() > 1.5 * b.getTotalLength();
  });
  const before = await painted();
  assert.equal(before.length, 4);
  const side = Math.sign(pathPoints(before[0])[0][1] - pathPoints(before[1])[0][1]);
  const flip = async expectedSide => {
    await canvas.press("ControlOrMeta+a");
    await tools.getByText("Edit", { exact: true }).click();
    await tools.getByLabel("Arrange selection").selectOption("flip-y");
    await waitForSide(expectedSide);
  };
  const waitForSide = expectedSide => page.waitForFunction(expectedSide => {
    const [forward, reverse] = document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]:not([stroke="none"])');
    return Math.sign(forward.getPointAtLength(0).y - reverse.getPointAtLength(0).y) === expectedSide;
  }, expectedSide);
  await flip(-side);
  const reflected = await painted();
  sameArtwork(before, reflected, true);
  await canvas.press("ControlOrMeta+z");
  await page.waitForFunction(d => document.querySelector('svg.canvas path[fill="none"][stroke-width]')?.getAttribute("d") === d, before[0]);
  assert.deepEqual(await painted(), before);
  await canvas.press("ControlOrMeta+Shift+z");
  await page.waitForFunction(d => document.querySelector('svg.canvas path[fill="none"][stroke-width]')?.getAttribute("d") === d, reflected[0]);
  await click(875, 430);
  await canvas.locator(".transform-grip").first().waitFor({ state: "detached" });
  await screenshot(page, "reflected-equilibrium.png");

  const file = tools.getByText("File", { exact: true });
  async function save(format) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const name = `reflected-equilibrium.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  const identity = "c1ccccc1>>C1CCCCC1";
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  const native = resolve(import.meta.dirname, "../fixtures/native/reflected-equilibrium.cdx");
  const copies = [await save("cdxml"), await save("cdx"), await save("svg"), native];
  for (const copy of copies) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(copy);
    await countBonds(12);
    await shafts.nth(1).waitFor({ state: "attached" });
    sameArtwork(reflected, await painted(), false, 0.03);
    await selectShaft();
    assert.equal(await balance.inputValue(), "3");
    assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  }
  await flip(side);
  sameArtwork(before, await painted(), false, 0.03);
  const normal = new DOMParser().parseFromString((await save("cdxml")).buffer.toString(), "application/xml");
  assert.equal(normal.getElementsByTagName("curve").length, 0);
  assert.equal(normal.getElementsByTagName("arrow").length, 1);
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);
});

test("warn before chemical export when a native ring circle has single bond orders", async t => {
  const { page, tools, countBonds } = await drawing(t);
  const warning = "Verify the intended chemistry before export.";
  const notification = page.getByRole("status").getByText(warning, { exact: false });
  const open = async (name, buffer) => {
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await notification.waitFor();
    await countBonds(6);
  };
  const save = async format => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    await notification.waitFor();
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `benzene-circle-review.${format}`));
    return readFile(await download.path());
  };
  const source = await readFile(new URL("../fixtures/native/benzene-circle-review.cdxml", import.meta.url));
  await open("benzene-circle-review.cdxml", source);
  await screenshot(page, "benzene-circle-review.png");
  assert.equal((await save("smiles")).toString().trim(), "C1CCCCC1");
  assert.match((await save("mol")).toString(), /V(?:2000|3000)/);
  for (const format of ["cdx", "cdxml"]) {
    const buffer = await save(format);
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await open(`benzene-circle-review.${format}`, buffer);
  }
});

test("review and restore both rings of a ChemDraw aromatic system", async t => {
  const { page, canvas, tools, tool, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const review = page.getByRole("button", { name: "Review aromatic bonds…", exact: true });
  const panel = page.getByRole("region", { name: "Review aromatic bonds preview" });
  const nativeInk = canvas.locator("path[data-shape]");
  const circles = canvas.locator("circle[data-delocalized], [data-delocalized] circle");
  const load = async payload => {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(payload);
    await countBonds(11);
  };
  const save = async format => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const name = `reviewed-naphthalene.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  };
  const raw = await readFile(new URL("../fixtures/native/aromatic-native-alternatives.cdxml", import.meta.url), "utf8");
  const xml = new DOMParser().parseFromString(raw, "application/xml");
  const pageNode = xml.getElementsByTagName("page")[0];
  for (const child of Array.from(pageNode.childNodes)) {
    if (child.nodeType !== 1 || child.getAttribute("id") !== "11165") pageNode.removeChild(child);
  }
  await load({ name: "native-naphthalene.cdxml", mimeType: "application/xml",
    buffer: Buffer.from(new XMLSerializer().serializeToString(xml)) });
  await review.waitFor();
  await nativeInk.nth(1).waitFor();
  const original = await nativeInk.evaluateAll(paths => paths.map(path => {
    const { x, y, width, height } = path.getBBox();
    return [x + width / 2, y + height / 2, width / 2];
  }).sort(([a], [b]) => a - b));
  await review.click();
  const apply = panel.getByRole("button", { name: "Restore aromatic bonds", exact: true });
  await circles.nth(1).waitFor();
  await panel.getByRole("button", { name: "Before", exact: true }).click();
  await nativeInk.nth(1).waitFor();
  await circles.first().waitFor({ state: "detached" });
  await panel.getByRole("button", { name: "After", exact: true }).click();
  await circles.nth(1).waitFor();
  await panel.getByRole("button", { name: "Bond lines", exact: true }).click();
  await circles.first().waitFor({ state: "detached" });
  assert.equal(await canvas.locator("[data-bond] line").count(), 16);
  await panel.getByRole("button", { name: "After", exact: true }).click();
  await circles.nth(1).waitFor();
  await screenshot(page, "naphthalene-review-preview.png");
  await panel.getByRole("button", { name: "Cancel", exact: true }).click();
  await nativeInk.nth(1).waitFor();
  await review.click();
  await circles.nth(1).waitFor();
  await apply.click();
  await review.waitFor({ state: "hidden" });
  const actual = await circles.evaluateAll(marks => marks.map(circle =>
    [circle.cx.baseVal.value, circle.cy.baseVal.value, circle.r.baseVal.value]).sort(([a], [b]) => a - b));
  for (let i = 0; i < original.length; i++) {
    for (let j = 0; j < 3; j++) near(actual[i][j], original[i][j], 0.02);
  }
  assert.equal((await save("smiles")).buffer.toString().trim(), "c1ccc2ccccc2c1");
  await canvas.press("ControlOrMeta+z");
  await review.waitFor();
  await nativeInk.nth(1).waitFor();
  await canvas.press("ControlOrMeta+Shift+z");
  await review.waitFor({ state: "hidden" });
  await circles.nth(1).waitFor();

  const nativeName = "reviewed-naphthalene.cdxml";
  const nativeSave = await readFile(new URL(`../fixtures/native/${nativeName}`, import.meta.url));
  const exports = [await save("cdx"), await save("cdxml"), await save("svg"),
    { name: nativeName, mimeType: "application/xml", buffer: nativeSave }];
  for (const payload of exports) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await load(payload);
    await circles.nth(1).waitFor();
    assert.equal(await review.count(), 0);
    assert.equal(await nativeInk.count(), 0);
    const reopened = await circles.evaluateAll(marks => marks.map(circle =>
      [circle.cx.baseVal.value, circle.cy.baseVal.value, circle.r.baseVal.value]).sort(([a], [b]) => a - b));
    for (let i = 0; i < actual.length; i++) {
      for (let j = 0; j < 3; j++) near(reopened[i][j], actual[i][j], 0.02);
    }
  }
});

test("switch aromatic depiction directly on one connected system", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const circles = canvas.locator("circle[data-delocalized], [data-delocalized] circle");
  const geometry = () => circles.evaluateAll(marks => marks.map(circle =>
    [circle.cx.baseVal.value, circle.cy.baseVal.value, circle.r.baseVal.value]).sort(([x], [xx]) => x - xx));
  const countCircles = n => page.waitForFunction(count =>
    document.querySelectorAll("svg.canvas circle[data-delocalized], svg.canvas [data-delocalized] circle").length === count, n);
  const switchRing = async position => {
    await page.mouse.click(...await point(position), { button: "right" });
    await page.getByRole("menu", { name: "Ring options" }).getByRole("menuitem", { name: "Switch aromatic depiction" }).click();
  };
  const save = async format => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tools.getByRole("button", {
      name: `Save ${format.toUpperCase()}`, exact: true,
    }).click()]);
    const name = `selective-aromatic.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  };

  await tool("Benzene");
  await click(300, 230);
  await countBonds(6);
  await click(336, 230);
  await countBonds(13);
  await click(720, 270);
  await countBonds(19);
  await click(747, 286);
  await countBonds(24);
  await tool("Ring");
  await click(950, 270);
  await countBonds(30);
  await tool("Select");
  await click(1100, 570);

  await switchRing([300, 230]);
  await countCircles(1);
  const left = await geometry();
  const ringX = circle => circle.evaluate(el => new DOMPoint(el.cx.baseVal.value, el.cy.baseVal.value)
    .matrixTransform(el.getScreenCTM()).x);
  near(await ringX(circles.first()), (await point([300, 230]))[0], 1);
  await canvas.press("ControlOrMeta+z");
  await countCircles(0);
  await canvas.press("ControlOrMeta+Shift+z");
  await countCircles(1);

  await page.mouse.move(...await point([408, 230]));
  await canvas.press("m");
  await countCircles(2);
  assert.deepEqual((await geometry())[0], left[0]);
  await canvas.press("m");
  await countCircles(1);
  assert.deepEqual(await geometry(), left);

  await page.mouse.move(...await point([720, 270]));
  await canvas.press("Shift+F10");
  await page.getByRole("menuitem", { name: "Switch aromatic depiction" }).press("Enter");
  await countCircles(3);
  const expected = await geometry();
  await page.mouse.move(...await point([950, 270]));
  await canvas.press("m");
  await page.getByRole("status").getByText("No aromatic ring at the pointer", { exact: true }).waitFor();
  assert.deepEqual(await geometry(), expected);
  await screenshot(page, "selective-aromatic.png");

  const identity = (await save("smiles")).buffer.toString().trim().split(".").sort();
  assert.deepEqual(identity, ["C1CCCCC1", "c1ccc(-c2ccccc2)cc1", "c1ccc2ccccc2c1"].sort());
  for (const file of [await save("cdxml"), await save("cdx")]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator('input[type="file"]').setInputFiles(file);
    await countBonds(30);
    await countCircles(3);
    (await geometry()).forEach((circle, i) => circle.forEach((value, j) => near(value, expected[i][j], 0.02)));
  }
});

async function saveChainFixture(page, tools, name, format) {
  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption(format);
  const button = tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true });
  const [download] = await Promise.all([page.waitForEvent("download"), button.click()]);
  const filename = `${name}.${format}`;
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await download.saveAs(resolve(folder, filename));
  return { name: filename, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
}

test("join a chain only at a deliberately targeted or closely snapped atom", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const target = canvas.locator("[data-connect-to]");
  const save = format => saveChainFixture(page, tools, "chain-to-ring", format);
  const file = tools.getByText("File", { exact: true });

  await tool("Ring");
  await click(321, 303);
  await countBonds(6);
  await canvas.press("j");
  await page.mouse.move(...await point([160, 310]));
  await page.mouse.down();
  await page.mouse.move(...await point([298, 310]), { steps: 6 });
  await countBonds(10);
  assert.equal(await target.count(), 0, "a projected end 7 px away should remain free");
  await page.mouse.up();
  assert.equal((await save("smiles")).buffer.toString().trim(), "C1CCCCC1.CCCCC");
  await canvas.press("ControlOrMeta+z");
  await countBonds(6);

  await page.mouse.move(...await point([160, 305]));
  await page.mouse.down();
  await page.mouse.move(...await point([298, 305]), { steps: 6 });
  await target.waitFor();
  await page.keyboard.down("Alt");
  await target.waitFor({ state: "detached" });
  await page.keyboard.up("Alt");
  await target.waitFor();
  await page.keyboard.down("Alt");
  await page.mouse.move(...await point([285, 303]));
  await target.waitFor();
  await page.mouse.up();
  await page.keyboard.up("Alt");
  await countBonds(10);
  await target.waitFor({ state: "detached" });
  const identity = "CCCCC1CCCCC1";
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  await canvas.press("ControlOrMeta+z");
  await countBonds(6);
  await canvas.press("ControlOrMeta+Shift+z");
  await countBonds(10);
  await tool("Select");
  await click(810, 420);
  await canvas.locator(".transform-grip").first().waitFor({ state: "detached" });
  await screenshot(page, "chain-to-ring.png");

  const exports = [await save("cdx"), await save("cdxml"), await save("svg")];
  for (const drawingFile of exports) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(drawingFile);
    await countBonds(10);
    assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  }
});

test("aim a fitted alkyl chain into the open angle at an oxygen", async t => {
  const { page, canvas, tools, tool, drag, click, point, countBonds } = await drawing(t);
  await tool("Bond");
  await drag([400, 315], [400, 351]);
  await countBonds(1);
  await tool("Oxygen (O)");
  await click(400, 315);
  await canvas.getByText(/^(OH|HO)$/).waitFor();
  await canvas.press("j");

  const terminal = await point([400, 315]);
  const approach = () => canvas.locator("[data-bond] line").last().evaluate((line, target) => {
    const ends = [1, 2].map(i => new DOMPoint(line[`x${i}`].baseVal.value, line[`y${i}`].baseVal.value)
      .matrixTransform(line.getScreenCTM()));
    return ends.sort((a, b) => Math.hypot(b.x - target[0], b.y - target[1])
      - Math.hypot(a.x - target[0], a.y - target[1]))[0].y - target[1];
  }, terminal);
  await page.mouse.move(...await point([275, 315]));
  await page.mouse.down();
  await page.mouse.move(...terminal, { steps: 8 });
  await countBonds(5);
  await canvas.locator("[data-connect-to]").waitFor();
  assert.ok(await approach() < -10, "the free alkyl chain should approach oxygen from above");
  await page.keyboard.down("Shift");
  await page.waitForFunction(() => {
    const line = [...document.querySelectorAll("svg.canvas [data-bond] line")].at(-1);
    return line.y1.baseVal.value > line.y2.baseVal.value;
  });
  assert.ok(await approach() > 10, "Shift should flip the zigzag while retaining the target");
  await page.keyboard.up("Shift");
  await page.mouse.up();
  await canvas.locator("[data-connect-to]").waitFor({ state: "detached" });
  assert.ok(await approach() < -10);
  await tool("Select");
  await click(810, 420);
  await canvas.locator(".transform-grip").first().waitFor({ state: "detached" });
  await screenshot(page, "chain-oxygen-approach.png");

  const save = format => saveChainFixture(page, tools, "chain-oxygen-approach", format);
  assert.equal((await save("smiles")).buffer.toString().trim(), "CCCCOC");
  await save("cdx");
  await save("svg");

  const file = tools.getByText("File", { exact: true });
  await file.click();
  await tool("New drawing");
  await countBonds(0);
  await file.click();
  await tools.locator("input[type=file]").setInputFiles(resolve(import.meta.dirname, "../fixtures/native/chain-oxygen-approach.cdx"));
  await countBonds(5);
  const [first, ...lines] = await lineGeometry(canvas);
  const last = lines.at(-1);
  near(Math.abs(first[2] - first[0]), 0);
  near(Math.abs(last[3] - last[1]) / bondLength(last), 0.5, 1e-5);
  assert.equal((await save("smiles")).buffer.toString().trim(), "CCCCOC");
});

test("press 9 to sprout a pair of bonds in one undo step", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  await tool("Bond");
  await drag([235, 220], [271, 220]);
  await countBonds(1);
  await drag([525, 258], [494, 240]);
  await drag([525, 258], [556, 240]);
  await countBonds(3);
  await drag([220, 360], [256, 360]);
  await drag([705, 220], [741, 220]);
  await countBonds(5);
  await tool("Oxygen (O)");
  await click(256, 360);
  await canvas.getByText(/^(OH|HO)$/).waitFor();
  await tool("Nitrogen (N)");
  await click(525, 401);
  await canvas.getByText(/NH3/).waitFor();
  await tool("Select");
  const before = await lineGeometry(canvas);
  async function branchAt(x, y) {
    await page.mouse.move(...await point([x, y]));
    await canvas.press("9");
  }
  const branchAngles = async start => (await lineGeometry(canvas)).slice(start, start + 2)
    .map(([x1, y1, x2, y2]) => Math.atan2(y1 - y2, x2 - x1) * 180 / Math.PI).sort((a, b) => a - b);
  await branchAt(271, 220);
  await countBonds(7);
  (await branchAngles(5)).forEach((angle, i) => near(angle, [-60, 60][i], 0.01));
  assert.deepEqual((await lineGeometry(canvas)).slice(0, 5), before);
  await canvas.press("ControlOrMeta+z");
  await countBonds(5);
  assert.deepEqual(await lineGeometry(canvas), before);
  await canvas.press("ControlOrMeta+Shift+z");
  await countBonds(7);
  await branchAt(525, 258);
  await countBonds(9);
  (await branchAngles(7)).forEach((angle, i) => near(angle, [-120, -60][i], 0.01));
  await branchAt(256, 360);
  await countBonds(11);
  await branchAt(525, 401);
  await countBonds(12);
  await branchAt(723, 220);
  await countBonds(17);
  await branchAt(850, 520);
  assert.equal(await canvas.locator("[data-bond]").count(), 17);

  const file = tools.getByText("File", { exact: true });
  async function save(format) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const name = `two-branch-shortcut.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  const expected = ["CC(C)C", "CC(C)(C)C", "C[O+](C)C", "CN", "C1CCCCC1"].sort();
  async function checkIdentity() {
    const result = (await save("smiles")).buffer.toString().trim().split(".").sort();
    assert.deepEqual(result, expected);
  }
  await checkIdentity();
  await screenshot(page, "two-branch-shortcut.png");
  const exports = [await save("svg"), await save("cdx"), await save("cdxml")];
  for (const drawingFile of exports) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(drawingFile);
    await countBonds(17);
    await checkIdentity();
  }
});

test("keep the chosen aromatic circles while editing a biphenyl substituent", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  const circles = canvas.locator("circle[data-delocalized]");
  const geometry = () => circles.evaluateAll(marks => marks.map(circle =>
    [circle.cx.baseVal.value, circle.cy.baseVal.value, circle.r.baseVal.value]).sort(([x], [xx]) => x - xx));
  const countCircles = n => page.waitForFunction(count =>
    document.querySelectorAll("svg.canvas circle[data-delocalized]").length === count, n);
  await tool("Benzene");
  await click(300, 230);
  await countBonds(6);
  await click(336, 230);
  await countBonds(13);
  await tool("Select");
  await page.mouse.move(...await point([950, 460]));
  await canvas.press("m");
  await countCircles(2);
  const expected = await geometry();

  await tool("Bond");
  await drag([264, 230], [228, 230]);
  await countBonds(14);
  assert.deepEqual(await geometry(), expected);
  await tool("Oxygen (O)");
  await click(228, 230);
  const oxygen = canvas.getByText(/^(OH|HO)$/);
  await oxygen.waitFor();
  assert.deepEqual(await geometry(), expected);
  await tool("Select");
  await click(830, 420);
  await page.mouse.move(...await point([228, 230]));
  await canvas.press("Delete");
  await countBonds(13);
  assert.deepEqual(await geometry(), expected);
  await canvas.press("ControlOrMeta+z");
  await countBonds(14);
  await oxygen.waitFor();
  assert.deepEqual(await geometry(), expected);

  // The first benzene edge is a double bond before the circle hides its inner stroke.
  await tool("Bond");
  await click(327, 246);
  await countCircles(1);
  assert.deepEqual(await geometry(), [expected[1]]);
  await canvas.press("ControlOrMeta+z");
  await countCircles(2);
  assert.deepEqual(await geometry(), expected);
  await tool("Select");
  await click(830, 420);
  await screenshot(page, "biphenyl-circle-substitution.png");

  const file = tools.getByText("File", { exact: true });
  async function save(format) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const name = `biphenyl-circle-substitution.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  const identity = "Oc1ccc(-c2ccccc2)cc1";
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  const nativeSave = resolve(import.meta.dirname, "../fixtures/native/biphenyl-circle-substitution.cdx");
  const savedDrawings = [await save("svg"), await save("cdx"), await save("cdxml"), nativeSave];
  for (const drawingFile of savedDrawings) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(drawingFile);
    await countBonds(14);
    await countCircles(2);
    (await geometry()).forEach((circle, i) => circle.forEach((value, j) => near(value, expected[i][j], 0.02)));
    assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  }
});

test("preserve the circle colour of pasted aromatic artwork and recolour it with its ring", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const circle = canvas.locator("circle[data-delocalized]");
  const strokes = canvas.locator("[data-bond] line");
  const colours = () => strokes.evaluateAll(lines => lines.map(line => line.getAttribute("stroke").toUpperCase()));
  const waitForColour = (colour, count) => page.waitForFunction(([colour, count]) =>
    [...document.querySelectorAll("svg.canvas [data-bond] line")]
      .filter(line => line.getAttribute("stroke")?.toUpperCase() === colour).length === count, [colour, count]);
  const geometry = () => circle.evaluate(mark => [Number(mark.getAttribute("r")), Number(mark.getAttribute("stroke-width"))]);
  const checkInk = async expected => {
    await canvas.locator(`circle[data-delocalized][stroke="${expected}" i]`).waitFor();
  };
  const midpoint = index => strokes.nth(index).evaluate(line => {
    const p = new DOMPoint((line.x1.baseVal.value + line.x2.baseVal.value) / 2,
      (line.y1.baseVal.value + line.y2.baseVal.value) / 2).matrixTransform(line.getScreenCTM());
    return [p.x, p.y];
  });
  const paint = async colour => (await openColours(tools, "Selection colour")).getByRole("button", { name: colour, exact: true }).click();
  const open = async input => {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(input);
    await page.getByRole("status").getByText(`Opened ${input.name}`, { exact: false }).waitFor();
  };

  await tool("Benzene");
  await click(315, 240);
  await countBonds(6);
  await tool("Select");
  await page.mouse.move(...await point([845, 420]));
  await canvas.press("m");
  await checkInk("#000000");
  const original = await geometry();
  const checkGeometry = async (tolerance = 0.0001) =>
    (await geometry()).forEach((value, i) => near(value, original[i], tolerance));
  await click(845, 420);
  await page.mouse.click(...await midpoint(0));
  await paint("#21773F");
  await waitForColour("#21773F", 1);
  await checkInk("#000000");
  assert.equal((await colours()).filter(colour => colour === "#21773F").length, 1);
  await canvas.press("ControlOrMeta+a");
  await page.context().grantPermissions(["clipboard-read", "clipboard-write"]);
  await file.click();
  await tool("Copy vector artwork");
  await page.getByRole("status").getByText(/SVG (artwork|link) copied/).waitFor();
  const vector = await page.evaluate(() => navigator.clipboard.readText());

  await open({ name: "plum-drawing.cdxml", mimeType: "application/xml", buffer: Buffer.from(
    '<CDXML color="4"><colortable><color r="1" g="1" b="1"/><color r="0" g="0" b="0"/>' +
    '<color r="0.470588" g="0.309804" b="0.52549"/></colortable><page id="1"><fragment id="2">' +
    '<n id="3" p="35 50"/><n id="4" p="49.4 50"/><b id="5" B="3" E="4"/>' +
    '</fragment></page></CDXML>') });
  await countBonds(1);
  assert.deepEqual(await colours(), ["#784F86"]);
  await page.mouse.move(...await point([750, 315]));
  await canvas.evaluate((element, text) => {
    const clipboardData = new DataTransfer();
    clipboardData.setData("text/plain", text);
    element.dispatchEvent(new ClipboardEvent("paste", { clipboardData, bubbles: true, cancelable: true }));
  }, vector);
  await countBonds(7);
  await circle.waitFor();
  assert.equal((await circle.getAttribute("stroke")).toUpperCase(), "#000000");
  assert.equal((await colours()).filter(colour => colour === "#21773F").length, 1);
  await checkGeometry();
  await canvas.press("ControlOrMeta+z");
  await countBonds(1);
  await circle.waitFor({ state: "detached" });
  await canvas.press("ControlOrMeta+Shift+z");
  await checkInk("#000000");

  await page.mouse.dblclick(...await midpoint(1));
  await paint("#E54438");
  await checkInk("#E54438");
  assert.equal((await colours()).filter(colour => colour === "#E54438").length, 6);
  await canvas.press("ControlOrMeta+z");
  await checkInk("#000000");
  await canvas.press("ControlOrMeta+Shift+z");
  await checkInk("#E54438");
  await click(1040, 520);
  await page.mouse.click(...await midpoint(1));
  await paint("#21773F");
  await waitForColour("#21773F", 1);
  await checkInk("#E54438");
  assert.equal((await colours()).filter(colour => colour === "#21773F").length, 1);
  await checkGeometry();

  await screenshot(page, "pasted-aromatic-ink.png");
  const save = format => saveChainFixture(page, tools, "pasted-aromatic-ink", format);
  for (const exported of [await save("cdxml"), await save("cdx"), await save("svg")]) {
    await open(exported);
    await countBonds(7);
    await checkInk("#E54438");
    assert.equal((await colours()).filter(colour => colour === "#784F86").length, 1);
    assert.equal((await colours()).filter(colour => colour === "#21773F").length, 1);
    assert.equal((await colours()).filter(colour => colour === "#E54438").length, 5);
    await checkGeometry(0.007);
    assert.equal((await save("smiles")).buffer.toString().trim(), "CC.c1ccccc1");
  }
});

test("keep separate aromatic circles through CDX and CDXML", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const marks = canvas.locator("circle[data-delocalized], [data-delocalized] circle");
  const geometry = () => marks.evaluateAll(circles => circles
    .map(circle => [circle.cx.baseVal.value, circle.cy.baseVal.value, circle.r.baseVal.value])
    .sort(([x, y], [xx, yy]) => x - xx || y - yy));
  const insert = async (position, smiles) => {
    await page.mouse.move(...await point(position));
    await canvas.press("Control+k");
    const dialog = page.getByRole("dialog", { name: "Insert a structure" });
    await dialog.getByRole("textbox").fill(smiles);
    await dialog.getByRole("button", { name: "Insert", exact: true }).click();
    await dialog.waitFor({ state: "detached" });
  };
  await tool("Benzene");
  await click(330, 210);
  await countBonds(6);
  await click(780, 210);
  await countBonds(12);
  const edge = await canvas.locator("[data-bond] line").evaluateAll(lines => {
    const midpoints = lines.map(line => ({
      line, x: (line.x1.baseVal.value + line.x2.baseVal.value) / 2,
      y: (line.y1.baseVal.value + line.y2.baseVal.value) / 2,
    }));
    const { line, x, y } = midpoints.reduce((a, b) => b.x > a.x ? b : a);
    const p = new DOMPoint(x, y).matrixTransform(line.getScreenCTM());
    return [p.x, p.y];
  });
  await page.mouse.click(...edge);
  await countBonds(17);
  await tool("Select");
  await insert([330, 505], "c1cc[nH]c1");
  await countBonds(22);
  await insert([785, 505], "c1ccc2[nH]ccc2c1");
  await countBonds(32);
  await canvas.press("Control+a");
  await tools.getByText("Tools", { exact: true }).click();
  await tools.getByLabel("Aromatic bonds", { exact: true }).selectOption("circle");
  await marks.nth(5).waitFor();
  const original = await geometry();
  assert.equal(original.length, 6);
  await click(1080, 690);
  await screenshot(page, "aromatic-roundtrip.png");

  const files = [];
  for (const format of ["cdxml", "cdx", "svg"]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `aromatic-roundtrip.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    files.push({ name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) });
  }
  const xml = new DOMParser().parseFromString(files[0].buffer.toString("utf8"), "application/xml");
  assert.equal(Array.from(xml.getElementsByTagName("graphic")).filter(g => g.getAttribute("OvalType") === "Circle").length, 1);
  for (const file of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(32);
    await marks.nth(5).waitFor();
    const reopened = await geometry();
    assert.equal(reopened.length, 6);
    reopened.forEach((circle, i) => circle.forEach((value, j) => near(value, original[i][j], 0.02)));
  }
  await canvas.press("Control+a");
  await canvas.press("m");
  await marks.first().waitFor({ state: "detached" });
  await canvas.press("Control+z");
  await marks.nth(5).waitFor();
});

test("draw, condense and reopen a chiral linker and a terminal abbreviation", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const edit = tools.getByText("Edit", { exact: true });
  const condensed = page.getByRole("dialog", { name: "Condense fragment" });
  const atomMenu = page.getByRole("menu", { name: "Atom options", exact: true });
  const label = value => canvas.getByText(value, { exact: true });
  async function assign(point, key) {
    await page.mouse.move(...point);
    await canvas.press(key);
  }
  async function nameAbbreviation(name, count) {
    await condensed.getByRole("textbox", { name: "Abbreviation" }).fill(name);
    await condensed.getByRole("button", { name: "Condense", exact: true }).click();
    await condensed.waitFor({ state: "detached" });
    await label(name).waitFor();
    await countBonds(count);
    await click(850, 440);
  }
  async function download(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [saved] = await Promise.all([
      page.waitForEvent("download", { timeout: 10000 }),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    return saved;
  }
  const smiles = async () => (await readFile(await (await download("smiles")).path(), "utf8")).trim();

  await tool("Chain");
  await drag([300, 270], [490, 270]);
  await countBonds(6);
  const positions = [await lineEnd(canvas, 0, 1)];
  for (let i = 0; i < 6; i++) positions.push(await lineEnd(canvas, i, 2));
  await tool("Wedge bond");
  await drag([394, 288], [394, 324]);
  await countBonds(7);
  await tool("Chain");
  await drag([320, 440], [382, 440]);
  await countBonds(9);
  const tail = await lineEnd(canvas, 7, 1);
  await tool("Select");
  for (const [position, key] of [[positions[0], "f"], [positions[2], "o"], [positions[4], "n"],
    [positions[6], "Shift+c"], [tail, "o"]]) await assign(position, key);
  await click(604, 324);
  await assign([positions[3][0], positions[3][1] + 36], "b");
  await label("Br").waitFor();
  const full = "COC.FCO[C@H](Br)NCCl";
  assert.equal(await smiles(), full);

  await drag([345, 241], [439, 342]);
  await page.mouse.click(...positions[3], { button: "right" });
  await atomMenu.getByRole("menuitem", { name: "Condense selection…", exact: true }).click();
  await nameAbbreviation("Lk", 6);
  await label("Lk").click({ button: "right" });
  await atomMenu.getByRole("menuitem", { name: "Rename abbreviation…", exact: true }).click();
  const rename = page.getByRole("dialog", { name: "Edit abbreviation", exact: true });
  const abbreviation = rename.getByRole("textbox", { name: "Abbreviation name", exact: true });
  assert.equal(await abbreviation.inputValue(), "Lk");
  await abbreviation.press("Escape");
  await rename.waitFor({ state: "detached" });
  await label("Lk").hover();
  await canvas.press("t");
  await abbreviation.fill("Link");
  await abbreviation.press("Enter");
  await rename.waitFor({ state: "detached" });
  await label("Link").waitFor();
  await tool("Select");
  await click(850, 440);
  assert.equal(await smiles(), full);
  await drag([301, 420], [363, 476]);
  await edit.click();
  await tools.getByRole("button", { name: "Condense fragment…", exact: true }).click();
  await nameAbbreviation("Tip", 5);
  await tool("Text");
  await label("Tip").click();
  await abbreviation.fill("F");
  await abbreviation.press("Escape");
  await label("Tip").waitFor();
  await label("Tip").click();
  await abbreviation.fill("Tail");
  await page.mouse.click(...await point([850, 440]));
  await rename.waitFor({ state: "detached" });
  await label("Tail").waitFor();
  await tool("Select");
  await click(850, 440);
  assert.equal(await smiles(), full);
  await screenshot(page, "custom-abbreviations.png");

  const exports = new Map();
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  for (const format of ["cdxml", "cdx", "svg"]) {
    const saved = await download(format);
    if (format !== "svg") await page.getByText("ChemDraw 18 can shift centred abbreviations", { exact: false }).waitFor();
    exports.set(format, await readFile(await saved.path()));
    if (folder) await saved.saveAs(resolve(folder, `custom-abbreviations.${format}`));
  }

  for (const [format, buffer] of exports) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name: `custom-abbreviations.${format}`,
      mimeType: "application/octet-stream", buffer });
    await countBonds(5);
    await label("Link").waitFor();
    await label("Tail").waitFor();
    assert.equal(await smiles(), full);
    if (format === "cdxml") {
      await label("Link").click({ button: "right" });
      await atomMenu.getByRole("menuitem", { name: "Expand abbreviation", exact: true }).click();
    } else {
      await label("Link").click();
      await canvas.press("e");
    }
    await countBonds(8);
    await label("Br").waitFor();
    await canvas.press("Control+z");
    await countBonds(5);
    await label("Link").waitFor();
  }
});

test("condense a positioned radical and recover the same dot in editable formats", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  await tool("Chain");
  await drag([320, 340], [382, 340]);
  await countBonds(2);
  const sites = [await lineEnd(canvas, 0, 1), await lineEnd(canvas, 0, 2), await lineEnd(canvas, 1, 2)];
  await tool("Select");
  await page.mouse.move(...sites[2]);
  await canvas.press(".");
  const dot = canvas.locator('[data-chemical-symbol="electron"] circle').first();
  await dot.waitFor();
  const box = await dot.boundingBox();
  await page.mouse.move(box.x + box.width / 2, box.y + box.height / 2);
  await page.mouse.down();
  await page.mouse.move(sites[2][0] + 22, sites[2][1] - 18, { steps: 5 });
  await page.mouse.up();
  const centre = () => dot.evaluate(node => [node.cx.baseVal.value, node.cy.baseVal.value]);
  const authored = await centre();
  await click(850, 460);
  const edge = (sites[0][0] + sites[1][0]) / 2;
  await page.mouse.move(edge, Math.min(...sites.map(p => p[1])) - 55);
  await page.mouse.down();
  await page.mouse.move(sites[2][0] + 39, Math.max(...sites.map(p => p[1])) + 40, {steps: 6});
  await page.mouse.up();
  await tools.getByText("Edit", { exact: true }).click();
  await tool("Condense fragment…");
  const form = page.getByRole("dialog", { name: "Condense fragment" });
  await form.getByRole("textbox", { name: "Abbreviation", exact: true }).fill("Tail");
  await form.getByRole("button", { name: "Condense", exact: true }).click();
  const tail = canvas.getByText("Tail", { exact: true });
  await tail.waitFor();
  await countBonds(1);
  await dot.waitFor({ state: "detached" });

  const file = tools.getByText("File", { exact: true });
  async function save(format) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool("Save " + format.toUpperCase())]);
    const name = "positioned-condensed-doublet." + format;
    if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) await download.saveAs(resolve(process.env.MOLSKETCH_BROWSER_ARTIFACTS, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  await click(850, 460);
  assert.equal((await save("smiles")).buffer.toString().trim(), "[CH2]CC");
  const saves = [await save("svg"), await save("cdxml"), await save("cdx")];
  const xml = new DOMParser().parseFromString(saves[1].buffer.toString(), "application/xml");
  const graphics = Array.from(xml.getElementsByTagName("graphic"));
  const electron = graphics.find(graphic => graphic.getAttribute("SymbolType") === "Electron");
  assert.ok(electron);
  assert.equal(electron.parentNode.parentNode.getAttribute("NodeType"), "Fragment");
  for (const input of saves) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(input);
    await tail.waitFor();
    await dot.waitFor({ state: "detached" });
    await tail.click({button: "right"});
    await page.getByRole("menuitem", { name: "Expand abbreviation", exact: true }).click();
    await countBonds(2);
    await dot.waitFor();
    (await centre()).forEach((value, axis) => near(value, authored[axis], 0.02));
    await click(850, 460);
    assert.equal((await save("smiles")).buffer.toString().trim(), "[CH2]CC");
    await canvas.press("ControlOrMeta+z");
    await tail.waitFor();
  }
});

test("type, replace and expand terminal functional groups from a blank canvas", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const label = text => canvas.locator("text").filter({ hasText: new RegExp(`^${text}$`) });
  const atom = page.getByRole("textbox", { name: "Atom or label", exact: true });
  const menu = page.getByRole("menu", { name: "Atom options", exact: true });
  const replacement = page.getByRole("textbox", { name: "New group", exact: true });
  const status = page.getByRole("status");
  async function end(index, number) {
    return canvas.locator("[data-bond]").nth(index).locator("line").first().evaluate((line, end) => {
      const {x, y} = new DOMPoint(line[`x${end}`].baseVal.value, line[`y${end}`].baseVal.value)
        .matrixTransform(line.getScreenCTM());
      return [x, y];
    }, number);
  }
  async function enterLabel(position, value) {
    await page.mouse.move(...position);
    await canvas.press("t");
    await atom.fill(value);
    await atom.press("Enter");
    await atom.waitFor({state: "detached"});
  }
  async function download(format, artifact) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [saved] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", {name: `Save ${format.toUpperCase()}`, exact: true}).click()]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (artifact && folder) await saved.saveAs(resolve(folder, `${artifact}.${format}`));
    return readFile(await saved.path());
  }
  async function deselect() {
    await tool("Select");
    await click(16, 16);
    await canvas.locator("[data-transform-frame]").waitFor({state: "detached"});
  }
  const smiles = async () => (await download("smiles")).toString().trim();

  await tool("Benzene");
  await click(465, 290);
  await countBonds(6);
  const vertices = (await Promise.all(Array.from({length: 6}, (_, i) => end(i, 1)))).sort(([a], [b]) => a - b);
  await tool("Bond");
  await page.mouse.click(...vertices[0]);
  await countBonds(7);
  await page.mouse.click(...vertices[5]);
  await countBonds(8);
  await drag([650, 290], [686, 290]);
  await countBonds(9);

  await enterLabel(await end(6, 2), "NO₂");
  await enterLabel(await end(7, 2), "CN");
  await enterLabel(await end(8, 2), "SO₂Me");
  const nitro = label("O2N");
  await nitro.waitFor();
  const runs = await nitro.locator("tspan").evaluateAll(spans => spans.map(span =>
    ({text: span.textContent, size: +span.getAttribute("font-size"), x: +span.getAttribute("x"), y: +span.getAttribute("y")})));
  assert.deepEqual(runs.map(({text}) => text), ["O", "2", "N"]);
  assert.ok(runs[1].size < runs[0].size && runs[1].y > runs[0].y && runs[2].x > runs[1].x);
  const nitrile = "CS(C)(=O)=O.N#Cc1ccc([N+](=O)[O-])cc1";
  await deselect();
  assert.equal(await smiles(), nitrile);

  await label("CN").click({button: "right"});
  await menu.getByRole("menuitem", {name: "Rename abbreviation…", exact: true}).click();
  const nickname = page.getByRole("textbox", {name: "Abbreviation name", exact: true});
  await nickname.fill("Tail");
  await nickname.press("Enter");
  await label("Tail").waitFor();
  await deselect();
  assert.equal(await smiles(), nitrile);

  async function beginReplacement(text) {
    await label(text).click({button: "right"});
    await menu.getByRole("menuitem", {name: "Replace group…", exact: true}).click();
    await replacement.waitFor();
  }
  await beginReplacement("Tail");
  await replacement.fill("Unknown");
  await page.getByRole("alert").getByText("Enter an element or a supported group", {exact: false}).waitFor();
  await page.mouse.click(...await point([940, 450]));
  await replacement.waitFor({state: "detached"});
  await label("Tail").waitFor();
  await beginReplacement("Tail");
  await replacement.fill("N₃");
  await label("N3").waitFor();
  await replacement.press("Enter");
  await status.getByText("Group replaced", {exact: true}).waitFor();
  await countBonds(9);
  await canvas.press("Control+z");
  await label("Tail").waitFor();
  await canvas.press("Control+Shift+z");
  await label("N3").waitFor();
  await tool("Bond");
  await label("N3").click();
  await status.getByText("Expand the abbreviation to add another attachment bond", {exact: true}).waitFor();
  await countBonds(9);
  await deselect();
  const azide = "CS(C)(=O)=O.[N-]=[N+]=Nc1ccc([N+](=O)[O-])cc1";
  assert.equal(await smiles(), azide);

  await page.mouse.move(...vertices[2]);
  await canvas.press("t");
  await atom.fill("CN");
  await page.getByRole("alert").getByText("supports a single attachment bond", {exact: false}).waitFor();
  assert.ok(await page.getByRole("button", {name: "Apply", exact: true}).isDisabled());
  await atom.press("Escape");
  await deselect();
  await screenshot(page, "terminal-functional-groups.png");

  const exports = new Map();
  for (const format of ["cdxml", "cdx", "svg"]) exports.set(format, await download(format, "terminal-functional-groups"));
  for (const [format, buffer] of exports) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles({ name: `terminal-functional-groups.${format}`,
      mimeType: "application/octet-stream", buffer });
    await countBonds(9);
    assert.equal(await smiles(), azide);
    await canvas.press("Control+a");
    await canvas.press("e");
    await countBonds(16);
    await deselect();
    await screenshot(page, `terminal-functional-groups-expanded-${format}.png`);
    assert.equal(await smiles(), azide);
    if (format === "cdxml") await download("cdxml", "terminal-functional-groups-expanded");
    await canvas.press("Control+z");
    await countBonds(9);
  }
});

test("draw a Boc-protected chiral bromopyrrolidine with a labelled nitrogen", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  await page.setViewportSize({ width: 1204, height: 850 });
  assert.ok((await tools.boundingBox()).height <= 46);
  await tool("5-ring");
  await click(360, 240);
  await countBonds(5);
  await tool("Nitrogen (N)");
  await click(329.4, 240);
  await tool("Bond");
  await click(329.4, 240);
  await countBonds(6);

  await tool("Text");
  const atom = page.getByRole("dialog", { name: "Edit atom" });
  const label = atom.getByRole("textbox", { name: "Atom or label" });
  await click(293.4, 240);
  await label.fill("Boc");
  await canvas.getByText("Boc", { exact: true }).waitFor();
  await atom.getByRole("button", { name: "Apply", exact: true }).click();
  await atom.waitFor({ state: "detached" });
  await click(329.4, 240);
  await label.fill("15N");
  await atom.getByRole("button", { name: "Apply", exact: true }).click();
  await atom.waitFor({ state: "detached" });
  await canvas.locator("text").filter({ hasText: "15N" }).waitFor();

  await tool("Wedge bond");
  await drag([384.8, 222], [416, 204]);
  await countBonds(7);
  await tools.getByLabel("More elements", { exact: true }).click();
  await tools.getByRole("button", { name: "Bromine (Br)" }).click();
  await click(416, 204);
  await canvas.getByText("Br", { exact: true }).waitFor();
  await tool("Text");
  const caption = page.getByRole("dialog", { name: "Place caption" });
  await click(335, 315);
  await caption.getByRole("textbox", { name: "Caption" }).fill("Protected pyrrolidine");
  await textSettings(caption);
  await caption.getByLabel("Caption alignment").selectOption("middle");
  await caption.getByRole("button", { name: "Place", exact: true }).click();
  await canvas.getByText("Protected pyrrolidine", { exact: true }).waitFor();
  await tool("Select");
  await click(700, 315);
  await canvas.locator("circle").waitFor({ state: "detached" });
  await screenshot(page, "protected-pyrrolidine.png");

  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption("smiles");
  const [download] = await Promise.all([
    page.waitForEvent("download", { timeout: 10000 }),
    tools.getByRole("button", { name: "Save SMILES" }).click(),
  ]);
  const smiles = (await readFile(await download.path(), "utf8")).trim();
  assert.equal(smiles, "CC(C)(C)OC(=O)[15N]1CC[C@H](Br)C1");
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) {
    await download.saveAs(resolve(folder, "protected-pyrrolidine.smi"));
    await tools.getByText("File", { exact: true }).click();
    const [native] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: "Save editable drawing" }).click(),
    ]);
    await native.saveAs(resolve(folder, "protected-pyrrolidine.molsketch"));
  }
  await page.reload();
  await countBonds(7);
  await canvas.getByText("Boc", { exact: true }).waitFor();
  await canvas.getByText("Br", { exact: true }).waitFor();
  await canvas.locator("text").filter({ hasText: "15N" }).waitFor();
});

test("draw and reverse a hollow wedge, then reopen the chiral structure", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  const wedge = canvas.locator('[data-bond] polygon[fill="none"]');
  const file = tools.getByText("File", { exact: true });
  const chooseHollow = async () => {
    await tools.getByLabel("Bond options", { exact: true }).click();
    await tool("Hollow wedge");
  };
  const save = async (format, name) => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && name) await download.saveAs(resolve(folder, name));
    return readFile(await download.path());
  };
  const display = async () => {
    const xml = new DOMParser().parseFromString((await save("cdxml")).toString(), "application/xml");
    return [...xml.getElementsByTagName("b")].find(b => b.getAttribute("Display")?.startsWith("HollowWedge"))
      ?.getAttribute("Display");
  };

  await tool("5-ring");
  await click(360, 240);
  await countBonds(5);
  await tool("Nitrogen (N)");
  await click(329.4, 240);
  await chooseHollow();
  await page.mouse.move(...await point([384.8, 222]));
  await canvas.locator('[data-bond-hover-preview] polygon[fill="none"]').waitFor();
  await drag([384.8, 222], [416, 204]);
  await countBonds(6);
  await wedge.waitFor();
  await tools.getByLabel("More elements", { exact: true }).click();
  await tool("Bromine (Br)");
  await click(416, 204);
  await canvas.getByText("Br", { exact: true }).waitFor();

  assert.equal(await display(), "HollowWedgeBegin");
  await chooseHollow();
  const hit = await wedge.evaluate(polygon => {
    const box = polygon.getBBox();
    const screen = new DOMPoint(box.x + box.width / 2, box.y + box.height / 2).matrixTransform(polygon.getScreenCTM());
    return [screen.x, screen.y];
  });
  await page.mouse.move(...hit);
  await page.getByRole("status").getByText("Click to reverse the wedge direction").waitFor();
  await page.mouse.click(...hit);
  assert.equal(await display(), "HollowWedgeEnd");
  await canvas.press("ControlOrMeta+z");
  assert.equal(await display(), "HollowWedgeBegin");
  await canvas.press("ControlOrMeta+Shift+z");
  assert.equal(await display(), "HollowWedgeEnd");
  await canvas.press("ControlOrMeta+z");
  await tool("Select");
  await click(650, 350);
  const identity = "Br[C@H]1CCNC1";
  assert.equal((await save("smiles")).toString().trim(), identity);
  await screenshot(page, "hollow-wedge-pyrrolidine.png");

  const buffers = [];
  for (const format of ["cdxml", "cdx", "svg"]) {
    const name = `hollow-wedge-pyrrolidine.${format}`;
    buffers.push({ name, mimeType: "application/octet-stream", buffer: await save(format, name) });
  }
  buffers.push({ name: "native-hollow-wedge-pyrrolidine.cdxml", mimeType: "application/xml",
    buffer: await readFile(new URL("../fixtures/native/hollow-wedge-pyrrolidine.cdxml", import.meta.url)) });
  for (const input of buffers) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(input);
    await countBonds(6);
    await wedge.waitFor();
    await canvas.getByText("Br", { exact: true }).waitFor();
    assert.equal(await display(), "HollowWedgeBegin");
    assert.equal((await save("smiles")).toString().trim(), identity);
  }
});

test("recreate the reference ecdysteroid from a blank drawing and reopen both ChemDraw formats", async t => {
  const { page, canvas, tools, tool, point, click, drag, countBonds } = await drawing(t);
  const coordinates = [
    [49.88,124.18], [49.88,109.78], [62.35,102.58], [62.35,88.18], [49.88,80.98], [37.41,88.18],
    [24.94,80.98], [12.47,88.18], [0,80.98], [12.47,102.58], [0,109.78], [24.94,109.78],
    [37.41,102.58], [37.41,73.78], [49.88,66.58], [62.35,59.39], [74.82,66.58], [74.82,80.98],
    [76.32,95.30], [88.51,85.43], [96.97,73.78], [88.51,62.14], [92.96,48.44], [79.27,43.99],
    [89.97,34.36], [107.04,45.45], [117.22,55.63], [110.77,31.54], [124.68,27.81], [128.40,13.91],
    [132.13,0], [118.22,3.72], [142.31,10.18], [76.32,52.27],
  ];
  const placed = ([x, y]) => [225 + 2.5 * x, 195 + 2.5 * y];
  const atom = id => placed(coordinates[id - 1]);
  const mid = (a, b) => a.map((value, axis) => (value + b[axis]) / 2);
  const onBond = (a, b) => mid(atom(a), atom(b));
  const key = async (at, shortcut) => {
    await page.mouse.move(...await point(at));
    await canvas.press(shortcut);
  };
  const identity = "CC(C)(O)CC[C@@H](O)[C@](C)(O)[C@H]1CC[C@@]2(O)C3=CC(=O)[C@@H]4C[C@@H](O)[C@@H](O)C[C@]4(C)[C@H]3CC[C@]12C";
  async function download(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [file] = await Promise.all([
      page.waitForEvent("download", { timeout: 10000 }),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    return file;
  }
  const epimer = identity.replace("[C@](C)(O)", "[C@@](C)(O)");
  const unknown = identity.replace("[C@](C)(O)", "C(C)(O)");
  async function assertIdentity(expected = identity) {
    assert.equal((await readFile(await (await download("smiles")).path(), "utf8")).trim(), expected);
  }

  // Fuse three six-membered rings and one five-membered ring.
  await tool("Ring");
  await drag(placed([24.94, 95.38]), placed([35.33, 89.38]));
  await countBonds(6);
  await drag(onBond(6, 13), placed([48, 95.38]));
  await countBonds(11);
  await drag(onBond(4, 5), placed([62.35, 73.78]));
  await countBonds(16);
  await tool("5-ring");
  await drag(onBond(17, 18), placed([87, 73.78]));
  await countBonds(20);

  // Use free endpoints for the small deviations from standard angles in the reference.
  await tool("Bond");
  const branches = [[2,1], [8,9], [10,11], [6,14], [18,19], [22,23], [23,24], [23,25],
    [23,26], [26,27], [26,28], [28,29], [29,30], [30,31], [30,32], [30,33], [17,34]];
  await page.keyboard.down("Alt");
  for (const [index, [first, last]] of branches.entries()) {
    await drag(atom(first), atom(last));
    await countBonds(21 + index);
  }
  await page.keyboard.up("Alt");
  await tool("Select");
  await key(onBond(2, 1), "2");
  await key(onBond(3, 4), "2");

  const stereo = [[8,9,"w"], [10,11,"w"], [13,12,"h"], [6,14,"w"], [5,15,"w"],
    [18,19,"h"], [22,21,"w"], [23,24,"w"], [23,25,"h"], [26,27,"w"], [17,34,"w"]];
  const edges = await canvas.locator("[data-bond] line").evaluateAll(lines => lines.map(line => {
    const ends = [1, 2].map(i => {
      const p = new DOMPoint(line[`x${i}`].baseVal.value, line[`y${i}`].baseVal.value)
        .matrixTransform(line.getScreenCTM());
      return [p.x, p.y];
    });
    return { ends, id: line.closest("[data-bond]").getAttribute("data-bond") };
  }));
  const distance = ([x, y], [u, v]) => Math.hypot(x - u, y - v);
  let methyl;
  for (const [center, other, shortcut] of stereo) {
    const from = await point(atom(center));
    const to = await point(atom(other));
    const match = edges.find(({ ends: [a, b] }) =>
      (distance(a, from) < 8 && distance(b, to) < 8) || (distance(b, from) < 8 && distance(a, to) < 8));
    assert.ok(match, `expected a visible bond at ${center}–${other}`);
    const hotspot = mid(...match.ends);
    await page.mouse.move(...hotspot);
    await canvas.press(distance(match.ends[0], from) < 8 ? shortcut : `Shift+${shortcut}`);
    if (center === 6) methyl = { id: match.id, hotspot };
  }
  await tool("Wedge bond");
  const wedge = canvas.locator(`[data-bond="${methyl.id}"] polygon`);
  const original = await wedge.getAttribute("points");
  const hint = page.getByText("Click to reverse the wedge direction");
  await page.mouse.move(...methyl.hotspot);
  await hint.waitFor();
  await page.mouse.click(...methyl.hotspot);
  await page.waitForFunction(({ id, original }) => {
    const points = document.querySelector(`[data-bond="${id}"] polygon`)?.getAttribute("points");
    return points && points !== original;
  }, { id: methyl.id, original });
  await canvas.press("Control+z");
  await page.waitForFunction(({ id, original }) =>
    document.querySelector(`[data-bond="${id}"] polygon`)?.getAttribute("points") === original,
    { id: methyl.id, original });

  await tool("Select");
  for (const id of [1, 9, 11, 19, 24, 27, 31]) await key(atom(id), "o");
  await page.waitForFunction(() => document.querySelectorAll("svg.canvas text").length === 7);
  await click(800, 450);
  await screenshot(page, "standalone-ecdysteroid.png");
  await assertIdentity();
  async function savePair(basename) {
    const files = [];
    for (const format of ["cdxml", "cdx"]) {
      const file = await download(format);
      const name = `${basename}.${format}`;
      const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
      if (folder) await file.saveAs(resolve(folder, name));
      files.push({ name, mimeType: "application/octet-stream", buffer: await readFile(await file.path()) });
    }
    return files;
  }
  const exported = await savePair("standalone-ecdysteroid");
  const descriptors = canvas.locator("[data-cip-label]");
  await canvas.press("ControlOrMeta+a");
  await tools.getByText("Edit", { exact: true }).click();
  await tools.getByRole("button", { name: "Show stereochemistry", exact: true }).click();
  await descriptors.nth(9).waitFor();
  assert.deepEqual((await descriptors.allTextContents()).sort(), [
    "(R)", "(R)", "(R)", "(R)", "(R)", "(R)", "(R)", "(S)", "(S)", "(S)",
  ]);
  await canvas.press("ControlOrMeta+z");
  await descriptors.first().waitFor({ state: "detached" });

  const [centerX, centerY] = await point(atom(23));
  const inverted = page.getByRole("status").getByText("Stereocentre inverted", { exact: true });
  await page.mouse.click(centerX, centerY, { button: "right" });
  const invert = page.getByRole("menu", { name: "Atom options" })
    .getByRole("menuitem", { name: "Invert stereocentre", exact: true });
  await invert.waitFor();
  await screenshot(page, "stereocentre-menu.png");
  await invert.click();
  await inverted.waitFor();
  await assertIdentity(epimer);
  await canvas.press("Control+z");
  await assertIdentity();
  await canvas.press("Control+Shift+z");
  await assertIdentity(epimer);
  await key(onBond(23, 24), "Shift+i");
  await inverted.waitFor();
  await assertIdentity();
  await canvas.press("Control+z");
  await assertIdentity(epimer);
  await click(800, 450);
  await screenshot(page, "standalone-ecdysteroid-epimer.png");
  const epimerFiles = await savePair("standalone-ecdysteroid-epimer");
  await page.mouse.click(centerX, centerY, { button: "right" });
  await page.getByRole("menu", { name: "Atom options" })
    .getByRole("menuitem", { name: "Mark stereochemistry unknown", exact: true }).click();
  await page.getByRole("status").getByText("Stereochemistry marked unknown", { exact: true }).waitFor();
  await assertIdentity(unknown);
  await canvas.press("Control+z");
  await assertIdentity(epimer);
  await canvas.press("Control+Shift+z");
  await assertIdentity(unknown);
  await click(800, 450);
  await screenshot(page, "standalone-ecdysteroid-unknown.png");
  const unknownFiles = await savePair("standalone-ecdysteroid-unknown");
  const parse = file => new DOMParser().parseFromString(file.buffer.toString("utf8"), "application/xml");
  const xml = parse(exported[0]);
  const flipped = parse(epimerFiles[0]);
  const atomsAt = doc => Array.from(doc.getElementsByTagName("n"), n => n.getAttribute("p"));
  const bondStyles = doc => Array.from(doc.getElementsByTagName("b"), b => b.getAttribute("Display"));
  assert.deepEqual(atomsAt(flipped), atomsAt(xml));
  const initialStyles = bondStyles(xml);
  const flippedStyles = bondStyles(flipped);
  assert.equal(flippedStyles.filter((style, index) => style !== initialStyles[index]).length, 2);
  const uncertain = parse(unknownFiles[0]);
  assert.deepEqual(atomsAt(uncertain), atomsAt(xml));
  const uncertainStyles = bondStyles(uncertain);
  assert.deepEqual(uncertainStyles.filter((style, index) => style !== flippedStyles[index]).sort(), ["Solid", "Wavy"]);
  const saved = Array.from(xml.getElementsByTagName("n"), node => node.getAttribute("p").split(" ").map(Number));
  assert.equal(saved.length, coordinates.length);
  const origin = [0, 1].map(axis => Math.min(...saved.map(pos => pos[axis])));
  for (const [x, y] of coordinates) {
    const target = [origin[0] + x, origin[1] + y];
    assert.ok(saved.some(pos => distance(pos, target) < 0.015), `expected an atom at ${x}, ${y}`);
  }
  for (const format of ["cdx", "cdxml"]) {
    const name = `ecdysteroid-epimer.${format}`;
    const buffer = await readFile(new URL(`../fixtures/native/${name}`, import.meta.url));
    epimerFiles.push({ name, mimeType: "application/octet-stream", buffer });
  }
  const nativeUnknown = "ecdysteroid-unknown.cdx";
  unknownFiles.push({ name: nativeUnknown, mimeType: "application/octet-stream",
    buffer: await readFile(new URL(`../fixtures/native/${nativeUnknown}`, import.meta.url)) });
  for (const file of [...exported, ...unknownFiles, ...epimerFiles]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(37);
    await assertIdentity(file.name.includes("-unknown.") ? unknown : file.name.includes("-epimer.") ? epimer : identity);
  }

  const commands = page.getByRole("dialog", { name: "Drawing commands" });
  const expectedCentre = coordinates[22].map((value, index) => value + origin[index]);
  async function editCentre(op) {
    await canvas.press("Control+Shift+k");
    const state = JSON.parse(await commands.getByRole("textbox", { name: "Drawing snapshot" }).inputValue());
    const center = state.nodes.find(node => distance(node.pos, expectedCentre) < 0.02);
    assert.ok(center);
    await commands.getByRole("textbox", { name: "Command plan" }).fill(JSON.stringify({
      version: 1, base: state.revision, commands: [{ op, id: center.id }],
    }));
    await commands.getByRole("button", { name: "Preview commands" }).click();
    await commands.getByRole("img", { name: "After commands" }).waitFor();
    await commands.getByRole("button", { name: "Apply commands" }).click();
    await commands.getByRole("button", { name: "Close drawing commands" }).click();
  }
  await editCentre("invert-stereocentre");
  await assertIdentity();
  await canvas.press("Control+z");
  await assertIdentity(epimer);
  await editCentre("mark-stereo-unknown");
  await assertIdentity(unknown);
  await canvas.press("Control+z");
  await assertIdentity(epimer);
});

test("choose a pictured arrow style and bend through straight with a live snap override", async t => {
  const { page, canvas, tools, tool, click, point, drag } = await drawing(t);
  const arrow = tools.getByRole("button", { name: "Arrow", exact: true });
  const drawer = tools.locator(".arrow-picker");
  await arrow.press("ArrowDown");
  const choices = drawer.getByRole("button");
  await choices.first().waitFor();
  assert.equal(await choices.count(), 9);
  assert.equal(await drawer.locator("button svg").count(), 9);
  assert.equal((await drawer.innerText()).trim(), "");
  assert.equal(await tools.getByRole("button", { name: "Curved arrow", exact: true }).count(), 1);
  assert.equal(await choices.first().getAttribute("title"), "Straight arrow (A)");
  assert.equal(await arrow.getAttribute("title"), "Arrow · Straight arrow");
  const icon = locator => locator.locator("svg:visible").innerHTML();
  assert.equal(await icon(arrow), await icon(choices.first()));
  await screenshot(page, "arrow-style-drawer.png");
  const focusedStyle = () => drawer.locator("button:focus").getAttribute("aria-label");
  assert.equal(await focusedStyle(), "Straight arrow");
  await page.keyboard.press("ArrowRight");
  assert.equal(await focusedStyle(), "Equilibrium arrows");
  await page.keyboard.press("ArrowLeft");
  assert.equal(await focusedStyle(), "Straight arrow");
  await page.keyboard.press("End");
  assert.equal(await focusedStyle(), "Fishhook arrow, opposite barb");
  await page.keyboard.press("ArrowLeft");
  assert.equal(await focusedStyle(), "Fishhook arrow");
  await page.keyboard.press("ArrowLeft");
  assert.equal(await focusedStyle(), "Bézier arrow");
  await page.keyboard.press("ArrowLeft");
  assert.equal(await focusedStyle(), "Curved arrow");
  await page.keyboard.press("Enter");
  await drawer.waitFor({ state: "hidden" });
  const bendControl = page.getByRole("slider", { name: "New arrow bend" });
  await bendControl.waitFor();
  assert.equal(await arrow.getAttribute("title"), "Arrow · Curved arrow");
  await arrow.press("ArrowDown");
  assert.equal(await focusedStyle(), "Curved arrow");
  assert.equal(await icon(arrow), await icon(drawer.getByRole("button", { name: "Curved arrow", exact: true })));
  await page.setViewportSize({ width: 390, height: 670 });
  await choices.first().waitFor();
  const box = await drawer.boundingBox();
  assert.ok(box.x >= 0 && box.x + box.width <= 390);
  assert.ok(box.height < 280, `the drawer should leave room to draw, got ${box.height}px tall`);
  assert.equal(await icon(arrow), await icon(drawer.getByRole("button", { name: "Curved arrow", exact: true })));
  await screenshot(page, "arrow-style-drawer-compact.png");
  await page.setViewportSize({ width: 576, height: 670 });
  const wrapped = await drawer.boundingBox();
  assert.ok(wrapped.x >= 0 && wrapped.x + wrapped.width <= 576,
    "the drawer should stay inside the editor when the toolbar wraps");
  await page.setViewportSize({ width: 1280, height: 850 });
  await page.keyboard.press("Escape");
  await drawer.waitFor({ state: "hidden" });
  assert.equal(await tools.getByRole("button", { name: "Curved arrow", exact: true }).count(), 0);

  await arrowStyle(tools, "Curved arrow");
  await tool("Select");
  await tool("Arrow");
  await bendControl.waitFor();
  await drag([350, 250], [510, 250]);
  const handle = key => canvas.locator(`[data-arrow-handle=":${key}"]`);
  const position = key => handle(key).evaluate(handle => {
    const p = new DOMPoint(handle.cx.baseVal.value, handle.cy.baseVal.value).matrixTransform(handle.getScreenCTM());
    return [p.x, p.y];
  });
  const path = canvas.locator('path[fill="none"][stroke-width]');
  const original = await path.getAttribute("d");
  const tail = await position("from");
  const head = await position("to");
  const bend = await position("bend");
  const axis = tail[1];
  const centre = (tail[0] + head[0]) / 2;
  const flat = page.getByText("Straight · ⌘/Ctrl frees the bend", { exact: true });
  const freeBend = page.getByText("Free bend · Release ⌘/Ctrl to restore snap", { exact: true });
  assert.ok(bend[1] > axis + 20);
  assert.equal(await handle("bend").locator("title").textContent(),
    "Drag to change the bend · Hold ⌘/Ctrl to bypass snap");

  await page.mouse.move(...bend);
  await page.mouse.down();
  await page.mouse.move(centre, axis + 4);
  const easing = (await position("bend"))[1] - axis;
  assert.ok(easing > 0 && easing < 4, `expected easing toward straight, got ${easing}px`);
  await page.mouse.move(centre, axis + 2);
  await flat.waitFor();
  const straight = await path.getAttribute("d");
  const headInk = canvas.locator('path[stroke-width="0.05"]');
  const headSize = () => headInk.evaluate(path => {
    const {width, height} = path.getBBox();
    return [width, height];
  });
  const straightHead = await headSize();
  near((await position("bend"))[1], axis, 0.03);
  await page.keyboard.down("Control");
  await freeBend.waitFor();
  await flat.waitFor({ state: "detached" });
  near((await position("bend"))[1], axis + 2, 0.1);
  assert.notEqual(await path.getAttribute("d"), straight);
  await page.keyboard.up("Control");
  await flat.waitFor();
  assert.equal(await path.getAttribute("d"), straight);
  await page.keyboard.down("Meta");
  await freeBend.waitFor();
  await flat.waitFor({ state: "detached" });
  near((await position("bend"))[1], axis + 2, 0.1);
  await page.mouse.move(centre, axis - 1);
  near((await position("bend"))[1], axis - 1, 0.1);
  (await headSize()).forEach((dimension, i) => near(dimension, straightHead[i], 0.2));
  await page.keyboard.up("Meta");
  await flat.waitFor();
  await page.mouse.move(centre, axis - 14);
  await flat.waitFor({ state: "detached" });
  near((await position("bend"))[1], axis - 14, 0.1);
  await page.mouse.move(centre, axis - 2);
  await flat.waitFor();
  await page.mouse.up();
  await page.waitForFunction(d => document.querySelector('svg.canvas path[fill="none"][stroke-width]').getAttribute("d") === d, straight);
  assert.deepEqual(await position("from"), tail);
  assert.deepEqual(await position("to"), head);
  await canvas.press("Control+z");
  await page.waitForFunction(d => document.querySelector('svg.canvas path[fill="none"][stroke-width]').getAttribute("d") === d, original);
  await canvas.press("Control+Shift+z");
  await page.waitForFunction(d => document.querySelector('svg.canvas path[fill="none"][stroke-width]').getAttribute("d") === d, straight);

  await click(720, 420);
  await handle("bend").waitFor({ state: "detached" });
  const onShaft = (3 * tail[0] + head[0]) / 4;
  await page.mouse.click(onShaft, axis);
  await page.mouse.move(...await position("bend"));
  await page.keyboard.down("Control");
  await page.mouse.down();
  await page.mouse.move(centre, axis + 2);
  await page.mouse.up();
  await page.keyboard.up("Control");
  near((await position("bend"))[1], axis + 2, 0.1);
  assert.deepEqual(await position("from"), tail);
  assert.deepEqual(await position("to"), head);
  assert.equal(await path.count(), 1);
  assert.notEqual(await path.getAttribute("d"), straight);
  await click(720, 420);
  await handle("bend").waitFor({ state: "detached" });
  await screenshot(page, "arrow-drawer-shallow-bend.png");
  const length = await path.evaluate(p => p.getTotalLength());
  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption("cdxml");
  const [download] = await Promise.all([
    page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save CDXML", exact: true }).click(),
  ]);
  const name = "arrow-drawer-shallow-bend.cdxml";
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await download.saveAs(resolve(folder, name));
  const buffer = await readFile(await download.path());
  const xml = new DOMParser().parseFromString(buffer.toString(), "application/xml");
  assert.equal(xml.getElementsByTagName("arrow").length, 1);
  const arc = Number(xml.getElementsByTagName("arrow").item(0).getAttribute("AngularSize"));
  near(arc, 5.7, 0.11);
  await tools.getByText("File", { exact: true }).click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await path.waitFor({ state: "detached" });
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/xml", buffer });
  await path.waitFor({ state: "attached" });
  near(await path.evaluate(p => p.getTotalLength()), length, 0.14);
});

test("choose either fishhook barb and flip it without bending the arrow", async t => {
  const { page, canvas, tools, tool, drag } = await drawing(t);
  const shaft = canvas.locator('path[fill="none"][stroke-width]');
  const head = canvas.locator('path[fill="#000000"]');
  const main = tools.getByRole("button", { name: "Arrow", exact: true });
  await arrowStyle(tools, "Fishhook arrow, opposite barb");
  await main.and(tools.locator('[title="Arrow · Fishhook arrow, opposite barb"]')).waitFor();
  await drag([265, 300], [505, 300]);
  await head.waitFor();
  const geometry = await shaft.getAttribute("d");
  const shape = await head.getAttribute("d");
  await tool("Select");
  await page.mouse.click(...await shaft.evaluate(path => {
    const point = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [point.x, point.y];
  }));
  await page.getByRole("button", { name: "Flip fishhook barb", exact: true }).click();
  await page.waitForFunction(previous => document.querySelector('svg.canvas path[fill="#000000"]').getAttribute("d") !== previous, shape);
  assert.deepEqual(pathPoints(await shaft.getAttribute("d")).slice(0, 4), pathPoints(geometry).slice(0, 4));
  assert.notEqual(await head.getAttribute("d"), shape);
  await canvas.press("Control+z");
  await page.waitForFunction(previous => document.querySelector('svg.canvas path[fill="#000000"]').getAttribute("d") === previous, shape);
  assert.equal(await head.getAttribute("d"), shape);
});

test("new caption sizes follow the drawing's atom labels", async t => {
  const { page, canvas, tools, tool, click, point } = await drawing(t);
  const size = page.getByRole("spinbutton", { name: "Caption size in points" });
  const entry = page.getByRole("textbox", { name: "Caption", exact: true });
  const match = page.getByRole("button", { name: "Match atom label size" });
  const screenFont = field => field.evaluate(node => parseFloat(getComputedStyle(node).fontSize));
  await tool("Text");
  await click(200, 180);
  await textSettings(page);
  await size.waitFor();
  assert.equal(await size.inputValue(), "10");
  assert.equal(await match.count(), 0);
  await page.keyboard.press("Escape");
  const source = Buffer.from('<CDXML LabelSize="11"><page id="1"><fragment id="2"><n id="3" p="40 40" Element="7"/></fragment><t id="4" p="70 40"><s size="13">Existing caption</s></t></page></CDXML>');
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({ name: "label-size.cdxml", mimeType: "application/xml", buffer: source });
  const nitrogen = canvas.locator("text").filter({ hasText: "N" }).first();
  await nitrogen.waitFor();
  await page.mouse.move(...await point([200, 180]));
  await page.mouse.wheel(0, 1750);
  await page.waitForFunction(() => document.querySelector("[data-canvas-layer]")?.getScreenCTM().a < 1.1);
  const scale = await nitrogen.evaluate(node => node.getScreenCTM().a);
  const renderedSize = Number(await nitrogen.getAttribute("font-size"));
  assert.equal(renderedSize, 11);
  await tool("Text");
  await click(200, 180);
  await textSettings(page);
  await size.waitFor();
  assert.equal(await size.inputValue(), "11");
  near(await screenFont(entry), renderedSize * scale, 0.02);
  await entry.fill("New caption");
  const placed = canvas.getByText("New caption", { exact: true }).locator("..");
  await page.getByRole("button", { name: "Place", exact: true }).click();
  await entry.waitFor({ state: "detached" });
  assert.equal(Number(await placed.getAttribute("font-size")), renderedSize);

  const existing = canvas.locator("tspan").filter({ hasText: /^Existing caption$/ });
  await existing.hover();
  await canvas.press("t");
  await page.getByRole("dialog", { name: "Edit caption", exact: true }).waitFor();
  await textSettings(page);
  assert.equal(await size.inputValue(), "13");
  near(await screenFont(entry), 13 * scale, 0.02);
  await page.keyboard.press("Escape");
  assert.equal(await existing.getAttribute("font-size"), "13");

  await existing.hover();
  await canvas.press("t");
  await textSettings(page);
  await size.waitFor();
  assert.equal(await size.getAttribute("placeholder"), "11");
  await match.click();
  await page.waitForFunction(expected =>
    Math.abs(parseFloat(getComputedStyle(document.querySelector('.caption-input[aria-label="Caption"]')).fontSize) - expected) < 0.02,
    renderedSize * scale);
  assert.equal(await size.inputValue(), "");
  await page.getByRole("button", { name: "Apply", exact: true }).click();
  await entry.waitFor({ state: "detached" });
  assert.equal(await existing.getAttribute("font-size"), "11");
  await canvas.press("Control+z");
  await canvas.locator('tspan[font-size="13"]').filter({ hasText: /^Existing caption$/ }).waitFor();
});

test("resize a bracket pair independently around stationary chemistry", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  const brackets = canvas.locator('[data-repeat-bracket="square"] polyline');
  const grip = canvas.locator('[data-transform-handle="2"]');
  const file = tools.getByText("File", { exact: true });
  await tool("Benzene");
  await click(400, 294);
  await countBonds(6);
  const bonds = await lineGeometry(canvas);
  await tool("Brackets");
  await drag([280, 222], [520, 366]);
  await brackets.nth(1).waitFor();
  await tool("Select");
  await click(280, 293);
  await grip.waitFor();

  const rectangle = () => brackets.evaluateAll(marks => {
    const point = (mark, index) => [mark.points.getItem(index).x, mark.points.getItem(index).y];
    const [left, right] = marks;
    const [lx, bottom] = point(left, 1);
    const [rx, top] = point(right, 1);
    return { lx, rx, top, bottom, lip: point(left, 0)[0] - lx };
  });
  const initial = await rectangle();
  async function moveGrip(dx, dy, cancel = false) {
    const box = await grip.boundingBox();
    const x = box.x + box.width / 2, y = box.y + box.height / 2;
    await page.mouse.move(x, y);
    await page.mouse.down();
    await page.mouse.move(x + dx, y + dy, { steps: 4 });
    if (cancel) {
      await page.keyboard.press("Escape");
      await page.getByRole("status").getByText("Transform cancelled", { exact: true }).waitFor();
    }
    await page.mouse.up();
    await grip.waitFor();
  }

  await moveGrip(46, 0, true);
  assert.deepEqual(await rectangle(), initial);
  await moveGrip(46, 0);
  const wide = await rectangle();
  near(wide.rx - initial.rx, 18.4, 0.08);
  for (const key of ["lx", "top", "bottom", "lip"]) near(wide[key], initial[key], 0.005);
  await moveGrip(0, 45);
  const tall = await rectangle();
  near(tall.bottom - wide.bottom, 18, 0.08);
  for (const key of ["lx", "rx", "top", "lip"]) near(tall[key], wide[key], 0.005);
  assert.deepEqual(await lineGeometry(canvas), bonds);
  await canvas.press("ControlOrMeta+z");
  await page.waitForFunction(bottom =>
    Math.abs(document.querySelector('[data-repeat-bracket="square"] polyline').points.getItem(1).y - bottom) < 0.005,
    wide.bottom);
  assert.deepEqual(await rectangle(), wide);
  await canvas.press("ControlOrMeta+Shift+z");
  await page.waitForFunction(bottom =>
    Math.abs(document.querySelector('[data-repeat-bracket="square"] polyline').points.getItem(1).y - bottom) < 0.005,
    tall.bottom);
  await screenshot(page, "resize-bracket-pair.png");

  async function save(format) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `resized-brackets.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && format !== "smiles") await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  assert.equal((await save("smiles")).buffer.toString().trim(), "c1ccccc1");
  const fromNative = await readFile(new URL("../fixtures/native/resized-brackets.cdxml", import.meta.url));
  const inputs = [await save("cdxml"), await save("cdx"),
    { name: "native-resized-brackets.cdxml", mimeType: "application/xml", buffer: fromNative }];
  for (const input of inputs) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(input);
    await countBonds(6);
    await brackets.nth(1).waitFor();
    const reopened = await rectangle();
    for (const key of Object.keys(tall)) near(reopened[key], tall[key], 0.008);
    assert.equal((await save("smiles")).buffer.toString().trim(), "c1ccccc1");
  }
});

test("turn written amine and alcohol hydrogens into editable radical sites", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  const marks = canvas.locator('[data-chemical-symbol="electron"]');
  const inspector = page.getByRole("dialog", { name: "Edit atom" });
  const input = inspector.getByRole("textbox", { name: "Atom or label" });
  const file = tools.getByText("File", { exact: true });
  for (const [x, label] of [[340, "NH2"], [530, "18OH"]]) {
    await tool("Bond");
    await drag([x - 36, 315], [x, 315]);
    await tool("Text");
    await click(x, 315);
    await input.fill(label);
    await input.press("Enter");
    await inspector.waitFor({ state: "detached" });
    await canvas.getByText(label, { exact: true }).waitFor();
  }
  await countBonds(2);
  await tool("Select");
  await page.mouse.move(...await point([340, 315]));
  await canvas.focus();
  await page.keyboard.down(".");
  await page.keyboard.down(".");
  await page.keyboard.up(".");
  await canvas.getByText("NH", { exact: true }).waitFor();
  await marks.first().waitFor();
  assert.equal(await marks.count(), 1);
  await canvas.press("ControlOrMeta+z");
  await canvas.getByText("NH2", { exact: true }).waitFor();
  await canvas.press("ControlOrMeta+Shift+z");
  await canvas.getByText("NH", { exact: true }).waitFor();

  await tools.getByLabel("Charges, radicals and lone pairs", { exact: true }).click();
  await tool("Toggle free radical on atom");
  await click(530, 315);
  await canvas.getByText("18O", { exact: true }).waitFor();
  await marks.nth(1).waitFor();
  await click(530, 315);
  await canvas.getByText("18OH", { exact: true }).waitFor();
  await marks.nth(1).waitFor({ state: "detached" });

  await tool("Text");
  await click(530, 315);
  await inspector.getByRole("button", { name: "Atom properties", exact: true }).click();
  const spin = inspector.getByRole("combobox", { name: /^Radical/ });
  const hydrogens = inspector.getByRole("textbox", { name: "Hydrogen count", exact: true });
  await spin.selectOption("2");
  await canvas.getByText("18O", { exact: true }).waitFor();
  assert.equal(await hydrogens.inputValue(), "0");
  await spin.selectOption("0");
  await canvas.getByText("18OH", { exact: true }).waitFor();
  assert.equal(await hydrogens.inputValue(), "1");
  await spin.selectOption("2");
  await inspector.getByRole("button", { name: "Apply", exact: true }).click();
  await inspector.waitFor({ state: "detached" });
  await tool("Select");
  await click(650, 340);
  await screenshot(page, "written-radical-sites.png");
  await canvas.press("?");
  await tools.getByText("Cycle radical state at an atom", { exact: true }).waitFor();
  await canvas.press("?");

  async function save(format, keep = false) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && keep) await download.saveAs(resolve(folder, `written-radical-sites.${format}`));
    return readFile(await download.path());
  }
  const smiles = "C[18O].C[NH]";
  assert.equal((await save("smiles")).toString().trim(), smiles);
  const files = [];
  for (const format of ["cdx", "cdxml", "svg", "sdf"]) {
    files.push({ name: `written-radical-sites.${format}`, mimeType: "application/octet-stream", buffer: await save(format, true) });
  }
  files.push({ name: "native-written-radical-sites.cdxml", mimeType: "application/xml",
    buffer: await readFile(new URL("../fixtures/native/written-radical-sites.cdxml", import.meta.url)) });
  for (const item of files) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(item);
    await countBonds(2);
    if (item.name.endsWith(".sdf")) {
      await canvas.getByText("NH•", { exact: true }).waitFor();
      await canvas.getByText("18O•", { exact: true }).waitFor();
    } else {
      await canvas.getByText("NH", { exact: true }).waitFor();
      await canvas.getByText("18O", { exact: true }).waitFor();
      await marks.nth(1).waitFor();
    }
    assert.equal((await save("smiles")).toString().trim(), smiles);
  }
});

test("draw a bracketed charged radical annotation from icon drawers", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const marked = canvas.locator('[data-chemical-symbol="circle-plus"]');
  const lonePair = canvas.locator('[data-chemical-symbol="lone-pair"]');
  const radical = canvas.locator('[data-chemical-symbol="electron"]');
  const brackets = canvas.locator('[data-repeat-bracket="square"]');
  const overall = canvas.locator("text").filter({ hasText: /^\+$/ });
  const choose = async (drawer, name) => {
    await tools.getByLabel(drawer, { exact: true }).click();
    const entry = tools.getByRole("button", { name, exact: true });
    assert.equal((await entry.innerText()).trim(), "");
    assert.equal(await entry.getAttribute("title"), name);
    await entry.click();
  };
  const symbol = name => choose("Charges, radicals and lone pairs", name);
  const save = async format => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `chemical-toolbar.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && format !== "smiles") await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  };

  await tool("Bond");
  await drag([220, 270], [256, 270]);
  await drag([540, 270], [576, 270]);
  await countBonds(2);
  await tool("Oxygen (O)");
  await click(256, 270);
  await symbol("Increase formal charge with circled plus");
  await click(256, 270);
  await marked.waitFor();
  for (const radius of ["rx", "ry"]) near(Number(await marked.locator("ellipse").getAttribute(radius)), 3.105);
  await symbol("Add a lone pair on atom");
  await click(256, 270);
  await lonePair.waitFor();
  await symbol("Toggle free radical on atom");
  await click(576, 270);
  await radical.waitFor();
  await symbol("Place overall positive charge");
  await click(409, 222);
  await overall.waitFor();
  await choose("Bracket styles", "Square brackets");
  await drag([187, 222], [329, 311]);
  await brackets.nth(1).waitFor();
  assert.equal(await brackets.count(), 2);
  await canvas.press("Control+z");
  await brackets.first().waitFor({ state: "detached" });
  await canvas.press("Control+Shift+z");
  await brackets.nth(1).waitFor();
  await tool("Select");
  await screenshot(page, "chemical-toolbar-artwork.png");
  const expected = "C[OH2+].[CH2]C";
  assert.equal((await save("smiles")).buffer.toString().trim(), expected);
  const payloads = [await save("cdxml"), await save("cdx")];
  const xml = new DOMParser().parseFromString(payloads[0].buffer.toString("utf8"), "application/xml");
  const circle = Array.from(xml.getElementsByTagName("graphic")).find(graphic => graphic.getAttribute("SymbolType") === "CirclePlus");
  assert.equal(circle.getElementsByTagName("represent")[0].getAttribute("attribute"), "Charge");
  for (const payload of payloads) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(payload);
    await countBonds(2);
    await brackets.nth(1).waitFor();
    await marked.waitFor();
    for (const radius of ["rx", "ry"]) near(Number(await marked.locator("ellipse").getAttribute(radius)), 3.105, 0.00005);
    await lonePair.waitFor();
    await radical.waitFor();
    await overall.waitFor();
    assert.equal((await save("smiles")).buffer.toString().trim(), expected);
  }
});

test("place both amide lone pairs and tether attached marks while dragging", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const pairs = canvas.locator('[data-chemical-symbol="lone-pair"]');
  const minus = canvas.locator('[data-chemical-symbol="circle-minus"]');
  const file = tools.getByText("File", { exact: true });
  const save = async (format, name) => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && name) await download.saveAs(resolve(folder, name));
    return readFile(await download.path());
  };
  const centre = mark => mark.evaluate(element => {
    const box = element.getBBox();
    const local = new DOMPoint(box.x + box.width / 2, box.y + box.height / 2);
    const screen = local.matrixTransform(element.getScreenCTM());
    return [screen.x, screen.y];
  });
  await tool("Bond");
  await drag([325, 310], [361, 310]);
  await countBonds(1);
  await tool("Select");
  const atom = await point([361, 310]);
  await page.mouse.move(...atom);
  await canvas.press("t");
  const formula = page.getByRole("textbox", { name: "Atom or label" });
  await formula.fill("NH");
  await formula.press("Enter");
  await formula.waitFor({ state: "detached" });
  await page.mouse.move(...atom);
  await canvas.press("-");
  await minus.waitFor();
  await canvas.getByText("NH", { exact: true }).waitFor();
  await tools.getByLabel("Charges, radicals and lone pairs", { exact: true }).click();
  await tool("Add a lone pair on atom");
  await click(361, 310);
  await pairs.first().waitFor();
  await click(361, 310);
  await pairs.nth(1).waitFor();
  const [first, second] = await Promise.all([centre(pairs.first()), centre(pairs.nth(1))]);
  assert.ok(Math.hypot(first[0] - second[0], first[1] - second[1]) > 10);
  await click(361, 310);
  await page.getByRole("status").getByText("Another lone pair needs a different charge or hydrogen count").waitFor();
  await page.mouse.click(...second);
  await page.getByRole("status").getByText("Use Select to remove a lone pair").waitFor();
  assert.equal(await pairs.count(), 2);

  await tool("Select");
  await save("cdxml", "drawn-amide-pairs.cdxml");
  const bond = await lineGeometry(canvas);
  for (const [mark, direction] of [[minus, 1], [pairs.first(), -1]]) {
    const from = await centre(mark);
    await page.mouse.move(...from);
    await page.mouse.down();
    await page.mouse.move(atom[0] + direction * 185, atom[1] - 185, { steps: 5 });
    const during = await centre(mark);
    const distance = Math.hypot(during[0] - atom[0], during[1] - atom[1]);
    assert.ok(distance > 50 && distance < 61, `Expected a clamped mark within one and a half bonds, found ${distance}px`);
    await page.mouse.up();
    const after = await centre(mark);
    near(after[0], during[0], 0.5);
    near(after[1], during[1], 0.5);
  }
  assert.deepEqual(await lineGeometry(canvas), bond);
  await page.mouse.click(...await centre(pairs.first()));
  await canvas.press("Delete");
  await pairs.nth(1).waitFor({ state: "detached" });
  await canvas.press("ControlOrMeta+z");
  await pairs.nth(1).waitFor();
  await page.mouse.move(...atom);
  await canvas.press("Shift+Equal");
  await minus.waitFor({ state: "detached" });
  await pairs.nth(1).waitFor({ state: "detached" });
  await canvas.getByText("NH2", { exact: true }).waitFor();
  await canvas.press("ControlOrMeta+z");
  await minus.waitFor();
  await pairs.nth(1).waitFor();
  await screenshot(page, "amide-lone-pairs.png");

  assert.equal((await save("smiles")).toString().trim(), "C[NH-]");
  const xml = new DOMParser().parseFromString((await save("cdxml")).toString(), "application/xml");
  const nitrogen = [...xml.getElementsByTagName("n")].find(node => node.getAttribute("Element") === "7");
  assert.equal(nitrogen.getAttribute("Charge"), "-1");
  assert.equal(nitrogen.getAttribute("NumHydrogens"), "1");
  assert.equal([...xml.getElementsByTagName("graphic")].filter(g => g.getAttribute("SymbolType") === "LonePair").length, 2);
});

test("change bracket charge from the keyboard and add an attached transition-state mark", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  const marks = canvas.locator("[data-repeat-bracket]");
  const annotation = canvas.locator("[data-bracket-annotation]");
  const label = text => annotation.getByText(text, { exact: true });
  const status = page.getByRole("status");
  await tool("Bond");
  await drag([365, 320], [401, 320]);
  await countBonds(1);
  await tool("Brackets");
  await status.getByText("Square brackets · Drag to enclose artwork", { exact: true }).waitFor();
  await drag([260, 235], [520, 415]);
  await marks.nth(1).waitFor();
  await status.getByText("+ / − adjusts bracket charge · Shift+G toggles ‡", { exact: true }).waitFor();
  // Apply a charge at the corner where the bracket drag just finished.
  await canvas.press("Shift+Equal");
  await label("+").waitFor();
  await page.mouse.move(...await point([260, 320]));
  await canvas.press("=");
  await label("2+").waitFor();
  assert.equal(await annotation.count(), 1);
  assert.equal(await marks.nth(1).locator("[data-bracket-annotation]").count(), 1);
  await canvas.press("-");
  await label("+").waitFor();
  await canvas.press("-");
  await annotation.waitFor({ state: "detached" });
  await canvas.press("Shift+g");
  await label("‡").waitFor();
  await canvas.dispatchEvent("keydown", { key: "‡", code: "Digit7", altKey: true, shiftKey: true });
  await annotation.waitFor({ state: "detached" });
  assert.equal(await canvas.locator("[data-bond]").count(), 1);
  await tool("Select");
  await click(655, 470);
  await tool("Ring");
  await page.mouse.move(...await point([520, 320]));
  await canvas.press("Shift+Equal");
  await label("+").waitFor();
  assert.equal(await tools.getByRole("button", { name: "Ring", exact: true }).getAttribute("aria-pressed"), "true");
  await tools.getByLabel("Bracket styles", { exact: true }).click();
  await tool("Decrease bracket charge");
  await click(655, 470);
  await label("+").waitFor();
  await click(260, 320);
  await annotation.waitFor({ state: "detached" });
  await tools.getByLabel("Bracket styles", { exact: true }).click();
  await tool("Increase bracket charge");
  await click(260, 320);
  await label("+").waitFor();
  await click(520, 320);
  await label("2+").waitFor();
  await tool("Select");
  await click(520, 320);
  await page.mouse.move(...await point([655, 470]));
  await canvas.press("-");
  await label("+").waitFor();
  await canvas.press("-");
  await annotation.waitFor({ state: "detached" });
  await canvas.press("-");
  await label("−").waitFor();
  await canvas.press("Shift+g");
  await label("‡ −").waitFor();
  await canvas.press("Shift+g");
  await label("−").waitFor();
  await click(655, 470);
  await tools.getByLabel("Bracket styles", { exact: true }).click();
  await tool("Toggle transition-state double dagger");
  await click(260, 320);
  await label("‡ −").waitFor();
  await tool("Select");
  const bond = await lineGeometry(canvas);
  const before = await annotation.boundingBox();
  await drag([260, 320], [282, 355]);
  await page.waitForFunction(x => document.querySelector("[data-bracket-annotation]")?.getBoundingClientRect().left > x,
    before.x + 18);
  const after = await annotation.boundingBox();
  near(after.x - before.x, 22, 0.7);
  near(after.y - before.y, 35, 0.7);
  assert.deepEqual(await lineGeometry(canvas), bond);
  const topRight = await canvas.locator('[data-transform-handle="1"]').boundingBox();
  assert.ok(topRight.x > after.x + after.width || topRight.y + topRight.height < after.y,
    `The bracket handle ${JSON.stringify(topRight)} must clear the dagger and charge ${JSON.stringify(after)}`);
  const handle = [topRight.x + topRight.width / 2, topRight.y + topRight.height / 2];
  await page.mouse.move(...handle);
  await page.mouse.down();
  await page.mouse.move(handle[0] + 30, handle[1] - 15, { steps: 4 });
  await page.mouse.up();
  const resized = await annotation.boundingBox();
  near(resized.x - after.x, 30, 0.7);
  near(resized.y - after.y, -15, 0.7);
  assert.deepEqual(await lineGeometry(canvas), bond);
  await screenshot(page, "transition-state-brackets.png");

  const file = tools.getByText("File", { exact: true });
  const buffers = [];
  for (const format of ["cdx", "cdxml", "svg"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const name = `transition-state.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    const buffer = await readFile(await download.path());
    if (format === "svg") assert.match(buffer.toString(), /‡ −/);
    buffers.push({ name, mimeType: format === "svg" ? "image/svg+xml" : "application/octet-stream", buffer });
  }
  buffers.push({ name: "native-transition-state.cdxml", mimeType: "application/xml",
    buffer: await readFile(new URL("../fixtures/native/transition-state.cdxml", import.meta.url)) });
  for (const buffer of buffers) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(buffer);
    await countBonds(1);
    await marks.nth(1).waitFor();
    await label("‡ −").waitFor();
    const right = await annotation.locator("..").locator("polyline").boundingBox();
    await page.mouse.click(right.x + right.width, right.y + right.height / 2, { button: "right" });
    const menu = page.getByRole("menu", { name: "Bracket options" });
    await menu.getByRole("menuitem", { name: "Increase bracket charge" }).click();
    await label("‡").waitFor();
    await canvas.press("ControlOrMeta+z");
    await label("‡ −").waitFor();
  }
});

test("bracket ink takes the charge shortcut where it crosses an atom", async t => {
  const { page, canvas, tool, point, drag } = await drawing(t);
  const mark = canvas.locator("[data-bracket-annotation]");
  const atomCharge = canvas.locator('[data-chemical-symbol="circle-plus"]');
  await canvas.focus();
  await page.mouse.move(...await point([300, 310]));
  await page.keyboard.press("n");
  await canvas.getByText("NH3", { exact: true }).waitFor();
  await tool("Brackets");
  await drag([300, 200], [570, 435]);
  await tool("Select");

  await page.mouse.move(...await point([300, 310]));
  await page.keyboard.press("Shift+Equal");
  await mark.getByText("+", { exact: true }).waitFor();
  assert.equal(await atomCharge.count(), 0);
  await page.keyboard.press("Shift+g");
  await mark.getByText("‡ +", { exact: true }).waitFor();

  await page.mouse.move(...await point([304, 310]));
  await page.keyboard.press("Shift+Equal");
  await atomCharge.waitFor();
  await mark.getByText("‡ +", { exact: true }).waitFor();
});

test("the bracket drawer annotates a selected pair in one action", async t => {
  const { page, canvas, tools, tool, drag } = await drawing(t);
  const mark = canvas.locator("[data-bracket-annotation]");
  await tool("Brackets");
  await drag([260, 235], [520, 415]);
  for (const [action, text] of [
    ["Decrease bracket charge", "−"],
    ["Toggle transition-state double dagger", "‡ −"],
    ["Increase bracket charge", "‡"],
    ["Toggle transition-state double dagger", null],
  ]) {
    await tools.getByLabel("Bracket styles", { exact: true }).click();
    await tool(action);
    if (text === null) await mark.waitFor({ state: "detached" });
    else await mark.getByText(text, { exact: true }).waitFor();
    assert.equal(await tools.getByRole("button", { name: "Brackets", exact: true }).getAttribute("aria-pressed"), "true");
  }
  await page.keyboard.press("ControlOrMeta+z");
  await mark.getByText("‡", { exact: true }).waitFor();
});

test("target a curved bracket's ink and annotate immediately after drawing", async t => {
  const { page, canvas, tools, tool, click, drag } = await drawing(t);
  const annotation = canvas.locator("[data-bracket-annotation]");
  const status = page.getByRole("status");
  const hint = status.getByText("+ / − adjusts bracket charge · Shift+G toggles ‡", { exact: true });
  for (const [shape, left, right] of [["Round", 120, 370], ["Curly", 540, 790]]) {
    await tools.getByLabel("Bracket styles", { exact: true }).click();
    await tool(`${shape} brackets`);
    await drag([left, 140], [right, 380]);
    await hint.waitFor();
    await page.keyboard.press("Shift+Equal");
    await annotation.getByText("+", { exact: true }).waitFor();
    await page.keyboard.press("Shift+g");
    await annotation.getByText("‡ +", { exact: true }).waitFor();
    await tool("Select");
    await click(left - 35, 135);
    // The drag corner is inside the bracket's bounds and clear of its ink.
    await click(left + 2, 145);
    await hint.waitFor({ state: "hidden" });
    await page.keyboard.press("-");
    await annotation.getByText("‡ +", { exact: true }).waitFor();
    // The top tip is visibly inside the same bounding box.
    await click(left + 40, 140);
    await hint.waitFor();
    await page.keyboard.press("-");
    await annotation.getByText("‡", { exact: true }).waitFor();
    await page.keyboard.press("Shift+g");
    await annotation.waitFor({ state: "detached" });
  }
});

test("drag imported inline doublet dots without moving the formula or bonds", async t => {
  const { page, canvas, tools, tool, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const mark = canvas.locator('[data-chemical-symbol="electron"]');
  const inline = canvas.locator("text tspan").filter({ hasText: /^•$/ });
  const localCentre = (item, dot = false) => item.evaluate((element, isDot) => {
    const point = isDot ? element.getStartPositionOfChar(0) : { x: element.cx.baseVal.value, y: element.cy.baseVal.value };
    if (!isDot) return [point.x, point.y];
    const style = getComputedStyle(element);
    const ctx = document.createElement("canvas").getContext("2d");
    ctx.font = `${style.fontStyle} ${style.fontWeight} ${style.fontSize} ${style.fontFamily}`;
    const ink = ctx.measureText("•");
    return [point.x + (ink.actualBoundingBoxRight - ink.actualBoundingBoxLeft) / 2,
      point.y + (ink.actualBoundingBoxDescent - ink.actualBoundingBoxAscent) / 2];
  }, dot);
  const screen = (item, point) => item.evaluate((element, local) => {
    const p = new DOMPoint(...local).matrixTransform(element.getScreenCTM());
    return [p.x, p.y];
  }, point);
  const labelPositions = () => canvas.locator("text tspan").filter({ hasNotText: /^•$/ }).evaluateAll(runs =>
    runs.map(run => [run.textContent, run.getAttribute("x"), run.getAttribute("y")]));
  async function open(input) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(input);
  }
  async function save(format, keep = false) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && keep) await download.saveAs(resolve(folder, `moved-inline-doublet.${format}`));
    return readFile(await download.path());
  }
  async function startDrag(item) {
    const local = await localCentre(item, true);
    const begin = await screen(item, local);
    await page.mouse.move(...begin);
    await canvas.locator("[data-symbol-hover]").waitFor();
    await page.mouse.down();
    await page.mouse.move(begin[0] - 24, begin[1] - 36, { steps: 5 });
    await mark.waitFor();
    return local;
  }

  const legacy = new URL("../fixtures/transfer/legacy-keyboard-doublet.cdxml", import.meta.url);
  await open({ name: "legacy.cdxml", mimeType: "application/xml", buffer: await readFile(legacy) });
  await countBonds(1);
  await inline.waitFor();
  const original = await labelPositions();
  const bonds = await lineGeometry(canvas);
  const glyph = await startDrag(inline);
  await canvas.press("Escape");
  await page.mouse.up();
  await inline.waitFor();
  await mark.waitFor({ state: "detached" });
  assert.deepEqual(await labelPositions(), original);
  await startDrag(inline);
  await page.mouse.up();
  await inline.waitFor({ state: "detached" });
  assert.deepEqual(await labelPositions(), original);
  assert.deepEqual(await lineGeometry(canvas), bonds);
  const moved = await localCentre(mark.locator("circle"));
  assert.ok(moved[0] < glyph[0] && moved[1] < glyph[1]);
  await canvas.press("ControlOrMeta+z");
  await inline.waitFor();
  await mark.waitFor({ state: "detached" });
  await canvas.press("ControlOrMeta+Shift+z");
  await mark.waitFor();
  await page.mouse.click(...await screen(mark, moved));
  await canvas.locator("[data-symbol-selected]").waitFor();
  await canvas.press("Delete");
  await mark.waitFor({ state: "detached" });
  assert.equal((await save("smiles")).toString().trim(), "CC");
  await canvas.press("ControlOrMeta+z");
  await mark.waitFor();
  await screenshot(page, "moved-inline-doublet.png");

  for (const format of ["cdx", "cdxml", "svg"]) {
    const buffer = await save(format, true);
    await open({ name: `moved-inline-doublet.${format}`, mimeType: "application/octet-stream", buffer });
    await countBonds(1);
    await mark.waitFor();
    (await localCentre(mark.locator("circle"))).forEach((value, i) => near(value, moved[i], 0.001));
    assert.match((await save("smiles")).toString().trim(), /^(C\[CH2\]|\[CH2\]C)$/);
  }
  const native = new URL("../fixtures/native/moved-inline-doublet.cdxml", import.meta.url);
  await open({ name: "native-moved-inline-doublet.cdxml", mimeType: "application/xml", buffer: await readFile(native) });
  await countBonds(1);
  await mark.waitFor();
  const [nativeX, nativeY] = await localCentre(mark.locator("circle"));
  near(nativeX, 115.94, 0.001);
  near(nativeY, 58.2, 0.001);
  assert.match((await save("smiles")).toString().trim(), /^(C\[CH2\]|\[CH2\]C)$/);

  const sdf = new URL("../fixtures/transfer/written-radical-sites.sdf", import.meta.url);
  await open({ name: "radicals.sdf", mimeType: "application/octet-stream", buffer: await readFile(sdf) });
  await countBonds(2);
  await inline.nth(1).waitFor();
  const originalSdfBonds = await lineGeometry(canvas);
  const sdfLabel = await labelPositions();
  await startDrag(inline.first());
  await page.mouse.up();
  await inline.nth(1).waitFor({ state: "detached" });
  assert.deepEqual(await labelPositions(), sdfLabel);
  assert.deepEqual(await lineGeometry(canvas), originalSdfBonds);
  assert.equal((await save("smiles")).toString().trim(), "C[18O].C[NH]");
});

test("drag existing chemical symbols without moving their atoms", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  const choose = async name => {
    await tools.getByLabel("Charges, radicals and lone pairs", { exact: true }).click();
    await tools.getByRole("button", { name, exact: true }).click();
  };
  const mark = name => canvas.locator(`[data-chemical-symbol="${name}"]`);
  const centre = item => item.evaluate(element => {
    const box = element.getBBox();
    const point = new DOMPoint(box.x + box.width / 2, box.y + box.height / 2).matrixTransform(element.getScreenCTM());
    return [point.x, point.y];
  });
  const waitForCentre = (symbol, point) => page.waitForFunction(({ symbol, point }) => {
    const el = document.querySelector(`svg.canvas [data-chemical-symbol="${symbol}"]`);
    if (!el) return false;
    const box = el.getBBox();
    const p = new DOMPoint(box.x + box.width / 2, box.y + box.height / 2).matrixTransform(el.getScreenCTM());
    return Math.hypot(p.x - point[0], p.y - point[1]) < 0.8;
  }, { symbol, point });
  await tool("Bond");
  for (const x of [250, 530, 810]) await drag([x, 280], [x + 36, 280]);
  await countBonds(3);
  await tool("Oxygen (O)");
  for (const x of [286, 846]) await click(x, 280);
  await choose("Increase formal charge with circled plus");
  await click(286, 280);
  await choose("Toggle free radical on atom");
  await click(566, 280);
  await choose("Increase formal charge");
  await click(846, 280);
  await choose("Add a lone pair on atom");
  await drag([286, 280], [286, 224]);
  await tool("Select");
  const originalBonds = await lineGeometry(canvas);
  const circle = mark("circle-plus");
  const start = await centre(circle);
  await page.mouse.move(...start);
  await canvas.locator("[data-symbol-hover]").waitFor();
  assert.equal(await canvas.evaluate(node => getComputedStyle(node).cursor), "grab");
  await page.mouse.down();
  await page.mouse.move(start[0] - 8, start[1] - 8, { steps: 4 });
  await waitForCentre("circle-plus", [start[0] - 8, start[1] - 8]);
  await page.keyboard.press("Escape");
  await page.mouse.up();
  await waitForCentre("circle-plus", start);
  await page.mouse.move(...start);
  await page.mouse.down();
  await page.mouse.move(start[0] - 4, start[1] - 9, { steps: 4 });
  await page.keyboard.down("Shift");
  await page.mouse.up();
  await page.keyboard.up("Shift");
  await waitForCentre("circle-plus", [start[0], start[1] - 9]);
  await canvas.press("Control+z");
  await waitForCentre("circle-plus", start);
  await canvas.press("Control+Shift+z");
  await waitForCentre("circle-plus", [start[0], start[1] - 9]);

  const lonePair = mark("lone-pair");
  const pairStart = await centre(lonePair);
  const separation = () => lonePair.locator("circle").evaluateAll(dots => [
    dots[1].cx.baseVal.value - dots[0].cx.baseVal.value, dots[1].cy.baseVal.value - dots[0].cy.baseVal.value,
  ]);
  const originalSeparation = await separation();
  const pairMoved = [pairStart[0] - 8, pairStart[1] - 33];
  await page.mouse.move(...pairStart);
  await page.mouse.down();
  await page.mouse.move(...pairMoved, { steps: 4 });
  await page.mouse.up();
  await waitForCentre("lone-pair", pairMoved);
  const turned = await separation();
  near(Math.hypot(...turned), Math.hypot(...originalSeparation));
  assert.ok(Math.abs(turned[1] - originalSeparation[1]) > 0.15);
  const removePair = page.getByRole("button", { name: "Remove lone pair", exact: true });
  await removePair.click();
  await lonePair.waitFor({ state: "detached" });
  await canvas.press("Control+z");
  await waitForCentre("lone-pair", pairMoved);
  await page.mouse.click(...pairMoved);
  await canvas.locator("[data-symbol-selected]").waitFor();
  await canvas.press("Delete");
  await lonePair.waitFor({ state: "detached" });
  await canvas.press("Control+z");
  await waitForCentre("lone-pair", pairMoved);

  const radical = mark("electron");
  const dotStart = await centre(radical);
  await page.mouse.move(...dotStart);
  await page.mouse.down();
  await page.mouse.move(dotStart[0] - 11, dotStart[1] - 25, { steps: 4 });
  await page.mouse.up();
  await waitForCentre("electron", [dotStart[0] - 11, dotStart[1] - 25]);
  const charge = canvas.getByText("+", { exact: true });
  const plusStart = await centre(charge);
  await page.mouse.move(...plusStart);
  await page.mouse.down();
  await page.mouse.move(plusStart[0] + 8, plusStart[1] - 18, { steps: 4 });
  await page.mouse.up();
  await charge.waitFor({ state: "detached" });
  const plus = mark("plus");
  near((await centre(plus))[1], plusStart[1] - 18, 3);
  const finalBonds = await lineGeometry(canvas);
  finalBonds.forEach((bond, i) => bond.forEach((value, j) => near(value, originalBonds[i][j], 0.2)));

  const file = tools.getByText("File", { exact: true });
  const marks = [circle, lonePair, radical, plus];
  const relative = async () => {
    const geometry = await lineGeometry(canvas);
    return Promise.all(marks.map((item, index) => item.evaluate((el, origin) => {
      const box = el.getBBox();
      return [box.x + box.width / 2 - origin[0], box.y + box.height / 2 - origin[1]];
    }, geometry[[0, 0, 1, 2][index]].slice(2))));
  };
  for (const format of ["cdxml", "cdx"]) {
    const offsets = await relative();
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const buffer = await readFile(await download.path());
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles({
      name: `shifted-annotations.${format}`, mimeType: "application/octet-stream", buffer,
    });
    await countBonds(3);
    await Promise.all(marks.map(item => item.waitFor()));
    const reopened = await relative();
    reopened.forEach((point, i) => point.forEach((value, j) => near(value, offsets[i][j], 0.2)));
  }
});

test("drag a lone pair around an atom and continue with a command plan", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  const pair = canvas.locator('[data-chemical-symbol="lone-pair"]');
  const electron = canvas.locator('[data-chemical-symbol="electron"]');
  const circle = canvas.locator('[data-chemical-symbol="circle-plus"]');
  const minus = canvas.locator('[data-chemical-symbol="circle-minus"]');
  const drawer = tools.getByLabel("Charges, radicals and lone pairs", { exact: true });
  const atom = await point([336, 290]);
  const locatePair = () => pair.evaluate(mark => {
    const box = mark.getBBox();
    const point = new DOMPoint(box.x + box.width / 2, box.y + box.height / 2).matrixTransform(mark.getScreenCTM());
    return [point.x, point.y];
  });
  const waitForPairSide = above => page.waitForFunction(({ y, above }) => {
    const box = document.querySelector('svg.canvas [data-chemical-symbol="lone-pair"]')?.getBoundingClientRect();
    return box && (above ? box.bottom < y : box.top > y);
  }, { y: atom[1], above });
  async function aim(source, target) {
    await page.mouse.move(...source);
    await page.mouse.down();
    await page.mouse.move(...target, { steps: 5 });
  }

  await tool("Bond");
  await drag([300, 290], [336, 290]);
  await drag([660, 290], [696, 290]);
  await countBonds(2);
  await tool("Oxygen (O)");
  await click(336, 290);
  await drawer.click();
  await tools.getByRole("button", { name: "Add a lone pair on atom", exact: true }).click();
  await aim(atom, [atom[0], atom[1] - 40]);
  await pair.waitFor();
  assert.ok((await locatePair())[1] < atom[1]);
  await page.keyboard.press("Escape");
  await page.mouse.up();
  await pair.waitFor({ state: "detached" });

  await aim(atom, [atom[0], atom[1] - 40]);
  await pair.waitFor();
  await page.mouse.up();
  const above = await locatePair();
  near(above[0], atom[0], 0.5);
  await aim(above, [atom[0], atom[1] + 42]);
  await waitForPairSide(false);
  await page.mouse.move(...above);
  await waitForPairSide(true);
  await page.mouse.up();
  await pair.waitFor();
  await aim(above, [atom[0], atom[1] + 42]);
  await page.waitForFunction(y => {
    const mark = document.querySelector('svg.canvas [data-chemical-symbol="lone-pair"]');
    return mark?.getBoundingClientRect().top > y;
  }, atom[1]);
  await page.mouse.up();
  assert.equal(await pair.count(), 1);
  await canvas.press("Control+z");
  await waitForPairSide(true);
  const restored = await locatePair();
  near(restored[1], above[1], 0.5);
  await canvas.press("Control+Shift+z");
  await waitForPairSide(false);
  const below = await locatePair();
  assert.ok(below[1] > atom[1]);
  await page.mouse.click(...below);
  await page.getByRole("status").getByText("Use Select to remove a lone pair", { exact: true }).waitFor();
  await pair.waitFor();
  await tool("Select");
  await page.mouse.click(...below);
  await canvas.press("Delete");
  await pair.waitFor({ state: "detached" });
  await canvas.press("Control+z");
  await pair.waitFor();

  await tool("Select");
  await page.mouse.move(...await point([696, 290]));
  await canvas.press(".");
  await electron.waitFor();
  await canvas.press(".");
  await electron.waitFor({ state: "detached" });
  await canvas.press("Enter");
  const inspector = page.getByRole("dialog", { name: "Edit atom", exact: true });
  await inspector.getByRole("button", { name: "Atom properties", exact: true }).click();
  await inspector.getByRole("combobox", { name: /^Radical/ }).selectOption("2");
  await inspector.getByRole("textbox", { name: "Atom or label" }).press("Enter");
  await inspector.waitFor({ state: "detached" });
  await electron.waitFor();
  await canvas.press("Control+Shift+k");
  const commands = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = () => commands.getByLabel("Drawing snapshot").inputValue().then(JSON.parse);
  const before = await snapshot();
  const oxygen = before.nodes.find(node => node.elem === "O");
  const [x, y] = oxygen.pos;
  assert.equal(oxygen["chemical-symbols"][0].symbol, "lone-pair");
  assert.ok(oxygen["chemical-symbols"][0].offset[1] > 0);
  await commands.getByLabel("Command plan").fill(JSON.stringify({ version: 1, base: before.revision, commands: [
    { op: "lone-pair", id: oxygen.id, toward: [x, y - 40] },
    { op: "lone-pair", id: oxygen.id, toward: [x, y - 40] },
    { op: "adjust-charge", id: oxygen.id, delta: -1, circled: true },
    { op: "brackets", id: "pair", shape: "round", from: [x - 24, y - 20], to: [x + 23, y + 21] },
    { op: "overall-charge", pos: [x + 30, y - 20], charge: -1 },
    { op: "select", items: [["groups", "pair"]] },
  ] }));
  await commands.getByRole("button", { name: "Preview commands" }).click();
  await commands.getByRole("img", { name: "After commands" }).waitFor();
  await commands.getByRole("button", { name: "Apply commands" }).click();
  await minus.waitFor();
  const after = await snapshot();
  assert.equal(after.selection.length, 2);
  assert.equal(after.nodes.find(node => node.id === oxygen.id).charge, -1);
  await commands.getByRole("button", { name: "Close drawing commands" }).click();
  assert.equal(await pair.count(), 2);
  await canvas.press("Control+z");
  await minus.waitFor({ state: "detached" });
  assert.equal(await pair.count(), 1);
  await electron.waitFor();
  await canvas.press("Control+Shift+z");
  await minus.waitFor();
  await circle.waitFor({ state: "detached" });
  await screenshot(page, "lone-pair-co-drawing.png");

  for (const format of ["cdx", "cdxml", "smiles"]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `lone-pair-co-drawing.${format}`));
    if (format === "smiles") assert.equal((await readFile(await download.path(), "utf8")).trim(), "C[O-].[CH2]C");
  }
});

test("lone pairs stay tangent to the atom and keep their dot directions in native files", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const pairs = canvas.locator('[data-chemical-symbol="lone-pair"]');
  const geometry = () => pairs.evaluateAll(marks => marks.map(mark => Array.from(mark.querySelectorAll("circle"), dot =>
    [dot.cx.baseVal.value, dot.cy.baseVal.value, dot.r.baseVal.value])));
  const displacement = ([a, b]) => [b[0] - a[0], b[1] - a[1]];
  await tool("Bond");
  await drag([240, 255], [276, 255]);
  await drag([530, 255], [566, 255]);
  await countBonds(2);
  await tool("Oxygen (O)");
  await click(276, 255);
  await click(566, 255);
  await tools.getByLabel("Charges, radicals and lone pairs", { exact: true }).click();
  await tools.getByRole("button", { name: "Add a lone pair on atom", exact: true }).click();
  await click(276, 255);
  await pairs.first().waitFor();
  const horizontal = displacement((await geometry())[0]);
  near(horizontal[0], 3, 0.001);
  near(horizontal[1], 0, 0.001);
  await drag([566, 255], [606, 255]);
  await pairs.nth(1).waitFor();
  const vertical = displacement((await geometry())[1]);
  near(vertical[0], 0, 0.001);
  near(Math.abs(vertical[1]), 3, 0.001);
  await drag([566, 255], [532, 287]);
  await pairs.nth(2).waitFor();
  const authored = await geometry();
  const diagonal = displacement(authored[2]);
  assert.ok(Math.abs(diagonal[0]) > 1 && Math.abs(diagonal[1]) > 1);
  near(Math.hypot(...diagonal), 3, 0.001);
  for (const dots of authored) for (const dot of dots) near(dot[2], 3 / 4.5, 0.0001);
  await screenshot(page, "lone-pair-directions.png");

  const outputs = [];
  for (const format of ["cdxml", "cdx"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `lone-pair-directions.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    outputs.push({ name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) });
  }
  for (const output of outputs) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(output);
    await countBonds(2);
    await pairs.nth(2).waitFor();
    (await geometry()).forEach((dots, i) => dots.forEach((dot, j) =>
      dot.forEach((value, k) => near(value, authored[i][j][k], 0.001))));
  }
});

test("keep the fishhook barb flush with its shaft after reshaping", async t => {
  const { page, canvas, tools, drag } = await drawing(t);
  await arrowStyle(tools, "Fishhook arrow");
  await drag([340, 320], [500, 320]);
  const outline = canvas.locator('path[stroke="none"]:not([stroke-width])[d$="Z"]');
  const verifyStraight = async () => {
    const data = await outline.getAttribute("d");
    const points = pathPoints(data);
    assert.equal(points.length, 13);
    const [[x, y], , , [tipX, tipY], , , [wingX, wingY], , , [joinX, joinY], , , [endX, endY]] = points;
    near(tipY, y);
    near(joinY, endY);
    near(x, endX);
    assert.ok(wingY < joinY && endY < y && endX < joinX && wingX < tipX && joinX < tipX);
    return data;
  };
  const head = canvas.locator('path[stroke="none"][stroke-width="0.05"]');
  const verifyJoin = async () => {
    const { cross, offset, width, overlap } = await head.evaluate(barb => {
      const shaft = barb.previousElementSibling;
      const points = path => path.getAttribute("d").match(/-?\d+(?:\.\d+)?(?:e[+-]?\d+)?/gi).map(Number)
        .reduce((result, value, index, all) => index % 2 ? result : [...result, [value, all[index + 1]]], []);
      const tip = points(barb), line = points(shaft);
      const normalise = ([x, y], [a, b]) => {
        const length = Math.hypot(a - x, b - y);
        return [(a - x) / length, (b - y) / length];
      };
      const back = tip.at(-4), cap = line.at(-1);
      const [x, y] = normalise(back, tip.at(-1));
      const [a, b] = normalise(line.at(-2), cap);
      const dx = cap[0] - back[0], dy = cap[1] - back[1];
      return { cross: x * b - y * a, offset: Math.abs(x * dy - y * dx),
        width: Number(shaft.getAttribute("stroke-width")), overlap: x * dx + y * dy };
    });
    near(cross, 0);
    near(offset, width / 2);
    assert.ok(overlap > 0);
  };
  const handlePoint = name => canvas.locator(`[data-arrow-handle=":${name}"]`).evaluate(handle => {
    const p = new DOMPoint(handle.cx.baseVal.value, handle.cy.baseVal.value).matrixTransform(handle.getScreenCTM());
    return [p.x, p.y];
  });
  const moveBend = async to => {
    await page.mouse.move(...await handlePoint("bend"));
    await page.mouse.down();
    await page.mouse.move(...to, { steps: 6 });
    await page.mouse.up();
  };
  await verifyJoin();
  const [from, to] = await Promise.all([handlePoint("from"), handlePoint("to")]);
  const middle = from.map((value, i) => (value + to[i]) / 2);
  await moveBend(middle);
  const original = await verifyStraight();
  await moveBend([middle[0], middle[1] - 120]);
  await verifyJoin();
  await canvas.press("Control+z");
  assert.equal(await verifyStraight(), original);
  await screenshot(page, "joined-fishhook.png");
  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption("svg");
  const [file] = await Promise.all([page.waitForEvent("download"), tools.getByRole("button", { name: "Save SVG", exact: true }).click()]);
  const source = await readFile(await file.path(), "utf8");
  const svg = new DOMParser().parseFromString(source, "image/svg+xml");
  const paths = svg.getElementsByTagName("path");
  assert.equal(paths.length, 1);
  assert.equal(paths.item(0).getAttribute("d"), original);
  assert.equal(paths.item(0).getAttribute("stroke"), "none");
});

test("reopen a long shallow bend from CDX and CDXML", async t => {
  const { page, canvas, tools, tool, drag } = await drawing(t);
  await tool("Arrow");
  await drag([100, 250], [1100, 250]);
  const shaft = canvas.locator('path[fill="none"][stroke-width]');
  await shaft.waitFor({ state: "attached" });
  await canvas.click({ position: { x: 350, y: 250 } });
  const grab = await canvas.locator('[data-arrow-handle=":bend"]').evaluate(handle => {
    const p = new DOMPoint(handle.cx.baseVal.value, handle.cy.baseVal.value).matrixTransform(handle.getScreenCTM());
    return [p.x, p.y];
  });
  await page.mouse.move(...grab);
  await page.keyboard.down("Control");
  await page.mouse.down();
  await page.mouse.move(grab[0], grab[1] - 1);
  await page.mouse.up();
  await page.keyboard.up("Control");
  const size = () => shaft.evaluate(path => {
    const { width, height } = path.getBBox();
    return [width, height];
  });
  const original = await size();
  near(original[1], 0.4, 0.01);
  for (const format of ["cdxml", "cdx"]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const buffer = await readFile(await download.path());
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await shaft.waitFor({ state: "detached" });
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name: `long-bend.${format}`, mimeType: "application/octet-stream", buffer });
    await shaft.waitFor({ state: "visible" });
    (await size()).forEach((value, index) => near(value, original[index], 0.02));
  }
});

test("an attached mechanism arrow clears a label added after drawing", async t => {
  const { page, canvas, tools, tool, point, drag, countBonds } = await drawing(t);
  const target = [570, 249];
  await tool("Double bond");
  await drag([570, 285], target);
  await tool("Bond");
  await drag([570, 285], [539, 303]);
  await drag([570, 285], [601, 303]);
  await countBonds(3);
  const shaft = canvas.locator('path[fill="none"][stroke-width]');
  const path = () => shaft.getAttribute("d");
  const waitPath = d => page.waitForFunction(d =>
    document.querySelector('svg.canvas path[fill="none"][stroke-width]')?.getAttribute("d") === d, d);
  const tip = () => canvas.locator('[data-arrow-handle=":to"]').evaluate(handle => {
    const p = new DOMPoint(handle.cx.baseVal.value, handle.cy.baseVal.value).matrixTransform(handle.getScreenCTM());
    return [p.x, p.y];
  });
  const selectArrow = async () => {
    await tool("Select");
    await page.mouse.click(...await shaft.evaluate(path => {
      const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
      return [p.x, p.y];
    }));
  };

  await arrowStyle(tools, "Curved arrow");
  await drag([429, 235], target);
  await shaft.waitFor({state: "attached"});
  const original = await path();
  const before = await tip();
  await tool("Select");
  await page.mouse.move(...await point(target));
  await canvas.press("t");
  const formula = page.getByRole("textbox", {name: "Atom or label"});
  await formula.fill("¹⁸O");
  await canvas.locator("text").filter({hasText: /^18O$/}).waitFor();
  assert.notEqual(await path(), original);
  await formula.press("Escape");
  await waitPath(original);

  await page.mouse.move(...await point(target));
  await canvas.press("o");
  const oxygen = canvas.getByText("O", {exact: true});
  await oxygen.waitFor();
  await selectArrow();
  const box = await oxygen.boundingBox();
  const [x, y] = await tip();
  assert.ok(x < box.x - 0.5,
    `arrow endpoint ${x},${y} must clear the new oxygen label ${JSON.stringify(box)}`);
  assert.notDeepEqual([x, y], before);
  const fitted = await path();
  await canvas.press("Control+z");
  await waitPath(original);
  await oxygen.waitFor({state: "detached"});
  await canvas.press("Control+Shift+z");
  await waitPath(fitted);
  await oxygen.waitFor();
  await screenshot(page, "mechanism-label-reflow.png");

  const files = [];
  const file = tools.getByText("File", {exact: true});
  for (const format of ["cdx", "cdxml"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", {name: `Save ${format.toUpperCase()}`, exact: true}).click()]);
    const name = `mechanism-label-reflow.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    files.push({name, mimeType: "application/octet-stream", buffer: await readFile(await download.path())});
  }
  files.push({name: "mechanism-label-reflow-native.cdx", mimeType: "application/octet-stream",
    buffer: await readFile(new URL("../fixtures/native/mechanism-label-reflow.cdx", import.meta.url))});
  for (const drawingFile of files) {
    await file.click();
    await tools.getByRole("button", {name: "New drawing", exact: true}).click();
    await countBonds(0);
    await file.click();
    await tools.locator('input[type="file"]').setInputFiles(drawingFile);
    await countBonds(3);
    const reopened = await oxygen.boundingBox();
    await selectArrow();
    assert.ok((await tip())[0] < reopened.x - 0.5);
  }
  await file.click();
  await tools.getByLabel("Export format").selectOption("smiles");
  const [download] = await Promise.all([page.waitForEvent("download"),
    tools.getByRole("button", {name: "Save SMILES", exact: true}).click()]);
  assert.equal((await readFile(await download.path(), "utf8")).trim(), "CC(C)=O");
});

test("keep a mechanism arrow clear when transforming its labelled molecule", async t => {
  const { page, canvas, tools, tool, point, drag, countBonds } = await drawing(t);
  const oxygen = [560, 285];
  const carbon = [596, 285];
  const label = canvas.locator("text").filter({ hasText: /^18O$/ });
  const head = canvas.locator('path[stroke-width][fill]:not([fill="none"])');
  const tip = () => head.evaluate(path => {
    const p = path.getPointAtLength(0).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  const geometry = () => head.getAttribute("d");
  const tail = () => canvas.locator('path[fill="none"][stroke-width]').evaluate(path => {
    const p = path.getPointAtLength(0);
    return [p.x, p.y];
  });
  const waitForHead = d => page.waitForFunction(d =>
    document.querySelector('svg.canvas path[stroke-width][fill]:not([fill="none"])')?.getAttribute("d") === d, d);
  const checkClearance = async () => {
    const box = await label.boundingBox();
    const [x, y] = await tip();
    assert.ok(x < box.x + 4, `arrow tip ${x},${y} must clear isotope label at ${JSON.stringify(box)}`);
    return box.x - x;
  };

  await tool("Double bond");
  await drag(carbon, oxygen);
  await tool("Bond");
  await drag(carbon, [614, 254]);
  await drag(carbon, [614, 316]);
  await countBonds(3);
  await tool("Select");
  await page.mouse.move(...await point(oxygen));
  await canvas.press("t");
  const formula = page.getByRole("textbox", { name: "Atom or label" });
  await formula.fill("¹⁸O");
  await formula.press("Enter");
  await label.waitFor();
  await arrowStyle(tools, "Curved arrow");
  await page.getByRole("slider", { name: "New arrow bend" }).fill("5");
  await page.mouse.move(...await point([406, 285]));
  await page.mouse.down();
  await page.mouse.move(...await point(oxygen));
  await canvas.locator("[data-curve-contact]").waitFor();
  await page.mouse.up();
  await head.waitFor();
  await checkClearance();
  const original = await geometry();
  const freeEnd = await tail();
  const originalBonds = await lineGeometry(canvas);
  if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) await saveChainFixture(page, tools, "mechanism-before-scale", "cdxml");

  const dialog = page.getByRole("dialog", { name: "Transform selection", exact: true });
  const openTransform = async () => {
    await tool("Select");
    await page.mouse.dblclick(...await point(carbon));
    await canvas.press("Shift+d");
    await dialog.waitFor();
  };
  const waitForDifferentHead = () => page.waitForFunction(d =>
    document.querySelector('svg.canvas path[stroke-width][fill]:not([fill="none"])')?.getAttribute("d") !== d, original);
  const scaled = async () => {
    await openTransform();
    await dialog.getByLabel("Scale (%)").fill("35");
    await page.waitForFunction(() => {
      const lines = [...document.querySelectorAll("svg.canvas [data-bond] line")];
      return lines.length >= 2 && lines.every(line => line.getTotalLength() < 6);
    });
    return geometry();
  };
  const preview = await scaled();
  assert.notEqual(preview, original);
  await checkClearance();
  (await tail()).forEach((value, i) => near(value, freeEnd[i], 0.0001));
  await dialog.getByRole("button", { name: "Cancel" }).click();
  await waitForHead(original);
  assert.deepEqual(await lineGeometry(canvas), originalBonds);

  await openTransform();
  await dialog.getByLabel("Scale (%)").fill("200");
  await waitForDifferentHead();
  const gap = await checkClearance();
  assert.ok(gap < 8, `enlarging opened a ${gap}px gap at the attachment`);
  await dialog.getByRole("button", { name: "Cancel" }).click();
  await waitForHead(original);

  await openTransform();
  await dialog.getByLabel("Rotation (°)").fill("180");
  await waitForDifferentHead();
  await checkClearance();
  (await tail()).forEach((value, i) => near(value, freeEnd[i], 0.0001));
  await dialog.getByRole("button", { name: "Cancel" }).click();
  await waitForHead(original);

  assert.equal(await scaled(), preview);
  await dialog.getByRole("button", { name: "Apply" }).click();
  await waitForHead(preview);
  await canvas.press("ControlOrMeta+z");
  await waitForHead(original);
  await canvas.press("ControlOrMeta+Shift+z");
  await waitForHead(preview);
  await checkClearance();
  await screenshot(page, "scaled-mechanism-attachment.png");

  const file = tools.getByText("File", { exact: true });
  for (const format of ["svg", "cdx", "cdxml"]) {
    const saved = await saveChainFixture(page, tools, "scaled-mechanism-attachment", format);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(saved);
    await page.getByRole("status").getByText(`Opened ${saved.name}`, { exact: false }).waitFor();
    await countBonds(3);
    await checkClearance();
    assert.equal((await saveChainFixture(page, tools, "scaled-mechanism-attachment", "smiles")).buffer.toString().trim(), "CC(C)=[18O]");
  }
});

test("transform a mechanism arrow with both isotope-labelled molecules", async t => {
  const { page, canvas, tools, tool, point, drag, countBonds } = await drawing(t);
  const left = [375, 304], right = [568, 313];
  const shaft = canvas.locator('path[fill="none"][stroke-width]');
  const head = canvas.locator('path[stroke-width][fill]:not([fill="none"])');
  const firstLabel = canvas.locator("text").filter({ hasText: /^18O$/ });
  const secondLabel = canvas.locator("text").filter({ hasText: /^17O$/ });
  const endpoint = (path, screen) => path.evaluate((path, screen) => {
    const p = path.getPointAtLength(0);
    const { x, y } = screen ? p.matrixTransform(path.getScreenCTM()) : p;
    return [x, y];
  }, screen);
  const ends = (screen = false) => Promise.all([endpoint(shaft, screen), endpoint(head, screen)]);
  const checkSpacing = async () => {
    const [[x1], [x2]] = await ends(true);
    const leftBox = await firstLabel.boundingBox();
    const rightBox = await secondLabel.boundingBox();
    assert.ok(x1 > leftBox.x + leftBox.width - 4, `the tail at ${x1} runs into the left label`);
    assert.ok(x2 < rightBox.x + 4, `the tip at ${x2} runs into the right label`);
    assert.ok(x2 - x1 > 12, "there is visible shaft between the labels");
  };
  const path = () => shaft.getAttribute("d");
  const waitPath = d => page.waitForFunction(d =>
    document.querySelector('svg.canvas path[fill="none"][stroke-width]')?.getAttribute("d") === d, d);

  await tool("Double bond");
  await drag([339, 304], left);
  await drag([604, 313], right);
  await countBonds(2);
  await tool("Select");
  for (const [at, text, label] of [[left, "¹⁸O", firstLabel], [right, "¹⁷O", secondLabel]]) {
    await page.mouse.move(...await point(at));
    await canvas.press("t");
    const formula = page.getByRole("textbox", { name: "Atom or label" });
    await formula.fill(text);
    await formula.press("Enter");
    await formula.waitFor({ state: "detached" });
    await label.waitFor();
  }
  await arrowStyle(tools, "Curved arrow");
  await page.getByRole("slider", { name: "New arrow bend" }).fill("-12");
  await page.mouse.move(...await point(left));
  await page.mouse.down();
  await page.mouse.move(...await point(right), { steps: 4 });
  await canvas.locator("[data-curve-contact]").nth(1).waitFor();
  await page.mouse.up();
  await checkSpacing();
  const original = await path();
  const initialEnds = await ends();
  if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) await saveChainFixture(page, tools, "two-attachments-before", "cdxml");

  await tool("Select");
  const dialog = page.getByRole("dialog", { name: "Transform selection", exact: true });
  const crowded = "Leave more space between the attached mechanism arrow ends";
  await canvas.press("ControlOrMeta+a");
  await canvas.press("Shift+d");
  await dialog.getByLabel("Scale (%)").fill("2");
  await dialog.getByRole("alert").getByText(crowded, { exact: true }).waitFor();
  assert.ok(await dialog.getByRole("button", { name: "Apply" }).isDisabled());
  await waitPath(original);
  await dialog.getByLabel("Scale (%)").press("Enter");
  await dialog.waitFor();
  await dialog.getByLabel("Scale (%)").fill("55");
  await dialog.getByRole("alert").waitFor({ state: "detached" });
  assert.ok(await dialog.getByRole("button", { name: "Apply" }).isEnabled());
  await checkSpacing();
  await dialog.getByRole("button", { name: "Cancel" }).click();
  await waitPath(original);

  const gripCentre = async id => {
    const { x, y, width, height } = await canvas.locator(`[data-transform-handle="${id}"]`).boundingBox();
    return [x + width / 2, y + height / 2];
  };
  const corner = await gripCentre(2);
  const opposite = await gripCentre(0);
  const gripAt = factor => opposite.map((value, i) => value + factor * (corner[i] - value));
  const blockedDrag = page.getByRole("status").getByText(crowded, { exact: true });
  await page.mouse.move(...corner);
  await page.mouse.down();
  await page.mouse.move(...gripAt(0.04));
  await blockedDrag.waitFor();
  await waitPath(original);
  await page.mouse.move(...gripAt(0.7));
  await blockedDrag.waitFor({ state: "detached" });
  await checkSpacing();
  assert.notEqual(await path(), original);
  await page.mouse.move(...gripAt(0.04));
  await blockedDrag.waitFor();
  await page.mouse.up();
  await waitPath(original);

  const leftScreen = await point(left);
  const fixedTip = (await ends(true))[1];
  const towardTip = factor => leftScreen.map((value, i) => value + factor * (fixedTip[i] - value));
  await page.mouse.dblclick(...leftScreen);
  await blockedDrag.waitFor({ state: "detached" });
  await page.mouse.move(...leftScreen);
  await page.mouse.down();
  await page.mouse.move(...towardTip(1));
  await screenshot(page, "mechanism-crowded-drag.png");
  await blockedDrag.waitFor();
  await waitPath(original);
  await page.mouse.move(...towardTip(0.5));
  await blockedDrag.waitFor({ state: "detached" });
  await checkSpacing();
  assert.notEqual(await path(), original);
  (await ends())[1].forEach((value, i) => near(value, initialEnds[1][i], 0.0001));
  await page.mouse.move(fixedTip[0] + 110, fixedTip[1] + 45);
  await page.waitForFunction(x => {
    const head = document.querySelector('svg.canvas path[stroke-width][fill]:not([fill="none"])');
    return head?.getPointAtLength(0).matrixTransform(head.getScreenCTM()).x > x;
  }, fixedTip[0] + 15);
  const [[tailAcross], [tipAcross]] = await ends(true);
  const fixedLabel = await secondLabel.boundingBox();
  assert.ok(tipAcross > fixedLabel.x + fixedLabel.width - 4 && tailAcross - tipAcross > 12,
    "the arrow approaches the stationary label from the clear side after crossing it");
  await screenshot(page, "mechanism-move-across-attachment.png");
  await page.mouse.move(...towardTip(1));
  await blockedDrag.waitFor();
  await page.mouse.up();
  await waitPath(original);

  const scale = async () => {
    await canvas.press("ControlOrMeta+a");
    await canvas.press("Shift+d");
    await dialog.getByLabel("Scale (%)").fill("55");
    await page.waitForFunction(d =>
      document.querySelector('svg.canvas path[fill="none"][stroke-width]')?.getAttribute("d") !== d, original);
    await checkSpacing();
    return path();
  };
  const scaled = await scale();
  const scaledEnds = await ends();
  assert.notDeepEqual(scaledEnds[0], initialEnds[0]);
  assert.notDeepEqual(scaledEnds[1], initialEnds[1]);
  await dialog.getByRole("button", { name: "Cancel" }).click();
  await waitPath(original);
  assert.equal(await scale(), scaled);
  await dialog.getByRole("button", { name: "Apply" }).click();
  await waitPath(scaled);
  await canvas.press("ControlOrMeta+z");
  await waitPath(original);
  await canvas.press("ControlOrMeta+Shift+z");
  await waitPath(scaled);
  await screenshot(page, "two-attachments-after-scaling.png");

  const file = tools.getByText("File", { exact: true });
  for (const format of ["svg", "cdx", "cdxml"]) {
    const saved = await saveChainFixture(page, tools, "scaled-two-attachments", format);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(saved);
    await page.getByRole("status").getByText(`Opened ${saved.name}`, { exact: false }).waitFor();
    await countBonds(2);
    await checkSpacing();
    (await ends()).flat().forEach((value, i) => near(value, scaledEnds.flat()[i], 0.007));
    const [beforeTail, beforeTip] = await ends();
    const a = await firstLabel.boundingBox();
    const x = a.x + a.width / 2, y = a.y + a.height / 2;
    await page.mouse.dblclick(x, y);
    await page.mouse.move(x, y);
    await page.mouse.down();
    await page.mouse.move(x - 65, y + 8, { steps: 4 });
    await page.mouse.up();
    const [afterTail, afterTip] = await ends();
    assert.ok(afterTail[0] < beforeTail[0] - 4, "the tail is still attached after reopening");
    afterTip.forEach((value, i) => near(value, beforeTip[i], 0.0001));
    await canvas.press("ControlOrMeta+z");
    const smiles = await saveChainFixture(page, tools, "scaled-two-attachments", "smiles");
    assert.equal(smiles.buffer.toString().trim(), "C=[17O].C=[18O]");
  }
});

test("attach a mechanism arrow to one lone pair and move it with the dots", async t => {
  const { page, canvas, tools, tool, point, drag, countBonds } = await drawing(t);
  const donor = [376, 268], acceptor = [570, 278];
  await tool("Bond");
  await drag([340, 268], donor);
  await countBonds(1);
  await page.mouse.move(...await point(donor));
  await canvas.press("o");
  await tool("Double bond");
  await drag(acceptor, [570, 242]);
  await countBonds(2);
  await page.mouse.move(...await point([570, 242]));
  await canvas.press("o");

  const pairs = canvas.locator('[data-chemical-symbol="lone-pair"]');
  const upperPair = pairs.first();
  const shaft = canvas.locator('path[fill="none"][stroke-width]');
  const pairPoint = (mark, index) => mark.evaluate((group, index) => {
    const dots = [...group.querySelectorAll("circle")];
    const coords = dots.map(dot => [dot.cx.baseVal.value, dot.cy.baseVal.value]);
    const [x, y] = index === null ? coords[0].map((v, i) => (v + coords[1][i]) / 2) : coords[index];
    const p = new DOMPoint(x, y).matrixTransform(group.getScreenCTM());
    return [p.x, p.y];
  }, index);
  const choosePair = async () => {
    await tools.getByLabel("Charges, radicals and lone pairs", { exact: true }).click();
    await tools.getByRole("button", { name: "Add a lone pair on atom", exact: true }).click();
  };
  const move = async (from, to) => {
    await page.mouse.move(...from);
    await page.mouse.down();
    await page.mouse.move(...to, { steps: 4 });
    await page.mouse.up();
  };
  const path = () => shaft.getAttribute("d");
  const awaitPath = expected => page.waitForFunction(d =>
    document.querySelector('svg.canvas path[fill="none"][stroke-width]')?.getAttribute("d") === d, expected);

  await choosePair();
  await drag(donor, [donor[0], donor[1] - 44]);
  await upperPair.waitFor();
  await drag(donor, [donor[0], donor[1] + 44]);
  await pairs.nth(1).waitFor();
  await arrowStyle(tools, "Curved arrow");
  const source = await pairPoint(upperPair, 1);
  await page.mouse.move(...source);
  const ready = canvas.locator("[data-curve-start]");
  await ready.waitFor();
  assert.equal(await ready.getAttribute("data-curve-start"), "lone-pair");
  await move(source, await point(acceptor));
  await shaft.waitFor();
  const original = await path();
  const tail = await shaft.evaluate(p => {
    const start = p.getPointAtLength(0).matrixTransform(p.getScreenCTM());
    return [start.x, start.y];
  });
  const centre = await pairPoint(upperPair, null);
  const gap = Math.hypot(tail[0] - centre[0], tail[1] - centre[1]);
  assert.ok(gap > 3 && gap < 15, `Unexpected tail clearance ${gap}px`);
  await tool("Select");
  await page.mouse.click(...await pairPoint(pairs.nth(1), null));
  await canvas.press("Delete");
  await pairs.nth(1).waitFor({ state: "detached" });
  await awaitPath(original);
  await choosePair();
  await page.mouse.move(...centre);
  await page.mouse.down();
  await page.mouse.move(...await point([donor[0] + 48, donor[1] - 32]), { steps: 4 });
  await page.waitForFunction(before =>
    document.querySelector('svg.canvas path[fill="none"][stroke-width]')?.getAttribute("d") !== before, original);
  const moved = await path();
  await page.mouse.up();
  await awaitPath(moved);
  await canvas.press("ControlOrMeta+z");
  await awaitPath(original);
  await canvas.press("ControlOrMeta+Shift+z");
  await awaitPath(moved);
  await screenshot(page, "lone-pair-arrow-after-move.png");

  const saved = [];
  const file = tools.getByText("File", { exact: true });
  for (const format of ["cdxml", "cdx"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `lone-pair-arrow.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    saved.push({ name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) });
  }
  for (const format of ["cdxml", "cdx"]) {
    saved.push({ name: `native-lone-pair-arrow.${format}`, mimeType: "application/octet-stream",
      buffer: await readFile(new URL(`../fixtures/native/lone-pair-arrow.${format}`, import.meta.url)) });
  }
  for (const drawingFile of saved) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator('input[type="file"]').setInputFiles(drawingFile);
    await countBonds(2);
    await upperPair.waitFor();
    await shaft.waitFor();
    const prior = await path();
    const [x, y] = await pairPoint(upperPair, null);
    await tool("Select");
    await move([x, y], [x - 55, y - 24]);
    assert.notEqual(await path(), prior);
    await canvas.press("ControlOrMeta+z");
    await awaitPath(prior);
    await page.mouse.click(...await pairPoint(upperPair, null));
    await canvas.press("Delete");
    await upperPair.waitFor({ state: "detached" });
    await awaitPath(prior);
  }
});

test("keep an attached lone pair in place when dragging it would crowd the arrow", async t => {
  const { page, canvas, tools, tool, point, drag, countBonds } = await drawing(t);
  const donor = [439, 305];
  const marks = canvas.locator('[data-chemical-symbol="lone-pair"]');
  const shaft = canvas.locator('path[fill="none"][stroke-width]');
  const centre = mark => mark.evaluate(node => {
    const { x, y, width, height } = node.getBBox();
    const p = new DOMPoint(x + width / 2, y + height / 2).matrixTransform(node.getScreenCTM());
    return [p.x, p.y];
  });
  const choosePair = async () => {
    await tools.getByLabel("Charges, radicals and lone pairs", { exact: true }).click();
    await tool("Add a lone pair on atom");
  };
  const move = async (from, to) => {
    await page.mouse.move(...from);
    await page.mouse.down();
    await page.mouse.move(...to, { steps: 4 });
  };
  const path = () => shaft.getAttribute("d");
  const waitPath = d => page.waitForFunction(d =>
    document.querySelector('svg.canvas path[fill="none"][stroke-width]')?.getAttribute("d") === d, d);

  await tool("Bond");
  await drag([403, 305], donor);
  await countBonds(1);
  await page.mouse.move(...await point(donor));
  await canvas.press("o");
  await choosePair();
  await drag(donor, [donor[0], donor[1] - 45]);
  await drag(donor, [donor[0], donor[1] + 45]);
  await marks.nth(1).waitFor();
  await tool("Select");
  const [lowerX, lowerY] = await centre(marks.nth(1));
  await page.mouse.click(lowerX, lowerY);
  await canvas.press("Delete");
  await marks.nth(1).waitFor({ state: "detached" });
  const lower = await canvas.evaluate((canvas, [x,y]) => {
    const box = canvas.getBoundingClientRect();
    return [x - box.x, y - box.y];
  }, [lowerX, lowerY]);
  await arrowStyle(tools, "Curved arrow");
  await page.getByRole("slider", { name: "New arrow bend" }).fill("-22");
  await move(await centre(marks.first()), await point(lower));
  await canvas.locator('[data-curve-contact="true"]').first().waitFor();
  await page.mouse.up();
  await shaft.waitFor();
  await tool("Select");
  const original = await path();
  if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) await saveChainFixture(page, tools, "crowded-pair-before", "cdxml");
  const upper = await centre(marks.first());
  const crowded = page.getByRole("status").getByText("Leave more space between the attached mechanism arrow ends", { exact: true });
  await move(upper, await point(lower));
  await crowded.waitFor();
  await waitPath(original);
  assert.deepEqual(await centre(marks.first()), upper);
  await page.mouse.move(upper[0] + 40, upper[1] - 12);
  await crowded.waitFor({ state: "detached" });
  assert.notEqual(await path(), original);
  await page.mouse.move(...await point(lower));
  await crowded.waitFor();
  await page.mouse.up();
  await waitPath(original);
  assert.deepEqual(await centre(marks.first()), upper);

  await choosePair();
  await move(await centre(marks.first()), await point([donor[0] + 46, donor[1] - 36]));
  await crowded.waitFor({ state: "detached" });
  assert.notEqual(await path(), original);
  await page.mouse.move(...await point(lower));
  await crowded.waitFor();
  await waitPath(original);
  await page.mouse.up();
  await waitPath(original);

  await tool("Select");
  await move(await centre(marks.first()), await point([donor[0] + 40, donor[1] - 35]));
  await crowded.waitFor({ state: "detached" });
  const moved = await path();
  assert.notEqual(moved, original);
  await page.mouse.up();
  await canvas.press("ControlOrMeta+z");
  await waitPath(original);
  await canvas.press("ControlOrMeta+Shift+z");
  await waitPath(moved);
  await screenshot(page, "crowded-pair-recovered.png");
});

test("erase electron marks in a mechanism without erasing their atom or moving the arrow", async t => {
  const { page, canvas, tools, tool, point, drag, countBonds } = await drawing(t);
  const donor = [376, 268], acceptor = [570, 278];
  await tool("Bond");
  await drag([340, 268], donor);
  await countBonds(1);
  await page.mouse.move(...await point(donor));
  await canvas.press("o");
  await canvas.press("-");
  await tool("Double bond");
  await drag(acceptor, [570, 242]);
  await countBonds(2);
  await page.mouse.move(...await point([570, 242]));
  await canvas.press("o");
  await tool("Bond");
  await drag(acceptor, [601, 296]);
  await drag(acceptor, [539, 296]);
  await countBonds(4);

  const pairs = canvas.locator('[data-chemical-symbol="lone-pair"]');
  const charge = canvas.locator('[data-chemical-symbol="circle-minus"]');
  const shaft = canvas.locator('path[fill="none"][stroke-width]:not([data-erase-target] *)');
  const centre = mark => mark.evaluate(el => {
    const box = el.getBBox();
    const p = new DOMPoint(box.x + box.width / 2, box.y + box.height / 2).matrixTransform(el.getScreenCTM());
    return [p.x, p.y];
  });
  await tools.getByLabel("Charges, radicals and lone pairs", { exact: true }).click();
  await tool("Add a lone pair on atom");
  await drag(donor, [donor[0], donor[1] - 40]);
  await drag(donor, [donor[0], donor[1] + 40]);
  await pairs.nth(1).waitFor();
  const [upper, lower] = await Promise.all([centre(pairs.first()), centre(pairs.nth(1))]);
  await arrowStyle(tools, "Curved arrow");
  await page.mouse.move(...upper);
  await canvas.locator('[data-curve-start="lone-pair"]').waitFor();
  const head = canvas.locator('path[fill="#000000"][d$=" Z"]');
  const overlappingSamples = () => head.evaluate(path => {
    const { x, y, width, height } = path.getBBox();
    const strokes = Array.from(path.ownerSVGElement.querySelectorAll("[data-bond] line"));
    let hits = 0;
    for (let dy = 0; dy < height; dy += 0.1) {
      for (let dx = 0; dx < width; dx += 0.1) {
        const sample = new DOMPoint(x + dx, y + dy);
        if (path.isPointInFill(sample) && strokes.some(line => line.isPointInStroke(sample))) hits++;
      }
    }
    return hits;
  });
  await page.mouse.down();
  await page.mouse.move(...await point(acceptor), { steps: 4 });
  assert.equal(await overlappingSamples(), 0, "The preview head should clear the substituent strokes");
  const previewShaft = await shaft.getAttribute("d");
  await page.mouse.up();
  const original = await shaft.getAttribute("d");
  assert.equal(original, previewShaft);
  const geometry = await lineGeometry(canvas);

  await tool("Eraser");
  await page.mouse.move(...upper);
  await page.mouse.click(...upper);
  await pairs.nth(1).waitFor({ state: "detached" });
  assert.deepEqual(await lineGeometry(canvas), geometry);
  assert.equal(await shaft.getAttribute("d"), original);
  assert.equal(await charge.count(), 1);
  await canvas.press("ControlOrMeta+z");
  await pairs.nth(1).waitFor();
  await page.mouse.move(...upper);
  await canvas.locator('[data-erase-target="lone-pair"][stroke="#B53D36"]').waitFor();
  await screenshot(page, "eraser-lone-pair-target.png");

  // Pass around the label and touch both pairs in the same stroke.
  const sweep = async () => {
    await page.mouse.move(...upper);
    await page.mouse.down();
    await page.mouse.move(upper[0], upper[1] - 22);
    await page.mouse.move(upper[0] - 61, upper[1] - 22);
    await page.mouse.move(lower[0] - 61, lower[1] + 22);
    await page.mouse.move(lower[0], lower[1] + 22);
    await page.mouse.move(...lower);
    await pairs.first().waitFor({ state: "detached" });
    assert.deepEqual(await lineGeometry(canvas), geometry);
    assert.equal(await shaft.getAttribute("d"), original);
  };
  await sweep();
  await canvas.press("Escape");
  await page.mouse.up();
  await pairs.nth(1).waitFor();
  await sweep();
  await page.mouse.up();
  await canvas.press("ControlOrMeta+z");
  await pairs.nth(1).waitFor();
  await canvas.press("ControlOrMeta+Shift+z");
  await pairs.first().waitFor({ state: "detached" });
  assert.equal(await shaft.getAttribute("d"), original);
  await screenshot(page, "eraser-lone-pair-result.png");

  await page.mouse.move(...await centre(charge));
  await canvas.locator('[data-erase-target="circle-minus"]').waitFor();
  await page.mouse.click(...await centre(charge));
  await charge.waitFor({ state: "detached" });
  await canvas.getByText("OH", { exact: true }).waitFor();
  assert.equal(await shaft.getAttribute("d"), original);
  await canvas.press("ControlOrMeta+z");
  await charge.waitFor();

  const file = tools.getByText("File", { exact: true });
  for (const format of ["cdx", "cdxml"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const name = `erased-mechanism.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator('input[type="file"]').setInputFiles({
      name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()),
    });
    await countBonds(4);
    await charge.waitFor();
    await shaft.waitFor();
    assert.equal(await overlappingSamples(), 0, `The ${format} arrowhead should clear the substituent strokes`);
    assert.equal(await pairs.count(), 0);
  }
});

test("preview a two-arrow mechanism from commands and continue editing by hand", async t => {
  const { page, canvas, tools, tool, drag, countBonds } = await drawing(t);
  const commands = JSON.parse(await readFile(new URL("../../.agents/skills/molsketch-drawing/references/mechanism.json", import.meta.url)));
  const panel = page.getByRole("dialog", { name: "Drawing commands" });
  const current = () => panel.getByLabel("Drawing snapshot").inputValue().then(JSON.parse);
  const plan = panel.getByLabel("Command plan");
  const pairs = canvas.locator('[data-chemical-symbol="lone-pair"]');
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const paths = () => shafts.evaluateAll(elements => elements.map(path => path.getAttribute("d")));
  const awaitPaths = expected => page.waitForFunction(paths => {
    const actual = [...document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]')].map(path => path.getAttribute("d"));
    return JSON.stringify(actual) === JSON.stringify(paths);
  }, expected);

  await tool("Bond");
  await drag([380, 300], [416, 300]);
  await countBonds(1);
  await tool("Select");
  await canvas.press("ControlOrMeta+a");
  await canvas.press("Control+Shift+k");
  const before = await current();
  assert.equal(before.selection.length, 3);
  await plan.fill(JSON.stringify({ version: 1, base: before.revision, commands }));
  await panel.getByRole("button", { name: "Preview commands" }).click();
  await panel.getByRole("img", { name: "After commands" }).waitFor();
  await panel.getByText("Preview snapshot", { exact: true }).click();
  const preview = JSON.parse(await panel.getByLabel("Preview snapshot").inputValue());
  const firstArrow = preview.objects[0];
  const donor = preview.nodes.find(node => node.charge === -1);
  assert.deepEqual(firstArrow.anchors.from, { item: ["nodes", donor.id], "pair-id": 1 });
  assert.equal(preview.objects[1].anchors.from.fraction, 0.5);
  assert.deepEqual(preview.selection, before.selection);
  assert.deepEqual(await current(), before);
  assert.equal(await shafts.count(), 0);
  await panel.getByRole("button", { name: "Apply commands" }).click();
  await countBonds(4);
  assert.deepEqual(await current(), preview);
  await panel.getByRole("button", { name: "Close drawing commands" }).click();
  await shafts.nth(1).waitFor();
  const original = await paths();
  await canvas.press("ControlOrMeta+z");
  await countBonds(1);
  await awaitPaths([]);
  await canvas.press("ControlOrMeta+Shift+z");
  await awaitPaths(original);

  await tools.getByLabel("Charges, radicals and lone pairs", { exact: true }).click();
  await tools.getByRole("button", { name: "Add a lone pair on atom", exact: true }).click();
  const [x, y] = await pairs.first().evaluate(mark => {
    const box = mark.getBBox();
    const point = new DOMPoint(box.x + box.width / 2, box.y + box.height / 2).matrixTransform(mark.getScreenCTM());
    return [point.x, point.y];
  });
  await page.mouse.move(x, y);
  await page.mouse.down();
  await page.mouse.move(x - 14, y - 26, { steps: 5 });
  await page.mouse.up();
  const changed = await paths();
  assert.notEqual(changed[0], original[0]);
  assert.equal(changed[1], original[1]);
  await canvas.press("ControlOrMeta+z");
  await awaitPaths(original);
  await screenshot(page, "agent-mechanism.png");
});

test("draw a two-arrow mechanism from atoms and bonds without covering chemical ink", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const oxygen = [570, 249], carbon = [570, 285], donor = [444, 239], piBond = [570, 267];
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const contacts = canvas.locator("[data-curve-contact]");
  const bend = page.getByRole("slider", { name: "New arrow bend" });
  const countShafts = n => page.waitForFunction(count =>
    document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]').length === count, n);
  const pathData = () => shafts.evaluateAll(paths => paths.map(path => path.getAttribute("d")));
  const screenPoint = p => shafts.first().evaluate((path, [x, y]) => {
    const point = new DOMPoint(x, y).matrixTransform(path.getScreenCTM());
    return [point.x, point.y];
  }, p);
  const tail = () => shafts.first().evaluate(path => {
    const p = path.getPointAtLength(0).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  const moveDonor = async ([x, y]) => {
    const [tx, ty] = await tail();
    const before = await pathData();
    await page.mouse.dblclick(x, y);
    await page.mouse.move(x, y);
    await page.mouse.down();
    await page.mouse.move(x - 63, y - 10, { steps: 5 });
    await page.mouse.up();
    const [sx, sy] = await tail();
    near(sx - tx, -63, 1);
    near(sy - ty, -10, 1);
    assert.equal((await pathData())[1], before[1]);
    await canvas.press("Control+z");
    await page.waitForFunction(d => document.querySelector('svg.canvas path[fill="none"][stroke-width]').getAttribute("d") === d, before[0]);
    assert.deepEqual(await pathData(), before);
  };
  const handleX = name => canvas.locator(`[data-arrow-handle=":${name}"]`).evaluate(handle =>
    new DOMPoint(handle.cx.baseVal.value, handle.cy.baseVal.value).matrixTransform(handle.getScreenCTM()).x);
  const keyAt = async (position, key) => {
    await page.mouse.move(...await point(position));
    await canvas.press(key);
  };
  const startCurve = async (from, to) => {
    await page.mouse.move(...await point(from));
    await page.mouse.down();
    await page.mouse.move(...await point(to), { steps: 5 });
  };

  await tool("Double bond");
  await drag(carbon, oxygen);
  await countBonds(1);
  await tool("Bond");
  await drag(carbon, [539, 303]);
  await countBonds(2);
  await drag(carbon, [601, 303]);
  await countBonds(3);
  await drag([413, 257], donor);
  await countBonds(4);
  await tool("Select");
  await keyAt(oxygen, "o");
  await keyAt(donor, "o");
  await keyAt(donor, "-");
  const label = canvas.getByText("O", { exact: true }).first();
  await label.waitFor();

  await arrowStyle(tools, "Curved arrow");
  await bend.fill("-24");
  await startCurve(carbon, [carbon[0] + 5, carbon[1]]);
  await countShafts(0);
  const blocked = canvas.locator('[data-curve-contact="blocked"]');
  await blocked.waitFor();
  const status = page.getByRole("status");
  await status.getByText(/Leave more space between the arrow ends/).waitFor();
  await page.keyboard.down("Control");
  await blocked.waitFor({ state: "detached" });
  await countShafts(1);
  await page.keyboard.up("Control");
  await blocked.waitFor();
  await screenshot(page, "carbonyl-mechanism-blocked-contact.png");
  await page.mouse.up();
  await blocked.waitFor({ state: "detached" });
  await countShafts(0);

  const ready = canvas.locator("[data-curve-start]");
  await page.mouse.move(...await point(donor));
  await ready.waitFor();
  assert.equal(await ready.getAttribute("data-curve-start"), "atom");
  await status.getByText(/Drag from this atom/).waitFor();
  await page.keyboard.down("Control");
  await ready.waitFor({ state: "detached" });
  await page.keyboard.up("Control");
  await ready.waitFor();
  await screenshot(page, "carbonyl-mechanism-start-contact.png");
  await startCurve(donor, carbon);
  await contacts.nth(1).waitFor();
  const [snapped] = await pathData();
  await page.keyboard.down("Control");
  await contacts.first().waitFor({ state: "detached" });
  assert.notEqual((await pathData())[0], snapped);
  await page.keyboard.up("Control");
  await contacts.nth(1).waitFor();
  assert.equal((await pathData())[0], snapped);
  await page.mouse.up();
  await contacts.first().waitFor({ state: "detached" });
  assert.ok(await handleX("to") < (await point(carbon))[0] - 4);

  await bend.fill("45");
  await page.mouse.move(...await point(piBond));
  await ready.waitFor();
  assert.equal(await ready.getAttribute("data-curve-start"), "bond");
  await status.getByText(/Drag from this bond/).waitFor();
  await page.mouse.move(...await point([800, 470]));
  await ready.waitFor({ state: "detached" });
  await startCurve(piBond, oxygen);
  await contacts.nth(1).waitFor();
  await countShafts(2);
  await canvas.press("Escape");
  await page.mouse.up();
  await countShafts(1);
  assert.deepEqual(await pathData(), [snapped]);
  assert.equal(await tools.getByRole("button", { name: "Arrow", exact: true }).getAttribute("aria-pressed"), "true");

  await startCurve(piBond, oxygen);
  await contacts.nth(1).waitFor();
  await page.mouse.up();
  await contacts.first().waitFor({ state: "detached" });
  await countShafts(2);
  const paths = await pathData();
  assert.equal(paths[0], snapped);
  const labelBox = await label.boundingBox();
  assert.ok(await handleX("to") > labelBox.x + labelBox.width + 1);
  assert.ok(await handleX("from") > (await point(piBond))[0] + 6);
  await canvas.press("Control+z");
  await countShafts(1);
  assert.deepEqual(await pathData(), [snapped]);
  await canvas.press("Control+Shift+z");
  await countShafts(2);
  assert.deepEqual(await pathData(), paths);

  await tool("Select");
  const arcCenter = await shafts.first().evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  await page.mouse.click(...arcCenter);
  const fromHandle = canvas.locator('[data-arrow-handle=":from"]');
  await fromHandle.waitFor();
  const handle = await fromHandle.evaluate(grip => {
    const p = new DOMPoint(grip.cx.baseVal.value, grip.cy.baseVal.value).matrixTransform(grip.getScreenCTM());
    return [p.x, p.y];
  });
  await page.mouse.move(...handle);
  await page.mouse.down();
  await page.mouse.move(...await point(donor), { steps: 5 });
  await contacts.first().waitFor();
  await page.keyboard.down("Control");
  await contacts.first().waitFor({ state: "detached" });
  await page.keyboard.up("Control");
  await contacts.first().waitFor();
  await canvas.press("Escape");
  await page.mouse.up();
  await contacts.first().waitFor({ state: "detached" });
  assert.deepEqual(await pathData(), paths);
  await moveDonor(await point(donor));
  await click(790, 470);
  await screenshot(page, "standalone-carbonyl-mechanism.png");
  const lengths = await shafts.evaluateAll(paths => paths.map(path => path.getTotalLength()));
  const files = [];
  for (const format of ["cdxml", "cdx", "svg"]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `standalone-carbonyl-mechanism.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    files.push({ name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) });
  }
  const xml = new DOMParser().parseFromString(files[0].buffer.toString("utf8"), "application/xml");
  const sweeps = Array.from(xml.getElementsByTagName("arrow"), arrow => Number(arrow.getAttribute("AngularSize")));
  assert.equal(sweeps.length, 2);
  assert.ok(sweeps[0] * sweeps[1] < 0);
  const chargedOxygen = Array.from(xml.getElementsByTagName("n")).find(node => node.getAttribute("Charge") === "-1");
  const donorPosition = chargedOxygen.getAttribute("p").split(" ").map(Number);
  for (const file of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countShafts(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countShafts(2);
    await countBonds(4);
    const reopened = await shafts.evaluateAll(paths => paths.map(path => path.getTotalLength()));
    reopened.forEach((length, i) => near(length, lengths[i], 0.08));
    await moveDonor(await screenPoint(donorPosition));
  }
});

test("move a steep equilibrium arrow by its shaft and bend it by its handle", async t => {
  const { page, canvas, tools, tool, click, drag } = await drawing(t);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const paths = () => shafts.evaluateAll(items => items.map(path => path.getAttribute("d")));
  await arrowStyle(tools, "Equilibrium arrows");
  await drag([340, 300], [500, 300]);
  await click(404, 300);
  const bend = await canvas.locator('[data-arrow-handle=":bend"]').evaluate(handle => {
    const p = new DOMPoint(handle.cx.baseVal.value, handle.cy.baseVal.value).matrixTransform(handle.getScreenCTM());
    return [p.x, p.y];
  });
  await page.mouse.move(...bend);
  await page.mouse.down();
  await page.mouse.move(bend[0], bend[1] + 81, { steps: 6 });
  await page.mouse.up();
  await click(710, 455);
  const original = await paths();
  assert.equal(original.length, 2);
  const getJoinGeometry = () => canvas.locator('path[stroke="none"][stroke-width="0.05"]').evaluateAll(heads =>
    heads.map(head => {
      const shaft = head.parentElement.querySelectorAll('path[fill="none"][stroke-width]')[heads.indexOf(head)];
      const position = shaft.getTotalLength();
      const cap = shaft.getPointAtLength(position);
      const rear = shaft.getPointAtLength(position - 0.025);
      const dx = cap.x - rear.x, dy = cap.y - rear.y;
      const factor = Number(shaft.getAttribute("stroke-width")) / (2 * Math.hypot(dx, dy));
      return [-0.9, 0, 0.9].every(side =>
        head.isPointInFill(new DOMPoint(cap.x - side * dy * factor, cap.y + side * dx * factor)));
    }));
  assert.deepEqual(await getJoinGeometry(), [true, true]);
  await screenshot(page, "steep-equilibrium-arrow.png");

  for (const mode of ["Arrow", "Select"]) {
    await tool(mode);
    const [x, y, zoom] = await shafts.first().evaluate(path => {
      const matrix = path.getScreenCTM();
      const p = path.getPointAtLength(path.getTotalLength() / 4).matrixTransform(matrix);
      return [p.x, p.y, matrix.a];
    });
    await page.mouse.move(x, y);
    await page.locator("svg.canvas.arrow-shaft").waitFor();
    await page.getByText("Drag the shaft to move · Use the centre handle to bend", { exact: true }).waitFor();
    await page.mouse.down();
    await page.mouse.move(x + 63, y + 34, { steps: 5 });
    await page.mouse.up();
    const moved = await paths();
    assert.equal(moved.length, original.length);
    for (const [index, d] of moved.entries()) {
      const base = pathPoints(original[index]);
      const translated = pathPoints(d);
      assert.equal(translated.length, base.length);
      translated.forEach(([px, py], i) => {
        near(px - base[i][0], 63 / zoom, 0.00002);
        near(py - base[i][1], 34 / zoom, 0.00002);
      });
    }
    assert.deepEqual(await getJoinGeometry(), [true, true]);
    await canvas.press("Control+z");
    await page.waitForFunction(d => [...document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]')]
      .every((path, i) => path.getAttribute("d") === d[i]), original);
  }
});

test("draw and edit a curved equilibrium arrow with two editable shafts", async t => {
  const { page, canvas, tools, tool, click, drag } = await drawing(t);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const lengths = () => shafts.evaluateAll(paths => paths.map(path => path.getTotalLength()));
  const inspector = page.getByRole("dialog", { name: "Edit arrow", exact: true });
  const waitForJoins = () => page.waitForFunction(() => {
    const canvas = document.querySelector("svg.canvas");
    const shafts = [...canvas.querySelectorAll('path[fill="none"][stroke-width]')];
    const heads = [...canvas.querySelectorAll('path[fill]:not([fill="none"])')];
    return shafts.length === 2 && heads.length === 2 && shafts.every((shaft, i) => {
      const width = Number(shaft.getAttribute("stroke-width"));
      const length = shaft.getTotalLength();
      const tip = shaft.getPointAtLength(length - 0.01 * width);
      const approach = shaft.getPointAtLength(length - 0.1 * width);
      const dx = tip.x - approach.x, dy = tip.y - approach.y;
      const scale = width / (2 * Math.hypot(dx, dy));
      return [-0.9, -0.5, 0, 0.5, 0.9].every(side =>
        heads[i].isPointInFill(new DOMPoint(tip.x - side * dy * scale, tip.y + side * dx * scale)));
    });
  });
  await arrowStyle(tools, "Equilibrium arrows");
  await drag([320, 275], [522, 275]);
  await click(420, 275);
  const bend = canvas.locator('[data-arrow-handle=":bend"]');
  await bend.waitFor();
  await drag([421, 275], [421, 219]);
  await shafts.nth(1).waitFor();
  await tool("Select");
  const selectShaft = async () => page.mouse.click(...await shafts.first().evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  }));
  await selectShaft();
  const balance = page.getByRole("combobox", { name: "Balance", exact: true });
  await balance.waitFor();
  const balanced = await lengths();
  assert.equal(await balance.inputValue(), "1");
  await balance.selectOption({ label: "Reverse longer" });
  await page.waitForFunction(() => {
    const [a, b] = document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]');
    return a.getTotalLength() < 0.4 * b.getTotalLength();
  });
  await screenshot(page, "curved-equilibrium-balance.png");
  await canvas.press("Control+z");
  await balance.waitFor({ state: "detached" });
  assert.deepEqual(await lengths(), balanced);
  await selectShaft();
  await canvas.press("Enter");
  await inspector.waitFor();
  const original = await lengths();
  await inspector.getByLabel("Forward to reverse ratio").fill("0.5");
  await inspector.getByLabel("Shaft gap (pt)").fill("3.6283");
  await inspector.getByRole("button", { name: "Apply", exact: true }).click();
  await inspector.waitFor({ state: "detached" });
  const edited = await lengths();
  near(edited[0] / edited[1], 0.5, 0.06);
  await waitForJoins();
  await canvas.press("Control+z");
  await page.waitForFunction(before => {
    const p = document.querySelector('svg.canvas path[fill="none"][stroke-width]');
    return Math.abs(p.getTotalLength() - before) < 1e-4;
  }, original[0]);
  await canvas.press("Control+Shift+z");
  await click(746, 390);
  await screenshot(page, "curved-equilibrium.png");

  for (const format of ["cdxml", "cdx"]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `curved-equilibrium.${format}`));
    const buffer = await readFile(await download.path());
    if (format === "cdxml") {
      const xml = new DOMParser().parseFromString(buffer.toString(), "application/xml");
      assert.equal(xml.getElementsByTagName("group").length, 1);
      assert.equal(xml.getElementsByTagName("curve").length, 4);
      assert.equal(xml.getElementsByTagName("arrow").length, 0);
    }
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await shafts.first().waitFor({ state: "detached" });
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name: `curved-equilibrium.${format}`, mimeType: "application/octet-stream", buffer });
    await shafts.nth(1).waitFor();
    await waitForJoins();
    (await lengths()).forEach((length, i) => near(length, edited[i], 0.03));
    await selectShaft();
    await bend.waitFor();
    assert.equal(await balance.inputValue(), "0.5");
    await click(746, 390);
  }
});

test("reopen hollow, open, and right-barbed Bézier arrows with their controls", async t => {
  const { page, canvas, tools, tool, click, drag } = await drawing(t);
  const inspector = page.getByRole("dialog", { name: "Edit arrow", exact: true });
  const handles = canvas.locator('[data-arrow-handle^="[:beziers"]');
  const outline = canvas.locator('path[stroke-dasharray]');
  const file = tools.getByText("File", { exact: true });
  const properties = [
    ["full", "solid", "solid"],
    ["full", "hollow", "dash"],
    ["half-right", "solid", "bold"],
    ["full", "open", "wavy"],
  ];
  async function editHandle(index, delta) {
    const [x, y] = await handles.nth(index).evaluate(el => {
      const p = new DOMPoint(el.cx.baseVal.value, el.cy.baseVal.value).matrixTransform(el.getScreenCTM());
      return [p.x, p.y];
    });
    await page.mouse.move(x, y);
    await page.mouse.down();
    await page.mouse.move(x + delta[0], y + delta[1], { steps: 5 });
    await page.mouse.up();
  }
  for (const [i, [head, fill, shaft]] of properties.entries()) {
    const x = i % 2 ? 670 : 175, y = i < 2 ? 215 : 475;
    await arrowStyle(tools, "Bézier arrow");
    await drag([x, y], [x + 223, y - 42]);
    await canvas.press("Enter");
    await inspector.getByLabel("Head", { exact: true }).selectOption(head);
    await inspector.getByLabel("Arrowhead fill", { exact: true }).selectOption(fill);
    await inspector.getByLabel("Shaft", { exact: true }).selectOption(shaft);
    await inspector.getByRole("button", { name: "Apply", exact: true }).click();
    await inspector.waitFor({ state: "detached" });
    await editHandle(1, [-13, -55]);
  }
  await tool("Select");
  await click(990, 590);
  await screenshot(page, "single-bezier-styles.png");
  const snapshot = async () => {
    await canvas.press("Control+Shift+k");
    const panel = page.getByRole("dialog", { name: "Drawing commands" });
    const data = JSON.parse(await panel.getByLabel("Drawing snapshot").inputValue());
    await panel.getByRole("button", { name: "Close drawing commands", exact: true }).click();
    await panel.waitFor({ state: "detached" });
    return data.objects;
  };
  const checkStyles = arrows => {
    assert.deepEqual(arrows.map(o => o.kind), ["arrow", "arrow", "arrow", "arrow"]);
    assert.deepEqual(arrows.map(o => [o.head ?? "full", o["head-type"] ?? "solid", o["line-type"] ?? "solid"]),
      properties);
    assert.ok(arrows.every(o => o.beziers.length === 1 && o["outer-controls"]));
  };
  const authored = await snapshot();
  checkStyles(authored);
  const files = [];
  for (const format of ["cdxml", "cdx"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const name = `single-bezier-styles.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    files.push({ name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) });
    files.push({ name: `native-${name}`, mimeType: "application/octet-stream",
      buffer: await readFile(new URL(`../fixtures/native/${name}`, import.meta.url)) });
  }
  for (const input of files) {
    await file.click();
    await tool("New drawing");
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(input);
    await outline.first().waitFor();
    const reopened = await snapshot();
    checkStyles(reopened);
    reopened.forEach((arrow, i) => arrow.beziers[0].forEach((point, j) =>
      point.forEach((value, k) => near(value, authored[i].beziers[0][j][k], 0.016))));
    await canvas.press("f");
    const shaft = outline.first();
    await page.mouse.click(...await shaft.evaluate(el => {
      const p = el.getPointAtLength(el.getTotalLength() / 2).matrixTransform(el.getScreenCTM());
      return [p.x, p.y];
    }));
    await handles.nth(1).waitFor();
    const previous = await shaft.getAttribute("d");
    await editHandle(1, [17, -19]);
    assert.notEqual(await shaft.getAttribute("d"), previous);
    await canvas.press("ControlOrMeta+z");
    await page.waitForFunction(path =>
      document.querySelector('svg.canvas path[stroke-dasharray]')?.getAttribute("d") === path, previous);
  }
});

test("shape a Bézier equilibrium pair from blank and reopen both native exports", async t => {
  const { page, canvas, tools, tool, click, drag } = await drawing(t);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const controls = canvas.locator('[data-arrow-handle^="[:beziers"]');
  const inspector = page.getByRole("dialog", { name: "Edit arrow", exact: true });
  const file = tools.getByText("File", { exact: true });
  const lengths = () => shafts.evaluateAll(paths => paths.map(path => path.getTotalLength()));

  await arrowStyle(tools, "Equilibrium arrows");
  await drag([300, 310], [582, 310]);
  await tool("Select");
  await click(440, 308);
  await canvas.press("Enter");
  await inspector.waitFor();
  await inspector.getByLabel("Curve controls").selectOption("bezier");
  await inspector.getByLabel("Forward to reverse ratio").fill("0.6");
  await inspector.getByLabel("Shaft gap (pt)").fill("3.6");
  await inspector.getByRole("button", { name: "Apply" }).click();
  await inspector.waitFor({ state: "detached" });
  await controls.nth(1).waitFor();

  const handlePosition = control => control.evaluate(element => {
    const p = new DOMPoint(element.cx.baseVal.value, element.cy.baseVal.value).matrixTransform(element.getScreenCTM());
    return [p.x, p.y];
  });
  const moveHandle = async (index, rise) => {
    const [x, y] = await handlePosition(controls.nth(index));
    await page.mouse.move(x, y);
    await page.mouse.down();
    await page.mouse.move(x, y + rise, { steps: 5 });
    await page.mouse.up();
  };
  await moveHandle(0, -128);
  const oneBent = await lengths();
  await moveHandle(1, 107);
  const applied = await lengths();
  assert.equal(applied.length, 2);
  assert.ok(applied[0] < applied[1] && Math.abs(applied[1] - oneBent[1]) > 2);
  await canvas.press("Control+z");
  await page.waitForFunction(before => {
    const path = document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]')[1];
    return Math.abs(path.getTotalLength() - before) < 0.001;
  }, oneBent[1]);
  await canvas.press("Control+Shift+z");
  await click(740, 470);
  await screenshot(page, "bezier-equilibrium.png");

  for (const format of ["cdxml", "cdx"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `bezier-equilibrium.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    const buffer = await readFile(await download.path());
    if (format === "cdxml") {
      const xml = new DOMParser().parseFromString(buffer.toString("utf8"), "application/xml");
      const group = xml.getElementsByTagName("group")[0];
      assert.equal(group.getElementsByTagName("curve").length, 4);
      assert.ok(group.getElementsByTagName("objecttag")[0].getAttribute("Name").startsWith("/molsketch/equilibrium/1/"));
    }
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await shafts.first().waitFor({ state: "detached" });
    await file.click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await shafts.nth(1).waitFor();
    (await lengths()).forEach((length, i) => near(length, applied[i], 0.02));
    const [x, y] = await shafts.last().evaluate(path => {
      const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
      return [p.x, p.y];
    });
    await page.mouse.click(x, y);
    await controls.nth(1).waitFor();
    await canvas.press("Enter");
    await inspector.waitFor();
    assert.equal(await inspector.getByLabel("Curve controls").inputValue(), "bezier");
    near(Number(await inspector.getByLabel("Forward to reverse ratio").inputValue()), 0.6);
    await inspector.getByRole("button", { name: "Cancel" }).click();
  }
});

test("export one mapped step of a drawn route as RXN and reopen it for editing", async t => {
  const { page, canvas, tools, tool, point, click, drag, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const status = page.getByRole("status");
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const firstShaftPoint = () => shafts.first().evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  const scheme = page.getByRole("region", { name: "Reaction scheme editor" });
  async function save(format, selection = false) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const prefix = selection ? "Save selection as " : "Save ";
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: prefix + format.toUpperCase(), exact: true }).click()]);
    const name = "mapped-rxn-step." + format;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && format !== "smiles") await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }

  await tool("Ring");
  await click(220, 345);
  await click(620, 345);
  await tool("5-ring");
  await click(1020, 345);
  await countBonds(17);
  await tool("Bond");
  for (const [x, oxygen] of [[256, 292], [584, 548]]) {
    await click(x, 345);
    await page.mouse.move(...await point([oxygen, 345]));
    await canvas.press("o");
  }
  await countBonds(19);
  await tool("Double bond");
  await click(273, 345);
  await click(593, 329.4);
  await tool("Select");
  await click(412, 180);
  await canvas.press("n");
  await canvas.getByText("N", { exact: true }).waitFor();

  await tool("Arrow");
  await drag([220, 345], [620, 345]);
  await drag([620, 345], [1020, 345]);
  await shafts.nth(1).waitFor({ state: "attached" });
  await tool("Select");
  await page.mouse.click(...await firstShaftPoint());
  await page.getByRole("button", { name: "Reaction steps…", exact: true }).click();
  await scheme.getByLabel("Pick reaction role").selectOption("above");
  await click(412, 180);
  await scheme.getByLabel("Pick reaction role").selectOption("atom-map");
  await click(292, 345);
  await click(548, 345);
  await scheme.getByRole("button", { name: "Apply scheme", exact: true }).click();
  await scheme.waitFor({ state: "detached" });

  await page.mouse.move(...await firstShaftPoint());
  await canvas.press("t");
  const condition = page.getByRole("dialog", { name: "Add reaction condition", exact: true });
  await condition.getByRole("textbox", { name: "Reaction condition" }).fill("Ambient");
  await condition.getByRole("button", { name: "Place", exact: true }).click();
  await condition.waitFor({ state: "detached" });

  await file.click();
  await tools.getByLabel("Export format").selectOption("rxn");
  await tools.getByRole("button", { name: "Save RXN", exact: true }).click();
  await status.getByText(/RXN holds one step/).waitFor();
  await tool("Select");
  await page.mouse.click(...await firstShaftPoint());
  const identity = (await save("smiles", true)).buffer.toString().trim();
  assert.equal(identity, "C1CCC(=[O:1])CC1>N>C1=C([OH:1])CCCC1");
  const reaction = await save("rxn", true);
  assert.match(reaction.buffer.toString(), /^\$RXN\n/);
  assert.equal(reaction.buffer.toString().split("\n")[4], "  1  1  1");
  await status.getByText(/condition text/).waitFor();
  await screenshot(page, "mapped-rxn-route.png");

  await file.click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  await file.click();
  await tools.locator("input[type=file]").setInputFiles(reaction);
  await countBonds(14);
  assert.equal(await shafts.count(), 1);
  assert.equal(await canvas.getByText("Ambient", { exact: true }).count(), 0);
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  await page.mouse.click(...await firstShaftPoint());
  await page.getByRole("button", { name: "Reaction steps…", exact: true }).click();
  await scheme.getByLabel("Pick reaction role").selectOption("atom-map");
  await canvas.locator('[data-atom-map="existing"]').first().waitFor();
  await scheme.getByRole("button", { name: "Cancel", exact: true }).click();
  await scheme.waitFor({ state: "detached" });
  await screenshot(page, "mapped-rxn-reopened.png");

  await file.click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  const [clientX, clientY] = await point([520, 400]);
  await canvas.evaluate((element, { name, bytes, clientX, clientY }) => {
    const dataTransfer = new DataTransfer();
    dataTransfer.items.add(new File([new Uint8Array(bytes)], name));
    element.dispatchEvent(new DragEvent("drop", { bubbles: true, cancelable: true,
      dataTransfer, clientX, clientY, shiftKey: true }));
  }, { name: reaction.name, bytes: [...reaction.buffer], clientX, clientY });
  await status.getByText(/Click or press Enter to place/).waitFor();
  await canvas.press("Enter");
  await countBonds(14);
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  await canvas.press("ControlOrMeta+z");
  await countBonds(0);
});

test("correct the element of a mapped reaction intermediate in both steps", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  const centres = [155, 530, 905];
  const y = 345;
  await tool("Ring");
  for (const x of centres) await click(x, y);
  await tool("Bond");
  for (const x of centres) await drag([x + 36, y], [x + 72, y]);
  await countBonds(21);
  await tool("Oxygen (O)");
  for (const x of centres) await click(x + 72, y);
  await tool("Double bond");
  await click(centres[0] + 54, y);
  await tool("Arrow");
  for (let step = 0; step < 2; step++) await drag([centres[step], y], [centres[step + 1], y]);

  const shaft = canvas.locator('path[fill="none"][stroke-width]').first();
  const midpoint = () => shaft.evaluate(path => {
    const point = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [point.x, point.y];
  });
  const scheme = page.getByRole("region", { name: "Reaction scheme editor" });
  const pickStep = scheme.getByLabel("Reaction step", { exact: true });
  const pickRole = scheme.getByLabel("Pick reaction role");
  const highlightedMaps = canvas.locator('[data-atom-map="existing"]');
  const mapPrompt = scheme.getByText(/^Pick one atom per side/);
  const openMaps = async () => {
    await tool("Select");
    await page.mouse.click(...await midpoint());
    await page.getByRole("button", { name: "Reaction steps…", exact: true }).click();
    await pickRole.selectOption("atom-map");
    await mapPrompt.waitFor();
    assert.equal(await pickStep.locator("option").count(), 2);
  };
  const finishMaps = async action => {
    await scheme.getByRole("button", { name: action, exact: true }).click();
    await scheme.waitFor({ state: "detached" });
  };
  await openMaps();
  for (let step = 0; step < 2; step++) {
    await pickStep.selectOption(String(step));
    await mapPrompt.waitFor();
    assert.equal(await pickRole.inputValue(), "atom-map");
    for (const offset of [36, 72]) {
      await click(centres[step] + offset, y);
      await click(centres[step + 1] + offset, y);
    }
    await highlightedMaps.nth(3).waitFor();
  }
  await finishMaps("Apply scheme");

  const save = (format, name = "corrected-map-intermediate") => saveChainFixture(page, tools, name, format);
  const mapsIn = file => {
    const xml = new DOMParser().parseFromString(file.buffer.toString(), "application/xml");
    const steps = Array.from(xml.getElementsByTagName("step"));
    assert.equal(steps.length, 2);
    assert.equal(steps[0].getAttribute("ReactionStepProducts"), steps[1].getAttribute("ReactionStepReactants"));
    const elements = new Map(Array.from(xml.getElementsByTagName("n"), atom =>
      [atom.getAttribute("id"), atom.getAttribute("Element") || "6"]));
    return steps.map(step => {
      const pairs = step.getAttribute("ReactionStepAtomMapManual").trim().split(/\s+/).filter(Boolean);
      assert.equal(step.getAttribute("ReactionStepAtomMap").trim(), pairs.join(" "));
      return pairs.map(id => elements.get(id));
    });
  };
  const before = [["6", "6", "8", "8"], ["6", "6", "8", "8"]];
  const corrected = [["6", "6"], ["6", "6"]];
  const intact = await save("cdxml", "original-map-intermediate");
  assert.deepEqual(mapsIn(intact), before);

  await tool("Nitrogen (N)");
  await click(centres[1] + 72, y);
  await canvas.getByText(/^(NH2|H2N)$/).waitFor();
  const editStatus = await page.getByRole("status").textContent();
  assert.deepEqual(mapsIn(await save("cdxml")), corrected);
  assert.equal(editStatus, "Incompatible atom maps removed");
  await openMaps();
  await click(centres[0] + 36, y);
  await scheme.getByText("Click the corresponding product atom", { exact: true }).waitFor();
  await canvas.press("ArrowRight");
  await mapPrompt.waitFor();
  assert.equal(await pickStep.inputValue(), "1");
  assert.equal(await pickRole.inputValue(), "atom-map");
  for (const step of ["0", "1"]) {
    await pickStep.selectOption(step);
    await highlightedMaps.nth(1).waitFor();
    assert.equal(await highlightedMaps.count(), 2);
  }
  await screenshot(page, "corrected-intermediate-atom-maps.png");
  await finishMaps("Cancel");
  await canvas.press("ControlOrMeta+z");
  assert.deepEqual(mapsIn(await save("cdxml")), before);
  await canvas.press("ControlOrMeta+Shift+z");
  const xml = await save("cdxml");
  assert.deepEqual(mapsIn(xml), corrected);
  const binary = await save("cdx");
  const open = async input => {
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(input);
    await page.getByRole("status").getByText(`Opened ${input.name}`, { exact: false }).waitFor();
    await countBonds(21);
  };
  for (const input of [xml, binary]) {
    await open(input);
    await canvas.getByText(/^(NH2|H2N)$/).waitFor();
    assert.deepEqual(mapsIn(await save("cdxml")), corrected);
  }

  // Opening a different drawing with the same object IDs retains its imported assignments.
  await open(intact);
  const legacy = new DOMParser().parseFromString(intact.buffer.toString(), "application/xml");
  const firstManualMap = legacy.getElementsByTagName("step")[0].getAttribute("ReactionStepAtomMapManual");
  const [, , , middleOxygen] = firstManualMap.trim().split(/\s+/);
  Array.from(legacy.getElementsByTagName("n")).find(atom => atom.getAttribute("id") === middleOxygen).setAttribute("Element", "7");
  await open({ ...intact, name: "legacy-mapped-intermediate.cdxml", buffer: Buffer.from(new XMLSerializer().serializeToString(legacy)) });
  assert.deepEqual(mapsIn(await save("cdxml")), [["6", "6", "8", "7"], ["6", "6", "7", "8"]]);
});

test("remove exactly one imported atom map by picking its ends or using Step actions", async t => {
  const { page, canvas, tools, tool, countBonds } = await drawing(t);
  const parse = buffer => new DOMParser().parseFromString(buffer.toString(), "application/xml");
  const source = parse(await readFile(new URL("../fixtures/native/cyclic-reaction-native.cdxml", import.meta.url)));
  const first = source.getElementsByTagName("step")[0];
  const legacyPair = first.getAttribute("ReactionStepAtomMapManual").split(/\s+/);
  const nitrogen = Array.from(source.getElementsByTagName("n")).find(atom => atom.getAttribute("id") === legacyPair[1]);
  nitrogen.setAttribute("Element", "7");
  nitrogen.setAttribute("NumHydrogens", "2");
  nitrogen.getElementsByTagName("s")[0].textContent = "NH2";
  const fragments = new Map(Array.from(source.getElementsByTagName("fragment"), f => [f.getAttribute("id"), f]));
  const carbonPair = ["Reactants", "Products"].map(role => {
    const fragment = fragments.get(first.getAttribute(`ReactionStep${role}`));
    return Array.from(fragment.getElementsByTagName("n")).find(atom => !atom.hasAttribute("Element")).getAttribute("id");
  });
  for (const kind of ["ReactionStepAtomMap", "ReactionStepAtomMapManual"]) {
    first.setAttribute(kind, [...carbonPair, ...legacyPair].join(" "));
  }

  const fileMenu = tools.getByText("File", { exact: true });
  const open = async file => {
    await fileMenu.click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await page.getByRole("status").getByText(`Opened ${file.name}`, { exact: false }).waitFor();
    await countBonds(20);
  };
  await open({ name: "imported-map.cdxml", mimeType: "application/xml",
    buffer: Buffer.from(new XMLSerializer().serializeToString(source)) });
  const scheme = page.getByRole("region", { name: "Reaction scheme editor" });
  const markers = canvas.locator("[data-atom-map]");
  const hint = scheme.getByRole("status");
  const openMaps = async () => {
    await tool("Select");
    const shaft = await canvas.locator('path[fill="none"][stroke-width]').first().evaluate(path => {
      const point = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
      return [point.x, point.y];
    });
    await page.mouse.click(...shaft);
    await page.getByRole("button", { name: "Reaction steps…", exact: true }).click();
    await scheme.getByLabel("Reaction step", { exact: true }).selectOption("0");
    await scheme.getByLabel("Pick reaction role").selectOption("atom-map");
    await markers.nth(3).waitFor();
  };
  const finish = async label => {
    await scheme.getByRole("button", { name: label, exact: true }).click();
    await scheme.waitFor({ state: "detached" });
  };
  const centresOfMappedAtoms = () => markers.evaluateAll(elements => elements.map(element => {
    const point = new DOMPoint().matrixTransform(element.getScreenCTM());
    return [point.x - 9, point.y + 9];
  }));
  const waitForCount = count => page.waitForFunction(count => document.querySelectorAll("svg [data-atom-map]").length === count, count);

  await openMaps();
  const [leftCarbon, rightCarbon, leftOxygen, rightNitrogen] = await centresOfMappedAtoms();
  await page.mouse.click(...rightCarbon);
  await hint.getByText("Click the corresponding reactant atom", { exact: true }).waitFor();
  await page.mouse.click(...rightCarbon);
  await hint.getByText(/^Pick one atom per side/).waitFor();
  await page.mouse.click(...leftCarbon);
  await page.mouse.click(...rightNitrogen);
  await hint.getByText("Map atoms of the same element", { exact: true }).waitFor();
  assert.equal(await markers.count(), 4);
  await page.mouse.click(...leftOxygen);
  await page.mouse.click(...rightNitrogen);
  await waitForCount(2);

  await page.mouse.click(...rightCarbon);
  await hint.getByText("Click the corresponding reactant atom", { exact: true }).waitFor();
  await page.mouse.click(...leftCarbon);
  await waitForCount(0);
  await page.mouse.click(...rightCarbon);
  await page.mouse.click(...leftCarbon);
  await waitForCount(2);
  await finish("Cancel");

  await openMaps();
  await page.setViewportSize({ width: 420, height: 680 });
  const actions = scheme.getByLabel("Reaction step actions");
  await actions.selectOption("fit");
  await actions.selectOption({ label: "Pair 2 · O → N" });
  await waitForCount(2);
  await screenshot(page, "corrected-imported-atom-map-compact.png");
  const compactTransform = await canvas.locator("[data-canvas-layer]").getAttribute("transform");
  await page.setViewportSize({ width: 1280, height: 850 });
  await actions.selectOption("fit");
  await page.waitForFunction(transform => document.querySelector("[data-canvas-layer]").getAttribute("transform") !== transform,
    compactTransform);
  await screenshot(page, "corrected-imported-atom-map.png");
  await finish("Apply scheme");
  const save = format => saveChainFixture(page, tools, "corrected-imported-map", format);
  const stepArrows = xml => {
    const drawings = new Map(["arrow", "graphic"].flatMap(tag => Array.from(xml.getElementsByTagName(tag),
      element => [element.getAttribute("id"), element])));
    const steps = Array.from(xml.getElementsByTagName("step")).filter(step => step.hasAttribute("ReactionStepArrows"));
    return steps.map(step => {
      const link = drawings.get(step.getAttribute("ReactionStepArrows").trim());
      const arrow = drawings.get(link.getAttribute("SupersededBy")) ?? link;
      return ["Tail3D", "Head3D"].flatMap(key => arrow.getAttribute(key).trim().split(/\s+/).map(Number));
    });
  };
  const originalArrows = stepArrows(source);
  const check = (input, expected) => {
    const xml = parse(input.buffer);
    const steps = Array.from(xml.getElementsByTagName("step")).filter(step => step.hasAttribute("ReactionStepArrows"));
    assert.deepEqual(steps.map(step => step.getAttribute("id")), ["66", "67", "68"]);
    stepArrows(xml).forEach((points, i) => points.forEach((coordinate, j) => near(coordinate, originalArrows[i][j], 0.006)));
    assert.equal(steps[0].getAttribute("ReactionStepAtomMap"), expected.join(" "));
    assert.equal(steps[0].getAttribute("ReactionStepAtomMapManual"), expected.join(" "));
    assert.deepEqual(steps.map((step, i) => step.getAttribute(i === 2 ? "ReactionStepObjectsBelowArrow" : "ReactionStepObjectsAboveArrow")),
      ["48", "49", "50"]);
  };
  const xml = await save("cdxml");
  check(xml, carbonPair);
  const binary = await save("cdx");
  await canvas.press("ControlOrMeta+z");
  check(await save("cdxml"), [...carbonPair, ...legacyPair]);
  await canvas.press("ControlOrMeta+Shift+z");
  check(await save("cdxml"), carbonPair);
  for (const file of [xml, binary]) {
    await open(file);
    check(await save("cdxml"), carbonPair);
  }
});

test("save a mapped reaction with both shafts of its Bézier equilibrium arrow", async t => {
  const { page, canvas, tools, tool, point, click, drag, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const lengths = () => shafts.evaluateAll(paths => paths.map(path => path.getTotalLength()));
  const shaftPoint = () => shafts.first().evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  const control = index => canvas.locator('[data-arrow-handle^="[:beziers"]').nth(index);
  const caption = canvas.locator("text").filter({ hasText: /^EtOH$/ });
  const map = page.getByRole("region", { name: "Reaction scheme editor" });
  const expected = "C1CCC(=[O:1])CC1>>C1=C([OH:1])CCCC1";

  await tool("Ring");
  await click(230, 345);
  await click(780, 345);
  await countBonds(12);
  await tool("Bond");
  for (const [x, oxygen] of [[266, 302], [744, 708]]) {
    await click(x, 345);
    await page.mouse.move(...await point([oxygen, 345]));
    await canvas.press("o");
  }
  await countBonds(14);
  await tool("Double bond");
  await click(283, 345);
  await click(753, 329.4);

  await arrowStyle(tools, "Equilibrium arrows");
  await drag([230, 345], [780, 345]);
  await shafts.nth(1).waitFor({ state: "attached" });
  await page.mouse.move(...await shaftPoint());
  await canvas.press("t");
  const add = page.getByRole("dialog", { name: "Add reaction condition" });
  await add.getByRole("textbox", { name: "Reaction condition" }).fill("EtOH");
  await add.getByRole("button", { name: "Place", exact: true }).click();
  await add.waitFor({ state: "detached" });
  await caption.waitFor();
  await tool("Select");
  await page.mouse.click(...await shaftPoint());
  await page.getByRole("button", { name: "Reaction steps…", exact: true }).click();
  await map.getByLabel("Pick reaction role").selectOption("atom-map");
  await click(302, 345);
  await click(708, 345);
  await map.getByRole("button", { name: "Apply scheme", exact: true }).click();
  await map.waitFor({ state: "detached" });

  await tool("Select");
  await page.mouse.click(...await shaftPoint(), { button: "right" });
  await page.getByRole("menu", { name: "Arrow options", exact: true })
    .getByRole("menuitem", { name: "Edit arrow…", exact: true }).click();
  const inspector = page.getByRole("dialog", { name: "Edit arrow", exact: true });
  await inspector.getByLabel("Curve controls").selectOption("bezier");
  await inspector.getByLabel("Forward to reverse ratio").fill("0.65");
  await inspector.getByLabel("Shaft gap (pt)").fill("3.8");
  await inspector.getByRole("button", { name: "Apply", exact: true }).click();
  await inspector.waitFor({ state: "detached" });
  const move = async (index, delta) => {
    const [x, y] = await control(index).evaluate(element => {
      const p = new DOMPoint(element.cx.baseVal.value, element.cy.baseVal.value).matrixTransform(element.getScreenCTM());
      return [p.x, p.y];
    });
    await page.mouse.move(x, y);
    await page.mouse.down();
    await page.mouse.move(x, y + delta, { steps: 5 });
    await page.mouse.up();
  };
  await move(0, -44);
  const first = await lengths();
  await move(1, 78);
  const final = await lengths();
  assert.ok(final[0] < final[1] && Math.abs(final[1] - first[1]) > 1);
  assert.equal(await page.getByRole("button", { name: "Follow molecules", exact: true }).getAttribute("aria-pressed"), "true");
  await canvas.press("Control+z");
  await page.waitForFunction(length => {
    const path = document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]')[1];
    return Math.abs(path.getTotalLength() - length) < 0.001;
  }, first[1]);
  await canvas.press("Control+Shift+z");
  await click(1080, 470);
  await screenshot(page, "linked-bezier-equilibrium.png");

  async function save(format) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `linked-bezier-equilibrium.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && format !== "smiles") await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  assert.equal((await save("smiles")).buffer.toString().trim(), expected);
  const native = [await save("cdxml"), await save("cdx")];
  const xml = new DOMParser().parseFromString(native[0].buffer.toString("utf8"), "application/xml");
  const group = xml.getElementsByTagName("group")[0];
  const carrier = group.getElementsByTagName("arrow")[0];
  const step = xml.getElementsByTagName("step")[0];
  assert.equal(group.getElementsByTagName("curve").length, 4);
  assert.equal(carrier.getAttribute("Visible"), "no");
  assert.equal(step.getAttribute("ReactionStepArrows"), carrier.getAttribute("id"));
  assert.ok(step.getAttribute("ReactionStepObjectsAboveArrow"));
  assert.equal(step.getAttribute("ReactionStepAtomMapManual").trim().split(/\s+/).length, 2);
  for (const payload of native) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(payload);
    await countBonds(14);
    await caption.waitFor();
    await shafts.nth(1).waitFor();
    assert.equal(await shafts.count(), 2);
    (await lengths()).forEach((length, i) => near(length, final[i], 0.03));
    assert.equal((await save("smiles")).buffer.toString().trim(), expected);
  }
});

test("a curved reaction follows a dragged product after toggling and reopening", async t => {
  const { page, canvas, tools, countBonds, point } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const follow = page.getByRole("button", { name: "Follow molecules", exact: true });
  const shaftSelector = 'path[fill="none"][stroke-width]';
  const shafts = canvas.locator(shaftSelector);
  const caption = canvas.locator("text").filter({ hasText: /^EtOH$/ });
  const product = canvas.locator("text").filter({ hasText: /^(HO|OH)$/ });
  const control = canvas.locator('[data-arrow-handle^="[:beziers"]').nth(1);
  const paths = () => shafts.evaluateAll(items => items.map(path => path.getAttribute("d")));
  const waitForPaths = values => page.waitForFunction(({ selector, values }) => {
    const items = [...document.querySelectorAll(`svg.canvas ${selector}`)];
    return items.length === values.length && items.every((path, i) => path.getAttribute("d") === values[i]);
  }, { selector: shaftSelector, values });
  const fit = async () => {
    await page.mouse.move(...await point([16, 80]));
    await canvas.press("f");
  };

  const open = async input => {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(input);
    await countBonds(14);
    await caption.waitFor();
    await shafts.nth(1).waitFor();
    await fit();
  };
  const selectArrow = async pressed => {
    await page.mouse.click(...await shafts.first().evaluate(path => {
      const pt = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
      return [pt.x, pt.y];
    }));
    await control.waitFor();
    await follow.waitFor();
    assert.equal(await follow.getAttribute("aria-pressed"), pressed);
  };
  const moveProduct = async delta => {
    const [x, y] = await product.evaluate(label => {
      const bounds = label.getExtentOfChar(label.textContent.indexOf("O"));
      const center = new DOMPoint(bounds.x + bounds.width / 2, bounds.y + bounds.height / 2)
        .matrixTransform(label.getScreenCTM());
      return [center.x, center.y];
    });
    const before = await paths();
    const start = await product.boundingBox();
    const label = await caption.boundingBox();
    await page.mouse.dblclick(x, y);
    await page.mouse.move(x, y);
    await page.mouse.down();
    await page.mouse.move(x + delta[0], y + delta[1], { steps: 5 });
    await page.waitForFunction(({ selector, before }) => {
      const items = [...document.querySelectorAll(`svg.canvas ${selector}`)];
      return items.length === before.length && items.every((path, i) => path.getAttribute("d") !== before[i]);
    }, { selector: shaftSelector, before });
    const preview = await paths();
    await page.mouse.up();
    await waitForPaths(preview);
    const end = await product.boundingBox();
    near(end.x - start.x, delta[0], 1);
    near(end.y - start.y, delta[1], 1);
    const updatedLabel = await caption.boundingBox();
    assert.ok(Math.hypot(updatedLabel.x - label.x, updatedLabel.y - label.y) > 8);
    return preview;
  };
  const save = async format => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `following-curved-reaction.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && format !== "smiles") await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  };

  await open(resolve(import.meta.dirname, "../fixtures/transfer/linked-bezier-equilibrium.cdxml"));
  await selectArrow("false");
  await follow.click();
  await page.locator('button[aria-pressed="true"]').and(follow).waitFor();
  const before = await paths();
  const after = await moveProduct([74, 95]);
  await canvas.press("Control+z");
  await waitForPaths(before);
  await canvas.press("Control+Shift+z");
  await waitForPaths(after);
  await canvas.press("Escape");
  await fit();
  await screenshot(page, "following-curved-reaction.png");
  const expected = "C1CCC(=[O:1])CC1>>C1=C([OH:1])CCCC1";
  assert.equal((await save("smiles")).buffer.toString().trim(), expected);
  const exports = [await save("cdxml"), await save("cdx")];
  const nativeSaves = ["cdxml", "cdx"].map(format =>
    resolve(import.meta.dirname, `../fixtures/native/following-curved-reaction.${format}`));
  for (const payload of [...exports, ...nativeSaves]) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await open(payload);
    await selectArrow("true");
    await moveProduct([-55, -70]);
    assert.equal((await save("smiles")).buffer.toString().trim(), expected);
  }
});

test("bend an imported elliptical equilibrium arrow through straight without losing its shape", async t => {
  const { page, canvas, tools, click } = await drawing(t);
  const radians = Math.PI / 180;
  const rotation = 31 * radians;
  const center = [150, 120];
  const coordinates = (x, y) => [center[0] + x * Math.cos(rotation) - y * Math.sin(rotation),
    center[1] + x * Math.sin(rotation) + y * Math.cos(rotation), 0].join(" ");
  const onEllipse = theta => coordinates(55 * Math.cos(theta * radians), 33 * Math.sin(theta * radians));
  const source = Buffer.from(`<CDXML BondLength="14.3984375" LineWidth="0.907073974609375"><page id="1">
    <arrow id="2" Tail3D="${onEllipse(-145)}" Head3D="${onEllipse(-33)}" Center3D="${coordinates(0, 0)}"
      MajorAxisEnd3D="${coordinates(55, 0)}" MinorAxisEnd3D="${coordinates(0, 33)}" AngularSize="-112"
      ArrowheadHead="HalfLeft" ArrowheadTail="HalfLeft" ArrowheadType="Solid" ArrowShaftSpacing="400"
      ArrowEquilibriumRatio="200" />
    </page></CDXML>`);
  const open = async file => {
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
  };
  await open({ name: "ellipse.cdxml", mimeType: "application/xml", buffer: source });
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const paths = () => shafts.evaluateAll(items => items.map(path => path.getAttribute("d")));
  await shafts.nth(1).waitFor();
  const before = await paths();
  await page.mouse.click(...await shafts.first().evaluate(path => {
    const point = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [point.x, point.y];
  }));
  const handle = key => canvas.locator(`[data-arrow-handle=":${key}"]`);
  const position = key => handle(key).evaluate(circle => {
    const p = new DOMPoint(circle.cx.baseVal.value, circle.cy.baseVal.value).matrixTransform(circle.getScreenCTM());
    return [p.x, p.y];
  });
  const [a, b, grip] = await Promise.all([position("from"), position("to"), position("bend")]);
  const midpoint = a.map((value, i) => (value + b[i]) / 2);
  const distance = Math.hypot(b[0] - a[0], b[1] - a[1]);
  const normal = [(a[1] - b[1]) / distance, (b[0] - a[0]) / distance];
  const rise = point => point.reduce((sum, value, i) => sum + (value - midpoint[i]) * normal[i], 0);
  const moveToHeight = height => page.mouse.move(...grip.map((value, i) => value + normal[i] * (height - rise(grip))));
  const flat = page.getByText("Straight · ⌘/Ctrl frees the bend", { exact: true });
  await page.mouse.move(...grip);
  await page.mouse.down();
  await moveToHeight(2);
  await flat.waitFor();
  near(rise(await position("bend")), 0, 0.05);
  await page.keyboard.down("Control");
  await flat.waitFor({ state: "detached" });
  near(rise(await position("bend")), 2, 0.12);
  await page.keyboard.up("Control");
  await flat.waitFor();
  const height = Math.abs(rise(grip)) * 0.74;
  await moveToHeight(height);
  await page.mouse.up();
  await flat.waitFor({ state: "detached" });
  near(rise(await position("bend")), height, 0.12);
  assert.deepEqual(await position("from"), a);
  assert.deepEqual(await position("to"), b);
  const after = await paths();
  const waitForPaths = values => page.waitForFunction(expected => {
    const paths = [...document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]')];
    return paths.length === expected.length && paths.every((path, i) => path.getAttribute("d") === expected[i]);
  }, values);
  await canvas.press("Control+z");
  await waitForPaths(before);
  await canvas.press("Control+Shift+z");
  await waitForPaths(after);
  await click(760, 515);
  await screenshot(page, "elliptical-equilibrium-edited.png");

  const save = async format => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `elliptical-equilibrium-edited.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  };
  const cdxml = await save("cdxml");
  const cdx = await save("cdx");
  const checkAxes = async () => {
    await canvas.press("Control+Shift+k");
    const panel = page.getByRole("dialog", { name: "Drawing commands" });
    const snapshot = JSON.parse(await panel.getByRole("textbox", { name: "Drawing snapshot" }).inputValue());
    assert.equal(snapshot.objects.length, 1);
    const [arrow] = snapshot.objects;
    const { arc: { center, major, minor } } = arrow;
    const [u, v] = [major, minor].map(point => point.map((n, i) => n - center[i]));
    near(Math.hypot(...v) / Math.hypot(...u), 0.6, 1e-4);
    near(Math.atan2(u[1], u[0]), rotation, 1e-4);
    assert.ok(arrow.arc.angle > 0);
    assert.equal(arrow["equilibrium-ratio"], 2);
    await panel.getByRole("button", { name: "Close drawing commands" }).click();
  };
  await checkAxes();
  for (const file of [cdx, cdxml]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await shafts.first().waitFor({ state: "detached" });
    await open(file);
    await shafts.nth(1).waitFor();
    await checkAxes();
  }
});

test("reshape a short carbonyl arrow through overlapping grips and across the bond", async t => {
  const { page, canvas, tools, tool, point, drag, countBonds } = await drawing(t);
  const carbon = [570, 285], oxygen = [570, 249];
  await tool("Double bond");
  await drag(carbon, oxygen);
  await countBonds(1);
  await tool("Bond");
  await drag(carbon, [539, 303]);
  await drag(carbon, [601, 303]);
  await countBonds(3);
  await tool("Select");
  await page.mouse.move(...await point(oxygen));
  await canvas.press("o");
  await canvas.getByText("O", { exact: true }).waitFor();

  await arrowStyle(tools, "Curved arrow");
  await page.getByRole("slider", { name: "New arrow bend" }).fill("45");
  await page.mouse.move(...await point([570, 267]));
  await page.mouse.down();
  await page.mouse.move(...await point(oxygen), { steps: 5 });
  await canvas.locator("[data-curve-contact]").nth(1).waitFor();
  await page.mouse.up();
  await canvas.locator("[data-curve-contact]").first().waitFor({ state: "detached" });

  const shaft = canvas.locator('path[fill="none"][stroke-width]').first();
  const grip = name => canvas.locator(`[data-arrow-handle=":${name}"]`);
  const gripPoint = name => grip(name).evaluate(handle => {
    const p = new DOMPoint(handle.cx.baseVal.value, handle.cy.baseVal.value).matrixTransform(handle.getScreenCTM());
    return [p.x, p.y];
  });
  const pathData = () => shaft.getAttribute("d");
  const original = await pathData();
  const [x, y] = await gripPoint("bend");
  await page.mouse.move(x, y);
  await page.mouse.wheel(0, 950);
  await page.waitForFunction(() => document.querySelector("[data-canvas-layer]")?.getScreenCTM().a < 1.05);
  const tail = await gripPoint("from");
  const [gx, gy] = await gripPoint("bend");
  assert.ok(Math.hypot(tail[0] - gx, tail[1] - gy) < 7);
  await page.mouse.move(gx, gy);
  await grip("bend").and(canvas.locator("[data-active-arrow-handle]")).waitFor();
  await page.mouse.down();
  await page.mouse.move(gx + 15, gy + 4, { steps: 5 });
  await page.mouse.up();
  assert.notEqual(await pathData(), original);
  assert.deepEqual(await gripPoint("from"), tail);
  await canvas.press("Control+z");
  await grip("bend").waitFor({ state: "detached" });
  assert.equal(await pathData(), original);

  // Zoom back around the same artwork and reshape it using the centre handle.
  await page.mouse.wheel(0, -950);
  await page.waitForFunction(() => document.querySelector("[data-canvas-layer]")?.getScreenCTM().a > 2.4);
  const onShaft = await shaft.evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  await page.mouse.click(...onShaft);
  const [bendX, bendY] = await gripPoint("bend");
  await page.mouse.move(bendX, bendY);
  await page.mouse.down();
  await page.mouse.move(bendX - 25, bendY, { steps: 10 });
  await page.mouse.up();

  const label = await canvas.getByText("O", { exact: true }).boundingBox();
  assert.ok((await gripPoint("from"))[0] < label.x + label.width / 2 - 5);
  assert.ok((await gripPoint("to"))[0] < label.x - 1);
  const reshaped = await pathData();
  assert.notEqual(reshaped, original);
  const length = await shaft.evaluate((path, box) => {
    const length = path.getTotalLength();
    if (!(length > 0 && length < 35)) throw new Error(`Unexpected shaft length ${length}`);
    for (let i = 0; i <= 100; i++) {
      const p = path.getPointAtLength(length * i / 100).matrixTransform(path.getScreenCTM());
      if (p.x > box.x && p.x < box.x + box.width && p.y > box.y && p.y < box.y + box.height) {
        throw new Error("Arrow crossed its oxygen label");
      }
    }
    return length;
  }, label);
  await screenshot(page, "standalone-carbonyl-reshaped.png");
  await canvas.press("Control+z");
  await grip("bend").waitFor({ state: "detached" });
  assert.equal(await pathData(), original);
  await canvas.press("Control+Shift+z");
  await page.waitForFunction(d => document.querySelector('svg.canvas path[fill="none"][stroke-width]')?.getAttribute("d") === d, reshaped);

  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption("cdxml");
  const [download] = await Promise.all([
    page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save CDXML", exact: true }).click(),
  ]);
  const name = "short-carbonyl-arc.cdxml";
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await download.saveAs(resolve(folder, name));
  const buffer = await readFile(await download.path());
  await tools.getByText("File", { exact: true }).click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await shaft.waitFor({ state: "detached" });
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/xml", buffer });
  await countBonds(3);
  await shaft.waitFor();
  near(await shaft.evaluate(path => path.getTotalLength()), length, 0.2);
});

test("shorten, reverse the span, and retarget a curved arrow by its head", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const oxygen = [570, 249];
  const carbon = [570, 285];
  await tool("Double bond");
  await drag(carbon, oxygen);
  await countBonds(1);
  await tool("Bond");
  await drag(carbon, [539, 303]);
  await drag(carbon, [601, 303]);
  await countBonds(3);
  await tool("Select");
  await page.mouse.move(...await point(oxygen));
  await canvas.press("o");
  const label = canvas.getByText("O", { exact: true });
  await label.waitFor();

  await arrowStyle(tools, "Curved arrow");
  await drag([380, 220], [630, 220]);
  await tool("Select");
  const shaft = canvas.locator('path[fill="none"][stroke-width]');
  const shape = () => canvas.locator("[data-arrow-handle]").evaluateAll(handles => {
    const positions = Object.fromEntries(handles.map(handle => [
      handle.getAttribute("data-arrow-handle"),
      [handle.cx.baseVal.value, handle.cy.baseVal.value],
    ]));
    const { ":from": tail, ":to": head, ":bend": bend } = positions;
    const [x, y] = head.map((value, i) => value - tail[i]);
    const rise = (x * (bend[1] - tail[1]) - y * (bend[0] - tail[0])) / (x * x + y * y);
    return { tail, head, rise };
  });
  const screen = name => canvas.locator(`[data-arrow-handle=":${name}"]`).evaluate(handle => {
    const p = new DOMPoint(handle.cx.baseVal.value, handle.cy.baseVal.value).matrixTransform(handle.getScreenCTM());
    return [p.x, p.y];
  });
  const path = () => shaft.getAttribute("d");
  const length = () => shaft.evaluate(p => p.getTotalLength());
  const waitPath = value => page.waitForFunction(d =>
    document.querySelector('svg.canvas path[fill="none"][stroke-width]')?.getAttribute("d") === d, value);
  const startHeadDrag = async () => {
    await page.mouse.move(...await screen("to"));
    await page.mouse.down();
  };
  const original = await shape();
  const originalPath = await path();
  near(original.rise, 0.2, 1e-4);

  await startHeadDrag();
  await page.mouse.move(...await point([440, 235]), { steps: 9 });
  const shortened = await shape();
  assert.deepEqual(shortened.tail, original.tail);
  near(shortened.rise, original.rise, 1e-4);
  assert.ok(await length() < 30);
  await page.mouse.move(...await point([320, 221]), { steps: 10 });
  const crossed = await shape();
  assert.deepEqual(crossed.tail, original.tail);
  near(crossed.rise, original.rise, 1e-4);
  assert.ok(crossed.head[0] < crossed.tail[0]);
  assert.ok(await length() < 30);
  await page.mouse.move(...await screen("from"), { steps: 5 });
  await page.mouse.up();
  await waitPath(originalPath);

  const contact = canvas.locator("[data-curve-contact]");
  await startHeadDrag();
  await page.mouse.move(...await point(oxygen), { steps: 10 });
  await contact.waitFor();
  const pending = await path();
  await page.keyboard.down("Control");
  await contact.waitFor({ state: "detached" });
  assert.notEqual(await path(), pending);
  await page.keyboard.up("Control");
  await contact.waitFor();
  assert.equal(await path(), pending);
  await canvas.press("Escape");
  await page.mouse.up();
  await waitPath(originalPath);

  await startHeadDrag();
  await page.mouse.move(...await point(oxygen), { steps: 10 });
  await contact.waitFor();
  await page.mouse.up();
  await contact.waitFor({ state: "detached" });
  const fitted = await shape();
  near(fitted.rise, original.rise, 1e-4);
  assert.deepEqual(fitted.tail, original.tail);
  const labelBox = await label.boundingBox();
  const [hx, hy] = await screen("to");
  assert.ok(hx < labelBox.x - 1 || hy < labelBox.y - 1 || hy > labelBox.y + labelBox.height + 1);
  const fittedPath = await path();

  await page.mouse.move(...await screen("from"));
  await page.mouse.down();
  await page.mouse.move(...await point(oxygen), { steps: 5 });
  const crowded = canvas.locator('[data-curve-contact="blocked"]');
  await crowded.waitFor();
  await waitPath(fittedPath);
  await page.getByRole("status").getByText(/Leave more space between the arrow ends/).waitFor();
  await screenshot(page, "crowded-endpoint-preview.png");
  await page.keyboard.down("Control");
  await crowded.waitFor({ state: "detached" });
  const freelyPlaced = await path();
  assert.notEqual(freelyPlaced, fittedPath);
  await page.keyboard.up("Control");
  await crowded.waitFor();
  await waitPath(fittedPath);
  await page.mouse.up();
  await waitPath(fittedPath);

  await canvas.press("Control+z");
  await waitPath(originalPath);
  await canvas.press("Control+Shift+z");
  await waitPath(fittedPath);

  await page.mouse.click(...await shaft.evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  }));
  const override = process.platform === "darwin" ? "Meta" : "Control";
  await page.keyboard.down(override);
  await page.mouse.move(...await screen("from"));
  await page.mouse.down();
  await page.mouse.move(...await point(oxygen));
  await waitPath(freelyPlaced);
  await page.mouse.up();
  await page.keyboard.up(override);
  await waitPath(freelyPlaced);
  await canvas.press("Control+z");
  await waitPath(fittedPath);

  await click(800, 450);
  await screenshot(page, "retargeted-mechanism-arrow.png");
  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption("cdxml");
  const [download] = await Promise.all([
    page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save CDXML", exact: true }).click(),
  ]);
  const name = "retargeted-mechanism-arrow.cdxml";
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await download.saveAs(resolve(folder, name));
  const buffer = await readFile(await download.path());
  const xml = new DOMParser().parseFromString(buffer.toString(), "application/xml");
  const exportedArrow = xml.getElementsByTagName("arrow").item(0);
  const exportedOxygen = Array.from(xml.getElementsByTagName("n")).find(node => node.getAttribute("Element") === "8");
  assert.equal(exportedOxygen.getElementsByTagName("objecttag").item(0).getAttribute("Name"),
    "/molsketch/arrow-anchor/to/" + exportedArrow.getAttribute("id"));
  near(Number(exportedArrow.getAttribute("AngularSize")), 87.2, 0.2);
  const beforeReopen = await length();
  await tools.getByText("File", { exact: true }).click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await shaft.waitFor({ state: "detached" });
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/xml", buffer });
  await countBonds(3);
  await shaft.waitFor();
  near(await length(), beforeReopen, 0.14);
});

test("erase a sweep of bonds and annotations with one undo", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  await tool("Bond");
  for (const row of [205, 275, 345]) await drag([420, row], [456, row]);
  await drag([456, 345], [487, 327]);
  await countBonds(4);
  await tool("Select");
  await page.mouse.move(...await point([456, 275]));
  await canvas.press("o");
  const alcohol = canvas.getByText("OH", { exact: true });
  await alcohol.waitFor();
  await tool("Ring");
  await click(700, 275);
  await countBonds(10);
  await tool("Arrow");
  await drag([360, 410], [530, 410]);
  const shaft = canvas.locator('path[fill="none"][stroke-width]');
  await shaft.waitFor({ state: "attached" });
  await tool("Text");
  await click(386, 467);
  const caption = page.getByRole("dialog", { name: "Place caption" });
  const note = canvas.getByText("Remove this note", { exact: true });
  await caption.getByRole("textbox", { name: "Caption" }).fill("Remove this note");
  await caption.getByRole("button", { name: "Place", exact: true }).click();
  await note.waitFor();
  const originalBonds = await lineGeometry(canvas);
  const ringBonds = originalBonds.slice(-6);

  await tool("Eraser");
  const eraser = tools.getByRole("button", { name: "Eraser", exact: true });
  await page.mouse.move(...await point([438, 205]));
  await canvas.locator('[data-erase-target="bonds"] line[stroke="#B53D36"]').waitFor({ state: "attached" });
  await screenshot(page, "erase-sweep-target.png");
  const sweep = async () => {
    await page.mouse.move(...await point([438, 183]));
    await page.mouse.down();
    // One move between the endpoints must still hit the intervening items.
    await page.mouse.move(...await point([438, 482]));
    await countBonds(7);
    await note.waitFor({ state: "detached" });
    await shaft.waitFor({ state: "detached" });
  };
  await sweep();
  await canvas.press("Escape");
  await page.mouse.up();
  await countBonds(10);
  assert.deepEqual(await lineGeometry(canvas), originalBonds);
  await alcohol.waitFor();
  await note.waitFor();
  assert.equal(await eraser.getAttribute("aria-pressed"), "true");

  await sweep();
  await page.mouse.up();
  await countBonds(7);
  assert.deepEqual((await lineGeometry(canvas)).slice(-6), ringBonds);
  assert.equal(await canvas.getByText("CH4", { exact: true }).count(), 0);
  await canvas.press("Control+z");
  await countBonds(10);
  await note.waitFor();
  await shaft.waitFor({ state: "attached" });
  await canvas.press("Control+Shift+z");
  await countBonds(7);
  await note.waitFor({ state: "detached" });
  await shaft.waitFor({ state: "detached" });
  await canvas.press("Escape");
  await tools.getByRole("button", { name: "Eraser", exact: true, pressed: false }).waitFor();
  await canvas.press("Shift+Delete");
  await tools.getByRole("button", { name: "Eraser", exact: true, pressed: true }).waitFor();
  await canvas.press("Escape");
  await tools.getByRole("button", { name: "Eraser", exact: true, pressed: false }).waitFor();
  await screenshot(page, "erase-sweep-result.png");

  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption("cdxml");
  const [download] = await Promise.all([
    page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save CDXML", exact: true }).click(),
  ]);
  const name = "erase-sweep-result.cdxml";
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await download.saveAs(resolve(folder, name));
  const file = await readFile(await download.path());
  const xml = new DOMParser().parseFromString(file.toString(), "application/xml");
  const fragments = Array.from(xml.getElementsByTagName("fragment"));
  assert.deepEqual(fragments.map(f => f.getElementsByTagName("n").length).sort(), [1, 2, 6]);
  assert.equal(fragments.find(f => f.getElementsByTagName("n").length === 1).getElementsByTagName("n")[0]
    .getAttribute("Element"), "8");
  assert.equal(xml.getElementsByTagName("arrow").length, 0);

  await tools.getByText("File", { exact: true }).click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/xml", buffer: file });
  await countBonds(7);
  assert.equal(await canvas.getByText("CH4", { exact: true }).count(), 0);
});

test("preview geometry cleanup from a bond and keep its mechanism arrow attached", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const carbon = [570, 285], oxygen = [570, 215], piStroke = [576, 250];
  await tool("Double bond");
  await page.keyboard.down("Alt");
  await drag(carbon, oxygen);
  await page.keyboard.up("Alt");
  await countBonds(1);
  await tool("Bond");
  await drag(carbon, [539, 303]);
  await drag(carbon, [601, 303]);
  await page.keyboard.down("Alt");
  await drag([863, 325], [929, 341]);
  await page.keyboard.up("Alt");
  await countBonds(4);
  await tool("Select");
  await page.mouse.move(...await point(oxygen));
  await canvas.press("o");
  const label = canvas.getByText("O", { exact: true });
  await label.waitFor();

  await arrowStyle(tools, "Curved arrow");
  await page.getByRole("slider", { name: "New arrow bend" }).fill("45");
  await page.mouse.move(...await point(piStroke));
  await page.mouse.down();
  await page.mouse.move(...await point(oxygen), { steps: 5 });
  await canvas.locator("[data-curve-contact]").nth(1).waitFor();
  await page.mouse.up();
  await canvas.locator("[data-curve-contact]").first().waitFor({ state: "detached" });
  await tool("Select");
  await click(1090, 450);

  const shaft = canvas.locator('path[fill="none"][stroke-width]').first();
  const measure = async () => ({
    path: await shaft.getAttribute("d"),
    bonds: await lineGeometry(canvas),
    y: await label.evaluate(node => node.getBoundingClientRect().top
      - node.closest("svg").getBoundingClientRect().top),
    head: await shaft.evaluate(path => {
      const head = path.nextElementSibling;
      return head.getPointAtLength(0).matrixTransform(head.getScreenCTM()).y
        - path.closest("svg").getBoundingClientRect().top;
    }),
  });
  const original = await measure();
  const check = async expected => {
    await page.waitForFunction(d => document.querySelector('svg.canvas path[fill="none"][stroke-width]')
      ?.getAttribute("d") === d, expected.path);
    const actual = await measure();
    assert.deepEqual(actual.bonds, expected.bonds);
    near(actual.y, expected.y, 0.05);
    near(actual.head, expected.head, 0.05);
  };
  const panel = page.getByRole("region", { name: "Geometry cleanup preview" });
  const open = async () => {
    await page.mouse.click(...await point([552, 295]), { button: "right" });
    await page.getByRole("menuitem", { name: "Clean up molecule…", exact: true }).click();
    await panel.getByRole("button", { name: "After", exact: true, pressed: true }).waitFor();
  };
  async function save(name) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption("cdxml");
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: "Save CDXML", exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return readFile(await download.path());
  }
  if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) await save("distorted-ketone.cdxml");

  await open();
  const cleaned = await measure();
  assert.notEqual(cleaned.path, original.path);
  assert.ok(cleaned.y - original.y > 15);
  near(cleaned.head - original.head, cleaned.y - original.y, 0.1);
  assert.deepEqual(cleaned.bonds.at(-1), original.bonds.at(-1));
  await panel.getByRole("button", { name: "Before", exact: true }).click();
  await check(original);
  await panel.getByRole("button", { name: "After", exact: true }).click();
  await check(cleaned);
  await click(1090, 450);
  await panel.waitFor({ state: "detached" });
  await check(original);

  await open();
  await panel.getByRole("button", { name: "Apply cleanup", exact: true }).click();
  await panel.waitFor({ state: "detached" });
  await check(cleaned);
  await canvas.press("Control+z");
  await check(original);
  await canvas.press("Control+Shift+z");
  await check(cleaned);
  await click(1090, 450);
  await screenshot(page, "cleanup-mechanism.png");

  const name = "cleanup-mechanism.cdxml";
  const buffer = await save(name);
  const length = await shaft.evaluate(path => path.getTotalLength());
  await tools.getByText("File", { exact: true }).click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/xml", buffer });
  await countBonds(4);
  await label.waitFor();
  await shaft.waitFor();
  near(await shaft.evaluate(path => path.getTotalLength()), length, 0.25);
});

test("draw, link and reopen a two-step route with a fused ring and a mechanism arrow", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  await tool("Benzene");
  for (const x of [135, 490, 845]) await click(x, 255);
  await countBonds(18);
  await tool("5-ring");
  await drag([481, 224], [481, 189]);
  await countBonds(22);

  await tool("Ring fill");
  await fillColour(tools, "#E7EEE1");
  await page.mouse.move(...await point([490, 255]));
  await canvas.locator("[data-ring-fill-target]").waitFor();
  await click(490, 255);
  const fill = canvas.locator("[data-ring-fill]");
  await fill.waitFor();
  assert.equal(await fill.getAttribute("fill"), "#E7EEE1");

  await tool("Arrow");
  await drag([230, 255], [383, 255]);
  await drag([580, 255], [728, 255]);
  await tool("Text");
  const caption = page.getByRole("dialog", { name: "Place caption" });
  for (const [x, label] of [[270, "Step A"], [616, "Step B"]]) {
    await click(x, 209);
    await caption.getByRole("textbox", { name: "Caption" }).fill(label);
    await caption.getByRole("button", { name: "Place", exact: true }).click();
  }

  await arrowStyle(tools, "Curved arrow");
  await drag([457, 351], [526, 351]);
  const bend = canvas.locator('[data-arrow-handle=":bend"]');
  await bend.hover();
  const handle = await bend.boundingBox();
  const arrowId = await bend.getAttribute("data-arrow-id");
  const box = await canvas.boundingBox();
  const start = [handle.x + handle.width / 2 - box.x, handle.y + handle.height / 2 - box.y];
  assert.ok(start[1] > 351);
  const ends = () => canvas.locator('[data-arrow-handle=":from"], [data-arrow-handle=":to"]')
    .evaluateAll(handles => handles.map(handle => [handle.cx.baseVal.value, handle.cy.baseVal.value]));
  const anchors = await ends();
  await tool("Select");
  await page.getByRole("button", { name: "Reverse arrow", exact: true }).click();
  await page.waitForFunction(([x, y]) => {
    const handle = document.querySelector('[data-arrow-handle=":from"]');
    return handle?.cx.baseVal.value === x && handle?.cy.baseVal.value === y;
  }, anchors[1]);
  assert.deepEqual(await ends(), [...anchors].reverse());
  const reversed = await bend.boundingBox();
  near(reversed.y, handle.y, 0.01);

  await arrowStyle(tools, "Curved arrow");
  assert.equal(await page.getByRole("slider", { name: "New arrow bend" }).inputValue(), "20");
  await click(558, 410);
  await bend.waitFor({ state: "detached" });
  const shaft = canvas.locator('path[fill="none"][stroke-width]').last();
  const onShaft = await shaft.evaluate(path => {
    const point = path.getPointAtLength(path.getTotalLength() * 0.23).matrixTransform(path.getScreenCTM());
    return [point.x, point.y];
  });
  const grip = [onShaft[0] - box.x, onShaft[1] - box.y];
  await page.mouse.click(...onShaft);
  const bendBox = await bend.boundingBox();
  const bendPoint = [bendBox.x + bendBox.width / 2 - box.x, bendBox.y + bendBox.height / 2 - box.y];
  await drag(bendPoint, [grip[0], grip[1] - 42]);
  await page.waitForFunction(y => {
    const handle = document.querySelector('[data-arrow-handle=":bend"]');
    return handle?.getBoundingClientRect().bottom < y;
  }, box.y + 351);
  assert.equal(await bend.getAttribute("data-arrow-id"), arrowId);
  assert.deepEqual(await ends(), [...anchors].reverse());
  const reshapedPath = await shaft.getAttribute("d");
  await screenshot(page, "standalone-reshaped-mechanism-arrow.png");
  await tool("Select");
  await click(950, 440);

  const open = page.getByRole("button", { name: "Reaction steps…", exact: true });
  const scheme = page.getByRole("region", { name: "Reaction scheme editor" });
  const products = canvas.locator('[data-reaction-role="products"]');
  await canvas.press("a");
  await open.click();
  await scheme.getByText("Click an arrow to add a step").waitFor();
  await click(320, 255);
  await scheme.getByRole("button", { name: "Suggest roles", exact: true }).click();
  await products.waitFor();
  await scheme.getByRole("button", { name: "Cancel", exact: true }).click();
  await scheme.waitFor({ state: "detached" });
  await page.getByRole("group", { name: "Arrow drawing options" }).waitFor();

  await tool("Lasso");
  await page.mouse.move(...await point([80, 160]));
  await page.mouse.down();
  for (const corner of [[905, 160], [905, 420], [80, 420], [80, 160]]) {
    await page.mouse.move(...await point(corner));
  }
  await page.mouse.up();
  await canvas.locator("[data-transform-frame]").waitFor();
  await open.click();
  await scheme.getByText("Review suggested roles", { exact: false }).waitFor();
  const chooser = scheme.getByLabel("Reaction step", { exact: true });
  assert.equal(await chooser.locator("option").count(), 2);
  assert.ok((await scheme.boundingBox()).height < 92);
  await chooser.selectOption("1");
  await products.waitFor();
  await scheme.getByRole("button", { name: "Products", exact: true }).click();
  await scheme.getByText("Click a product molecule").waitFor();
  await click(809, 255);
  await products.waitFor({ state: "detached" });
  await click(809, 255);
  await products.waitFor();
  await screenshot(page, "standalone-reaction-roles.png");
  await scheme.getByRole("button", { name: "Apply scheme" }).click();
  await page.getByText("Reaction scheme saved", { exact: true }).waitFor();
  await click(950, 440);
  await screenshot(page, "standalone-two-step-route.png");

  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption("cdxml");
  const [download] = await Promise.all([
    page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save CDXML" }).click(),
  ]);
  const xml = new DOMParser().parseFromString(await readFile(await download.path(), "utf8"), "application/xml");
  const steps = Array.from(xml.getElementsByTagName("step"));
  assert.equal(steps.length, 2);
  assert.equal(steps[0].getAttribute("ReactionStepProducts"), steps[1].getAttribute("ReactionStepReactants"));
  const used = new Set(steps.map(step => step.getAttribute("ReactionStepArrows")));
  assert.equal(used.size, 2);
  assert.equal(Array.from(xml.getElementsByTagName("arrow")).filter(arrow => !used.has(arrow.getAttribute("id"))).length, 1);

  await page.reload();
  await countBonds(22);
  await fill.waitFor();
  await canvas.getByText("Step B", { exact: true }).waitFor();
  assert.equal(await shaft.getAttribute("d"), reshapedPath);
  await click(320, 255);
  await open.click();
  await chooser.selectOption("1");
  assert.equal(await chooser.locator("option").count(), 2);
  await products.waitFor();
});

test("draw both reaction arrows in the gaps of a three-molecule route", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const highlights = canvas.locator("[data-arrow-participant]");
  const status = page.getByRole("status");
  for (const [name, x] of [["Benzene", 190], ["Ring", 572], ["5-ring", 950]]) {
    await tool(name);
    await click(x, 350);
  }
  await countBonds(17);
  await tool("Text");
  await click(745, 307);
  const caption = page.getByRole("dialog", { name: "Place caption" });
  await caption.getByRole("textbox", { name: "Caption", exact: true }).fill("EtOH");
  await caption.getByRole("button", { name: "Place", exact: true }).click();
  await canvas.getByText("EtOH", { exact: true }).waitFor();
  await tool("Arrow");

  await drag([300, 350], [468, 350]);
  await shafts.first().waitFor({ state: "attached" });
  assert.equal(await status.getByText("Reaction step linked", { exact: true }).count(), 0);
  await canvas.press("ControlOrMeta+z");
  await shafts.first().waitFor({ state: "detached" });

  await page.mouse.move(...await point([255, 350]));
  await page.mouse.down();
  await page.mouse.move(...await point([508, 350]), { steps: 5 });
  await highlights.nth(1).waitFor();
  await page.keyboard.down("Alt");
  await highlights.first().waitFor({ state: "detached" });
  await page.keyboard.up("Alt");
  await highlights.nth(1).waitFor();
  await screenshot(page, "arrow-in-gap-preview.png");
  await page.mouse.up();
  await status.getByText("Reaction step linked", { exact: true }).waitFor();
  const endpoints = await shafts.first().evaluate(shaft => [shaft, shaft.nextElementSibling].map(path =>
    path.getPointAtLength(0).matrixTransform(path.getScreenCTM()).x));
  near(endpoints[0], (await point([255, 350]))[0], 0.04);
  near(endpoints[1], (await point([508, 350]))[0], 0.04);

  await drag([636, 350], [884, 350]);
  await shafts.nth(1).waitFor({ state: "attached" });
  await tool("Select");
  await canvas.press("ControlOrMeta+z");
  await shafts.nth(1).waitFor({ state: "detached" });
  await canvas.press("ControlOrMeta+Shift+z");
  await shafts.nth(1).waitFor({ state: "attached" });

  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `arrows-in-gaps.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && format !== "smiles") await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }

  const identity = "c1ccccc1>>C1CCCCC1\nC1CCCCC1>>C1CCCC1";
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  const xml = await save("cdxml");
  const steps = new DOMParser().parseFromString(xml.buffer.toString(), "application/xml").getElementsByTagName("step");
  assert.equal(steps.length, 2);
  assert.equal(steps[0].getAttribute("ReactionStepProducts"), steps[1].getAttribute("ReactionStepReactants"));
  assert.ok(steps[1].getAttribute("ReactionStepObjectsAboveArrow"));
  const binary = await save("cdx");
  for (const file of [xml, binary]) {
    const menu = tools.getByText("File", { exact: true });
    await menu.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await menu.click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(17);
    assert.equal((await save("smiles")).buffer.toString().trim(), identity);
    await canvas.getByText("EtOH", { exact: true }).waitFor();
  }
  await screenshot(page, "arrows-in-gaps-reopened.png");
});

test("drag directly between molecules to create one linked route", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  await tool("Benzene");
  for (const x of [190, 495, 800]) await click(x, 255);
  await countBonds(18);
  const rings = await lineGeometry(canvas);
  const arrows = canvas.locator('path[fill="none"][stroke-width]');
  const participants = canvas.locator("[data-arrow-participant]");
  const startDrag = async (from, to) => {
    await page.mouse.move(...await point([from, 255]));
    await page.mouse.down();
    await page.mouse.move(...await point([to, 255]), { steps: 4 });
  };
  await tool("Arrow");
  await startDrag(225, 765);
  await page.getByText("Another molecule is between the arrow ends", { exact: false }).waitFor();
  await page.mouse.up();
  assert.equal(await arrows.count(), 0);

  await startDrag(225, 460);
  await page.getByText("Release to link this reaction step", { exact: false }).waitFor();
  await participants.nth(1).waitFor();
  const clipped = await arrows.getAttribute("d");
  await page.keyboard.down("Alt");
  await participants.first().waitFor({ state: "detached" });
  assert.notEqual(await arrows.getAttribute("d"), clipped);
  await page.keyboard.up("Alt");
  await participants.nth(1).waitFor();
  assert.equal(await arrows.getAttribute("d"), clipped);
  await screenshot(page, "direct-reaction-preview.png");
  await canvas.press("Escape");
  await page.mouse.up();
  await arrows.first().waitFor({ state: "detached" });

  for (const [from, to] of [[190, 495], [530, 765]]) {
    await startDrag(from, to);
    await participants.nth(1).waitFor();
    await page.mouse.up();
    await page.getByText("Reaction step linked", { exact: true }).waitFor();
  }
  const shafts = () => arrows.evaluateAll(paths => paths.map(path => path.getAttribute("d")));
  const linked = await shafts();
  assert.equal(linked.length, 2);
  await canvas.press("Control+z");
  await arrows.nth(1).waitFor({ state: "detached" });
  assert.deepEqual(await shafts(), linked.slice(0, 1));
  await canvas.press("Control+Shift+z");
  await arrows.nth(1).waitFor({ state: "attached" });
  assert.deepEqual(await shafts(), linked);
  assert.deepEqual(await lineGeometry(canvas), rings);
  await tool("Select");
  await click(1080, 445);
  await screenshot(page, "direct-reaction-route.png");

  const files = [];
  for (const format of ["cdxml", "cdx"]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `direct-reaction-route.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    files.push({ name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) });
  }
  const xml = new DOMParser().parseFromString(files[0].buffer.toString("utf8"), "application/xml");
  const [scheme] = Array.from(xml.getElementsByTagName("scheme"));
  const steps = Array.from(scheme.getElementsByTagName("step"));
  assert.equal(steps.length, 2);
  assert.equal(steps[0].getAttribute("ReactionStepProducts"), steps[1].getAttribute("ReactionStepReactants"));
  const arrowById = new Map(Array.from(xml.getElementsByTagName("arrow"), arrow => [arrow.getAttribute("id"), arrow]));
  const fragments = new Map(Array.from(xml.getElementsByTagName("fragment"), fragment => [fragment.getAttribute("id"), fragment]));
  const xs = (step, role) => Array.from(fragments.get(step.getAttribute(role)).getElementsByTagName("n"),
    atom => Number(atom.getAttribute("p").split(" ")[0]));
  for (const step of steps) {
    const arrow = arrowById.get(step.getAttribute("ReactionStepArrows"));
    const tail = Number(arrow.getAttribute("Tail3D").split(" ")[0]);
    const head = Number(arrow.getAttribute("Head3D").split(" ")[0]);
    near(tail - Math.max(...xs(step, "ReactionStepReactants")), 7.19921875, 0.001);
    near(Math.min(...xs(step, "ReactionStepProducts")) - head, 7.19921875, 0.001);
  }

  for (const file of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(18);
    const midpoint = await arrows.first().evaluate(path => {
      const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
      return [p.x, p.y];
    });
    await page.mouse.click(...midpoint);
    await page.getByRole("button", { name: "Reaction steps…", exact: true }).click();
    const editor = page.getByRole("region", { name: "Reaction scheme editor" });
    await editor.getByLabel("Reaction step", { exact: true }).locator("option").nth(1).waitFor({ state: "attached" });
    assert.equal(await editor.getByLabel("Reaction step", { exact: true }).locator("option").count(), 2);
    await editor.getByRole("button", { name: "Cancel", exact: true }).click();
  }
});

async function drawCaptionedRoute({ page, canvas, tool, click, drag, countBonds }) {
  for (const [name, x] of [["Benzene", 200], ["Ring", 560], ["5-ring", 920]]) {
    await tool(name);
    await click(x, 300);
  }
  await countBonds(17);
  await tool("Arrow");
  for (const x of [200, 560]) await drag([x, 300], [x + 360, 300]);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const midpoint = index => shafts.nth(index).evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  const caption = name => canvas.getByText(name, { exact: true });
  await tool("Text");
  const placement = page.getByRole("dialog", { name: "Add reaction condition" });
  const entry = placement.getByRole("textbox", { name: "Reaction condition", exact: true });
  for (const [i, label] of ["Pd/C", "Heat"].entries()) {
    await page.mouse.click(...await midpoint(i));
    await entry.fill(label);
    await entry.press("Enter");
    await placement.waitFor({ state: "detached" });
    await caption(label).waitFor();
  }
  await tool("Select");
  return { shafts, midpoint, caption };
}

test("duplicate an arrow with its own caption and no extra reaction participants", async t => {
  const session = await drawing(t);
  const { page, canvas, tools, tool, click } = session;
  const { shafts, midpoint, caption } = await drawCaptionedRoute(session);
  const original = await lineGeometry(canvas);
  const before = await midpoint(0);
  const labelPoses = () => caption("Pd/C").evaluateAll(labels =>
    labels.map(label => ["x", "y"].map(key => label[key].baseVal.getItem(0).value)));
  await page.mouse.click(...before);
  await canvas.press("ControlOrMeta+d");
  await shafts.nth(2).waitFor({ state: "attached" });
  assert.equal(await caption("Pd/C").count(), 2);
  assert.equal(await caption("Heat").count(), 1);
  await canvas.press("ControlOrMeta+z");
  await shafts.nth(2).waitFor({ state: "detached" });
  assert.equal(await caption("Pd/C").count(), 1);

  await page.mouse.move(...before);
  await page.mouse.down();
  await page.mouse.move(before[0], before[1] + 150, { steps: 5 });
  await page.keyboard.down("Alt");
  await shafts.nth(2).waitFor({ state: "attached" });
  assert.equal(await caption("Pd/C").count(), 2);
  near((await labelPoses())[1][1] - (await labelPoses())[0][1], 60, 0.01);
  const verify = () => page.waitForFunction(n =>
    document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]').length === n, 2);
  await page.keyboard.up("Alt");
  await verify();
  assert.equal(await caption("Pd/C").count(), 1);
  await page.keyboard.down("Alt");
  await shafts.nth(2).waitFor({ state: "attached" });
  await page.mouse.up();
  await page.keyboard.up("Alt");
  assert.deepEqual(await lineGeometry(canvas), original);
  await canvas.press("ControlOrMeta+z");
  await verify();
  assert.equal(await caption("Pd/C").count(), 1);
  await canvas.press("ControlOrMeta+Shift+z");
  await shafts.nth(2).waitFor({ state: "attached" });
  assert.equal(await caption("Pd/C").count(), 2);
  await click(1060, 460);
  await screenshot(page, "duplicate-arrow-with-caption.png");
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption("svg");
    const [download] = await Promise.all([page.waitForEvent("download"), tool("Save SVG")]);
    await download.saveAs(resolve(folder, "duplicate-arrow-with-caption.svg"));
  }
  await canvas.press("ControlOrMeta+Shift+k");
  const snapshot = JSON.parse(await page.getByRole("textbox", { name: "Drawing snapshot" }).inputValue());
  assert.equal(snapshot.schemes[0].steps.length, 2);
  assert.equal(snapshot.objects.filter(object => object.kind === "arrow").length, 3);
  assert.equal(snapshot.nodes.length, 17);
});

test("copy a reaction selection with its chosen captions and both editable steps", async t => {
  const session = await drawing(t);
  const { page, canvas, tools, tool, countBonds } = session;
  const { caption } = await drawCaptionedRoute(session);
  await page.context().grantPermissions(["clipboard-read", "clipboard-write"]);
  await canvas.press("ControlOrMeta+a");
  await caption("Pd/C").click({ modifiers: ["Shift"] });
  const file = tools.getByText("File", { exact: true });
  await file.click();
  await tool("Copy for ChemDraw");
  await page.getByRole("status").getByText(/^CDXML copied\./).waitFor();
  const payload = await page.evaluate(() => navigator.clipboard.readText());
  const check = xml => {
    const drawing = new DOMParser().parseFromString(xml, "application/xml");
    const steps = Array.from(drawing.getElementsByTagName("step"));
    assert.equal(steps.length, 2);
    assert.equal(steps[0].getAttribute("ReactionStepProducts"), steps[1].getAttribute("ReactionStepReactants"));
    assert.ok(!steps[0].getAttribute("ReactionStepObjectsAboveArrow"));
    const labels = [...drawing.getElementsByTagName("t")];
    assert.equal(labels.length, 1);
    assert.equal(labels[0].textContent, "Heat");
    assert.equal(steps[1].getAttribute("ReactionStepObjectsAboveArrow"), labels[0].getAttribute("id"));
  };
  check(payload);
  assert.equal(await caption("Pd/C").count(), 1);
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await writeFile(resolve(folder, "copied-reaction-subset.cdxml"), payload);
  async function save(format, selection = false, prefix = "copied-reaction-subset") {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const label = "Save " + (selection ? "selection as " : "") + format.toUpperCase();
    const [download] = await Promise.all([page.waitForEvent("download"), tool(label)]);
    const name = prefix + "." + format;
    if (folder && selection) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  const native = resolve(import.meta.dirname, "../fixtures/native/copied-reaction-subset.cdxml");
  const copies = [await save("svg", true), await save("cdx", true), native];
  await file.click();
  await tool("New drawing");
  await countBonds(0);
  await canvas.evaluate((element, xml) => {
    const data = new DataTransfer();
    data.setData("text/plain", xml);
    element.dispatchEvent(new ClipboardEvent("paste", { clipboardData: data, bubbles: true, cancelable: true }));
  }, payload);
  await countBonds(17);
  await canvas.press("Escape");
  check((await save("cdxml")).buffer.toString());
  for (const copy of copies) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(copy);
    await countBonds(17);
    await caption("Heat").waitFor();
    assert.equal(await caption("Pd/C").count(), 0);
    check((await save("cdxml")).buffer.toString());
  }

  await canvas.press("ControlOrMeta+a");
  await caption("Heat").click({ modifiers: ["Shift"] });
  const trimmed = await save("cdxml", true, "copy-imported-route-no-captions");
  const xml = new DOMParser().parseFromString(trimmed.buffer.toString(), "application/xml");
  const steps = Array.from(xml.getElementsByTagName("step"));
  assert.equal(steps.length, 2);
  assert.equal(xml.getElementsByTagName("t").length, 0);
  assert.ok(steps.every(step => !step.getAttribute("ReactionStepObjectsAboveArrow")));
});

test("select and duplicate a linked route from its arrow", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  for (const [name, x, y] of [["Benzene", 180, 255], ["Ring", 470, 255],
    ["5-ring", 755, 255], ["Ring", 1040, 380]]) {
    await tool(name);
    await click(x, y);
  }
  await countBonds(23);
  const original = await lineGeometry(canvas);
  await tool("Arrow");
  for (const [a, b] of [[180, 470], [470, 755]]) await drag([a, 255], [b, 255]);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const midpoint = shaft => shaft.evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  const [first, second] = await Promise.all([midpoint(shafts.first()), midpoint(shafts.nth(1))]);
  const condition = page.getByRole("dialog", { name: "Add reaction condition" });
  for (const [position, text] of [[first, "Heat"], [second, "Water"]]) {
    await page.mouse.move(...position);
    await canvas.press("t");
    await condition.getByRole("textbox", { name: "Reaction condition" }).fill(text);
    await condition.getByRole("button", { name: "Place", exact: true }).click();
    await condition.waitFor({ state: "detached" });
  }

  await tool("Select");
  await page.mouse.click(...first);
  await page.getByRole("button", { name: "Reaction steps…", exact: true }).click();
  const scheme = page.getByRole("region", { name: "Reaction scheme editor" });
  await scheme.getByLabel("Pick reaction role").selectOption("atom-map");
  const [ax, ay] = await lineEnd(canvas, 0, 1);
  const [bx, by] = await lineEnd(canvas, 9, 1);
  await page.mouse.click(ax, ay);
  await page.mouse.click(bx, by);
  await scheme.getByRole("button", { name: "Apply scheme", exact: true }).click();
  await scheme.waitFor({ state: "detached" });

  const status = page.getByRole("status");
  const menu = page.getByRole("menu", { name: "Arrow options" });
  await page.mouse.click(...second, { button: "right" });
  await menu.getByRole("menuitem", { name: "Select reaction route", exact: true }).waitFor();
  await menu.getByRole("menuitem", { name: "Select reaction step", exact: true }).click();
  await status.getByText("Reaction step selected", { exact: true }).waitFor();
  const save = async (format, selection = false) => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const label = `Save ${selection ? "selection as " : ""}${format.toUpperCase()}`;
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: label, exact: true }).click()]);
    const name = `selected-reaction-route${selection ? "-only" : ""}.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && ["cdxml", "cdx"].includes(format)) await download.saveAs(resolve(folder, name));
    return { name, buffer: await readFile(await download.path()) };
  };
  const parse = buffer => new DOMParser().parseFromString(buffer.toString(), "application/xml");
  const steps = xml => Array.from(xml.getElementsByTagName("step"));
  assert.equal(steps(parse((await save("cdxml", true)).buffer)).length, 1);
  await page.mouse.move(...first);
  await canvas.press("Space");
  await status.getByText("Reaction step selected", { exact: true }).waitFor();
  assert.equal(steps(parse((await save("cdxml", true)).buffer)).length, 1);
  await page.mouse.move(...second);
  await canvas.press("Shift+F10");
  await menu.getByRole("menuitem", { name: "Select reaction route", exact: true }).click();
  await status.getByText("Reaction route selected", { exact: true }).waitFor();
  assert.equal(steps(parse((await save("cdxml", true)).buffer)).length, 2);
  await canvas.press("Escape");
  await page.mouse.move(...first);
  await canvas.press("Shift+Space");
  await status.getByText("Reaction route selected", { exact: true }).waitFor();
  await screenshot(page, "select-reaction-route.png");
  const selected = parse((await save("cdxml", true)).buffer);
  assert.equal(steps(selected).length, 2);
  assert.equal(selected.getElementsByTagName("fragment").length, 3);
  assert.equal(steps(selected)[0].getAttribute("ReactionStepAtomMap").trim().split(/\s+/).length, 2);

  await page.mouse.move(...first);
  await page.mouse.down();
  await page.keyboard.down("Alt");
  await page.mouse.move(first[0], first[1] + 180, { steps: 6 });
  await countBonds(40);
  await page.mouse.up();
  await page.keyboard.up("Alt");
  assert.deepEqual((await lineGeometry(canvas)).slice(0, original.length), original);
  await canvas.press("Control+z");
  await countBonds(23);
  await canvas.press("Control+Shift+z");
  await countBonds(40);
  await click(1100, 590);
  await screenshot(page, "duplicated-reaction-route.png");
  const checkRoutes = buffer => {
    const xml = parse(buffer);
    const fragments = new Map(Array.from(xml.getElementsByTagName("fragment"), fragment => [
      fragment.getAttribute("id"),
      new Set(Array.from(fragment.getElementsByTagName("n"), atom => atom.getAttribute("id"))),
    ]));
    assert.equal(fragments.size, 7);
    const schemes = Array.from(xml.getElementsByTagName("scheme"));
    assert.equal(schemes.length, 2);
    const captions = new Map(Array.from(xml.getElementsByTagName("t"), node => [node.getAttribute("id"), node.textContent]));
    for (const route of schemes) {
      const [left, right, extra] = steps(route);
      assert.ok(left && right && !extra);
      assert.equal(left.getAttribute("ReactionStepProducts"), right.getAttribute("ReactionStepReactants"));
      assert.equal(captions.get(left.getAttribute("ReactionStepObjectsAboveArrow")), "Heat");
      assert.equal(captions.get(right.getAttribute("ReactionStepObjectsAboveArrow")), "Water");
      const pair = left.getAttribute("ReactionStepAtomMap").trim().split(/\s+/);
      assert.equal(pair.length, 2);
      assert.ok(fragments.get(left.getAttribute("ReactionStepReactants")).has(pair[0]));
      assert.ok(fragments.get(left.getAttribute("ReactionStepProducts")).has(pair[1]));
    }
  };
  const xml = await save("cdxml");
  checkRoutes(xml.buffer);
  const native = await readFile(new URL("../fixtures/native/duplicate-route.cdx", import.meta.url));
  for (const { name, buffer } of [xml, await save("cdx"), { name: "duplicate-route-native.cdx", buffer: native }]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name, buffer, mimeType: "application/octet-stream" });
    await status.getByText(`Opened ${name}`, { exact: false }).waitFor();
    await countBonds(40);
    checkRoutes((await save("cdxml")).buffer);
  }
  await canvas.press("Control+Shift+k");
  const commands = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = commands.getByRole("textbox", { name: "Drawing snapshot" });
  const before = JSON.parse(await snapshot.inputValue());
  const [route] = before.schemes;
  await commands.getByRole("textbox", { name: "Command plan" }).fill(JSON.stringify({
    version: 1, base: before.revision,
    commands: [{ op: "select-reaction", arrow: route.steps[0].arrows[0], scope: "route" }],
  }));
  await commands.getByRole("button", { name: "Preview commands" }).click();
  await commands.getByRole("img", { name: "After commands" }).waitFor();
  await commands.getByRole("button", { name: "Apply commands" }).click();
  const after = JSON.parse(await snapshot.inputValue());
  assert.deepEqual(after.schemes, before.schemes);
  assert.deepEqual(after.bonds, before.bonds);
  assert.equal(after.selection.filter(([kind]) => kind === "nodes").length, 17);
  assert.equal(after.selection.filter(([kind]) => kind === "objects").length, 4);
});

test("restore a manually moved arrow and reconnect its product in a two-step route", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const shaftPaths = () => shafts.evaluateAll(paths => paths.map(path => path.getAttribute("d")));
  const waitForLastShaft = path => page.waitForFunction(path =>
    [...document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]')].at(-1)?.getAttribute("d") === path, path);
  const onShaft = index => shafts.nth(index).evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  const file = tools.getByText("File", { exact: true });
  const save = async (format, name) => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && name) await download.saveAs(resolve(folder, name));
    return readFile(await download.path());
  };
  const identity = async () => (await save("smiles")).toString().trim();
  await tool("Ring");
  for (const x of [175, 775]) await click(x, 300);
  await tool("Benzene");
  await click(475, 300);
  await tool("5-ring");
  await click(775, 480);
  await countBonds(23);
  const bonds = await lineGeometry(canvas);
  await tool("Arrow");
  for (const x of [175, 475]) await drag([x, 300], [x + 300, 300]);
  await shafts.nth(1).waitFor({ state: "attached" });
  await tool("Text");
  await page.mouse.click(...await onShaft(1));
  const condition = page.getByRole("dialog", { name: "Add reaction condition" });
  await condition.getByRole("textbox", { name: "Reaction condition" }).fill("Heat");
  await condition.getByRole("button", { name: "Place", exact: true }).click();
  await tool("Select");
  const selectLastArrow = async () => {
    await click(985, 560);
    await page.mouse.click(...await onShaft(1));
  };
  await selectLastArrow();
  await page.getByRole("button", { name: "Reaction steps…", exact: true }).click();
  const scheme = page.getByRole("region", { name: "Reaction scheme editor" });
  await scheme.getByLabel("Pick reaction role").selectOption("atom-map");
  await click(511, 300);
  await click(739, 300);
  await scheme.getByRole("button", { name: "Apply scheme", exact: true }).click();
  await scheme.waitFor({ state: "detached" });
  const before = await identity();
  assert.match(before, /:1\]/);
  const originalShafts = await shaftPaths();
  const caption = canvas.getByText("Heat", { exact: true });
  const captionY = async () => (await caption.boundingBox()).y;
  const originalY = await captionY();
  const follow = pressed => page.getByRole("button", { name: "Follow molecules", exact: true, pressed });
  await click(985, 560);
  const [shaftX, shaftY] = await onShaft(1);
  await page.mouse.move(shaftX, shaftY);
  await page.mouse.down();
  await page.mouse.move(shaftX, shaftY + 54, { steps: 6 });
  await page.mouse.up();
  await follow(false).waitFor();
  const manualShafts = await shaftPaths();
  const manualY = await captionY();
  assert.equal(manualShafts[0], originalShafts[0]);
  assert.notEqual(manualShafts[1], originalShafts[1]);
  near(manualY - originalY, 54, 0.05);
  assert.equal(await identity(), before);
  await screenshot(page, "reaction-arrow-manual-placement.png");
  if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) await save("cdx", "reaction-arrow-manual-placement.cdx");

  await tool("Bond");
  await drag([625, 282], [625, 318]);
  await countBonds(24);
  await tool("Arrow");
  await selectLastArrow();
  await follow(false).click();
  await page.getByRole("status").getByText("Another molecule is between the arrow ends", { exact: true }).waitFor();
  assert.equal(await follow(false).count(), 1);
  assert.deepEqual(await shaftPaths(), manualShafts);
  await canvas.press("Control+z");
  await countBonds(23);
  await selectLastArrow();

  await follow(false).click();
  await follow(true).waitFor();
  assert.deepEqual(await shaftPaths(), originalShafts, "Follow refits the shaft immediately");
  near(await captionY(), originalY, 0.01);
  await screenshot(page, "reaction-arrow-follow-restored.png");
  await canvas.press("Control+z");
  await waitForLastShaft(manualShafts[1]);
  await tool("Select");
  await selectLastArrow();
  await follow(false).waitFor();
  assert.deepEqual(await shaftPaths(), manualShafts);
  near(await captionY(), manualY, 0.01);

  const handle = canvas.locator('[data-arrow-handle=":to"]');
  const dragEndTo = async destination => {
    await selectLastArrow();
    const from = await handle.evaluate(circle => {
      const p = new DOMPoint(circle.cx.baseVal.value, circle.cy.baseVal.value).matrixTransform(circle.getScreenCTM());
      return [p.x, p.y];
    });
    await page.mouse.move(...from);
    await page.mouse.down();
    await page.mouse.move(...await point(destination), { steps: 6 });
  };
  await dragEndTo([775, 300]);
  await page.getByText("Release to refit the arrow", { exact: false }).waitFor();
  await page.mouse.up();
  await follow(true).waitFor();
  assert.deepEqual(await shaftPaths(), originalShafts);
  assert.equal(await identity(), before);
  await canvas.press("Control+z");
  await waitForLastShaft(manualShafts[1]);

  const retarget = async () => {
    await dragEndTo([775, 480]);
    await page.getByText("Release to replace the product", { exact: false }).waitFor();
    await canvas.locator('[data-arrow-participant="product"]').waitFor();
  };
  await retarget();
  assert.ok(await captionY() > originalY + 40);
  assert.equal((await shaftPaths())[0], originalShafts[0]);
  assert.deepEqual(await lineGeometry(canvas), bonds);
  await page.keyboard.down("Alt");
  await canvas.locator('[data-arrow-participant="product"]').waitFor({ state: "detached" });
  near(await captionY(), manualY, 0.01);
  await page.keyboard.up("Alt");
  await canvas.locator('[data-arrow-participant="product"]').waitFor();
  await screenshot(page, "reaction-retarget-preview.png");
  await canvas.press("Escape");
  await canvas.locator('[data-arrow-participant="product"]').waitFor({ state: "detached" });
  await page.mouse.up();
  assert.deepEqual(await shaftPaths(), manualShafts);
  assert.equal(await identity(), before);
  await retarget();
  await page.mouse.up();
  await follow(true).waitFor();
  const after = "C1CCCCC1>>c1ccccc1\nc1ccccc1>>C1CCCC1\nC1CCCCC1";
  assert.equal(await identity(), after);
  await canvas.press("Control+z");
  assert.equal(await identity(), before);
  assert.deepEqual(await shaftPaths(), manualShafts);
  await canvas.press("Control+Shift+z");
  assert.equal(await identity(), after);
  const files = [];
  for (const format of ["cdx", "cdxml"]) {
    const name = `retargeted-reaction.${format}`;
    files.push({ name, buffer: await save(format, name) });
  }
  files.push({ name: "retargeted-reaction-resaved.cdxml",
    buffer: await readFile(new URL("../fixtures/native/retargeted-reaction.cdxml", import.meta.url)) });
  for (const { name, buffer } of files) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator('input[type="file"]').setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(23);
    assert.equal(await identity(), after);
    await canvas.getByText("Heat", { exact: true }).waitFor();
  }

  await file.click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  await file.click();
  await tools.locator('input[type="file"]').setInputFiles({name: "reaction-arrow-manual.cdx", mimeType: "application/octet-stream",
    buffer: await readFile(new URL("../fixtures/native/reaction-arrow-manual.cdx", import.meta.url))});
  await countBonds(23);
  assert.equal(await identity(), before);
  await selectLastArrow();
  await follow(false).click();
  await follow(true).waitFor();
  const [firstShaft, fittedShaft] = (await shaftPaths()).map(pathPoints);
  near(fittedShaft[0][1], firstShaft[0][1], 0.01);
  assert.equal(await identity(), before);
});

test("place a plus sign to add a co-reactant to an existing two-step route", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  for (const [name, x] of [["5-ring", 108], ["Ring", 300], ["Benzene", 620], ["5-ring", 940]]) {
    await tool(name);
    await click(x, 270);
  }
  await countBonds(22);
  const bonds = await lineGeometry(canvas);
  await tool("Arrow");
  await drag([300, 270], [620, 270]);
  await drag([620, 270], [940, 270]);
  const plus = page.getByRole("button", { name: "Plus sign", exact: true });
  const linked = canvas.locator('[data-plus-link="reactants"]');
  const save = async (format, artifact = false) => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [file] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `added-co-reactant.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && artifact) await file.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await file.path()) };
  };
  const identity = async () => (await save("smiles")).buffer.toString().trim().split(/\n/);
  const before = ["C1CCCCC1>>c1ccccc1", "c1ccccc1>>C1CCCC1", "C1CCCC1"];
  assert.deepEqual(await identity(), before);
  const gap = await point([200, 263]);
  await plus.click();
  await page.mouse.move(...gap);
  await linked.waitFor();
  const sign = await linked.locator("line").first().evaluate(line => {
    const center = new DOMPoint((line.x1.baseVal.value + line.x2.baseVal.value) / 2,
      (line.y1.baseVal.value + line.y2.baseVal.value) / 2).matrixTransform(line.getScreenCTM());
    return [center.x, center.y];
  });
  near(sign[1], (await point([200, 270]))[1], 0.05);
  assert.notEqual(sign[0], gap[0]);
  await screenshot(page, "co-reactant-placement-preview.png");
  await page.keyboard.down("Shift");
  await linked.waitFor({ state: "detached" });
  await page.mouse.click(...gap);
  await page.keyboard.up("Shift");
  assert.deepEqual(await identity(), before);
  await canvas.press("Control+z");

  await plus.click();
  await page.mouse.move(...gap);
  await linked.waitFor();
  await page.mouse.click(...gap);
  await page.getByRole("status").getByText("Reactant and plus sign linked", { exact: true }).waitFor();
  const after = await identity();
  assert.equal(after.length, 2);
  assert.deepEqual(after[0].split(">>")[0].split(".").sort(), ["C1CCCC1", "C1CCCCC1"].sort());
  assert.equal(after[0].split(">>")[1], "c1ccccc1");
  assert.equal(after[1], before[1]);
  assert.deepEqual(await lineGeometry(canvas), bonds);
  await canvas.press("Control+z");
  assert.deepEqual(await identity(), before);
  await canvas.press("Control+Shift+z");
  assert.deepEqual(await identity(), after);
  await click(1080, 460);
  await screenshot(page, "co-reactant-linked.png");
  const files = [await save("cdxml", true), await save("cdx", true)];
  const xml = new DOMParser().parseFromString(files[0].buffer.toString(), "application/xml");
  const [first, second] = Array.from(xml.getElementsByTagName("step"));
  const id = first.getAttribute("ReactionStepPlusses");
  assert.ok(id);
  assert.equal(Array.from(xml.getElementsByTagName("t")).find(t => t.getAttribute("id") === id)?.textContent, "+");
  assert.ok(!second.getAttribute("ReactionStepPlusses"));

  // The toolbar sign can be unlinked before it has ever been saved as a caption.
  await tool("Select");
  await page.mouse.click(...sign, { button: "right" });
  await page.getByRole("menuitem", { name: "Unlink plus sign", exact: true }).click();
  await page.getByRole("status").getByText("Plus sign unlinked", { exact: true }).waitFor();
  assert.deepEqual(await identity(), after);
  const detached = new DOMParser().parseFromString((await save("cdxml")).buffer.toString(), "application/xml");
  assert.ok(!detached.getElementsByTagName("step")[0].getAttribute("ReactionStepPlusses"));
  await canvas.press("ControlOrMeta+z");

  files.push({ name: "added-co-reactant-native.cdx", mimeType: "application/octet-stream",
    buffer: await readFile(new URL("../fixtures/native/added-co-reactant.cdx", import.meta.url)) });
  for (const file of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(22);
    assert.deepEqual(await identity(), after);
    await tool("Select");
    const shaft = await canvas.locator('path[fill="none"][stroke-width]').first().evaluate(path => {
      const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
      return [p.x, p.y];
    });
    await page.mouse.click(...shaft);
    await page.getByRole("button", { name: "Reaction steps…", exact: true }).click();
    const scheme = page.getByRole("region", { name: "Reaction scheme editor" });
    const step = scheme.getByLabel("Reaction step", { exact: true });
    const role = canvas.locator('[data-reaction-role="pluses"]');
    await step.selectOption("0");
    await role.waitFor();
    assert.equal(await role.count(), 1);
    await step.selectOption("1");
    await role.waitFor({ state: "detached" });
    await scheme.getByRole("button", { name: "Cancel", exact: true }).click();
  }
});

test("place and drag plus signs on the two sides of a curved reaction route", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  for (const [name, x] of [["5-ring", 95], ["Ring", 260], ["Benzene", 515], ["5-ring", 785], ["Ring", 955]]) {
    await tool(name);
    await click(x, 350);
  }
  await countBonds(28);
  const bonds = await lineGeometry(canvas);
  const shafts = canvas.locator('[data-canvas-layer] path[fill="none"][stroke-width]');
  const save = format => saveChainFixture(page, tools, "curved-route-separators", format);
  const identity = async () => (await save("smiles")).buffer.toString().trim().split(/\n/).sort();
  await tool("Arrow");
  await drag([260, 350], [515, 350]);
  await drag([515, 350], [785, 350]);
  await shafts.nth(1).waitFor({ state: "attached" });
  await tool("Select");
  const bend = canvas.locator('[data-arrow-handle=":bend"]');
  const midpoint = index => shafts.nth(index).evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  for (const [index, displacement] of [[0, -75], [1, 84]]) {
    await click(1100, 520);
    await bend.waitFor({ state: "detached" });
    const center = await midpoint(index);
    await page.mouse.click(...center);
    const grip = await bend.evaluate(circle => {
      const p = new DOMPoint(circle.cx.baseVal.value, circle.cy.baseVal.value).matrixTransform(circle.getScreenCTM());
      return [p.x, p.y];
    });
    await page.mouse.move(...grip);
    await page.mouse.down();
    await page.mouse.move(grip[0], grip[1] + displacement, { steps: 6 });
    await page.mouse.up();
    const diff = (await midpoint(index))[1] - center[1];
    assert.ok(diff * Math.sign(displacement) > 60, `Arrow ${index + 1} should bow by over 60 pixels`);
  }
  await click(1100, 520);
  await bend.waitFor({ state: "detached" });
  const curveData = () => shafts.evaluateAll(paths => paths.map(path => path.getAttribute("d")));
  const samples = async () => {
    const [[x, y]] = await lineGeometry(canvas);
    return shafts.evaluateAll((paths, [x, y]) => paths.flatMap(path =>
      [0, 0.25, 0.5, 0.75, 1].flatMap(t => {
        const p = path.getPointAtLength(t * path.getTotalLength());
        return [p.x - x, p.y - y];
      })), [x, y]);
  };
  const curvePositions = await samples();
  const curved = await curveData();
  assert.equal(curved.length, 2);
  curved.forEach(path => assert.match(path, /[AC]/));
  const before = await identity();
  assert.deepEqual(before, ["C1CCCC1.C1CCCCC1", "C1CCCCC1>>c1ccccc1", "c1ccccc1>>C1CCCC1"].sort());

  await tool("Arrow");
  const plus = page.getByRole("button", { name: "Plus sign", exact: true });
  await plus.click();
  const left = await point([175, 343]);
  const incoming = canvas.locator('[data-plus-link="reactants"]');
  await page.mouse.move(...left);
  await incoming.waitFor();
  await page.keyboard.down("Shift");
  await incoming.waitFor({ state: "detached" });
  await page.keyboard.up("Shift");
  await incoming.waitFor();
  await page.mouse.click(...left);
  const status = page.getByRole("status");
  await status.getByText("Reactant and plus sign linked", { exact: true }).waitFor();
  const withReactant = await identity();
  assert.equal(withReactant.length, 3);
  assert.ok(withReactant.some(line =>
    ["C1CCCC1.C1CCCCC1>>c1ccccc1", "C1CCCCC1.C1CCCC1>>c1ccccc1"].includes(line)));

  await plus.click();
  await click(870, 510);
  await tool("Select");
  const right = [867, 343];
  const outgoing = canvas.locator('[data-plus-drop="products"]');
  await page.mouse.move(...await point([870, 510]));
  await page.mouse.down();
  await page.mouse.move(...await point(right), { steps: 7 });
  await outgoing.waitFor();
  await canvas.press("Escape");
  await outgoing.waitFor({ state: "detached" });
  await page.mouse.up();
  assert.deepEqual(await identity(), withReactant);
  await drag([870, 510], right);
  await status.getByText("Product and plus sign linked", { exact: true }).waitFor();
  const both = await identity();
  assert.equal(both.length, 2);
  assert.ok(both.some(line =>
    ["c1ccccc1>>C1CCCC1.C1CCCCC1", "c1ccccc1>>C1CCCCC1.C1CCCC1"].includes(line)));
  assert.deepEqual(await lineGeometry(canvas), bonds);
  assert.deepEqual(await curveData(), curved);

  await canvas.press("ControlOrMeta+z");
  assert.deepEqual(await identity(), withReactant);
  await canvas.press("ControlOrMeta+Shift+z");
  assert.deepEqual(await identity(), both);
  await click(1100, 520);
  await screenshot(page, "curved-route-separators.png");
  const file = tools.getByText("File", { exact: true });
  const sources = [await save("cdxml"), await save("cdx"), await save("svg")];
  for (const source of sources) {
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(source);
    await status.getByText(`Opened ${source.name}`, { exact: false }).waitFor();
    await countBonds(28);
    assert.deepEqual(await identity(), both);
    const reopened = await curveData();
    assert.equal(reopened.length, 2);
    reopened.forEach(path => assert.match(path, /[AC]/));
    (await samples()).forEach((position, i) => near(position, curvePositions[i], 0.04));
    const xml = new DOMParser().parseFromString((await save("cdxml")).buffer.toString(), "application/xml");
    const signs = [...xml.getElementsByTagName("step")].map(step => step.getAttribute("ReactionStepPlusses"));
    assert.equal(new Set(signs.filter(Boolean)).size, 2);
  }
});

test("drag a free plus sign to add a coproduct without redrawing the route", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  for (const [name, x] of [["Benzene", 140], ["Ring", 420], ["5-ring", 700], ["Benzene", 880]]) {
    await tool(name);
    await click(x, 258);
  }
  await countBonds(23);
  const bonds = await lineGeometry(canvas);
  await tool("Arrow");
  await drag([140, 258], [420, 258]);
  await drag([420, 258], [700, 258]);

  await tool("Text");
  await click(792, 410);
  const caption = page.getByRole("dialog", { name: "Place caption", exact: true });
  await caption.getByRole("textbox", { name: "Caption", exact: true }).fill("+");
  await textSettings(caption);
  await caption.getByRole("spinbutton", { name: "Caption size in points" }).fill("12");
  await caption.getByRole("combobox", { name: "Caption alignment" }).selectOption("middle");
  await caption.getByRole("button", { name: "Place", exact: true }).click();
  await tool("Select");
  const sign = canvas.getByText("+", { exact: true });
  const ink = await sign.getAttribute("font-size");
  assert.equal(ink, "12");
  const signCenter = async () => {
    const { x, y, width, height } = await sign.boundingBox();
    return [x + width / 2, y + height / 2];
  };
  const waitForSign = ([x, y]) => page.waitForFunction(([x, y]) => {
    const glyph = [...document.querySelectorAll("svg.canvas tspan")].find(element => element.textContent === "+");
    if (!glyph) return false;
    const box = glyph.getBoundingClientRect();
    return Math.abs(box.x + box.width / 2 - x) < 0.05 && Math.abs(box.y + box.height / 2 - y) < 0.05;
  }, [x, y]);
  const start = await signCenter();
  const gap = await point([788, 254]);
  const preview = canvas.locator('[data-plus-drop="products"]');
  const moveToGap = async () => {
    await page.mouse.move(...await signCenter());
    await page.mouse.down();
    await page.mouse.move(...gap, { steps: 8 });
    await preview.waitFor();
  };
  const save = async (format, artifact = false) => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [file] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `dragged-coproduct.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && artifact) await file.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await file.path()) };
  };
  const identity = async () => (await save("smiles")).buffer.toString().trim().split(/\n/);
  const before = ["c1ccccc1>>C1CCCCC1", "C1CCCCC1>>C1CCCC1", "c1ccccc1"];
  assert.deepEqual(await identity(), before);

  await moveToGap();
  await screenshot(page, "drag-coproduct-preview.png");
  await page.keyboard.down("Shift");
  await preview.waitFor({ state: "detached" });
  await page.keyboard.up("Shift");
  await preview.waitFor();
  await canvas.press("Escape");
  await preview.waitFor({ state: "detached" });
  await page.mouse.up();
  await waitForSign(start);
  assert.deepEqual(await identity(), before);

  await moveToGap();
  await page.mouse.move(...await point([999, 378]));
  await preview.waitFor({ state: "detached" });
  await page.mouse.up();
  assert.deepEqual(await identity(), before);
  await canvas.press("Control+z");
  await waitForSign(start);

  await moveToGap();
  await page.mouse.up();
  await page.getByRole("status").getByText("Product and plus sign linked", { exact: true }).waitFor();
  assert.equal(await sign.getAttribute("font-size"), ink);
  assert.deepEqual(await lineGeometry(canvas), bonds);
  const after = ["c1ccccc1>>C1CCCCC1", "C1CCCCC1>>C1CCCC1.c1ccccc1"];
  assert.deepEqual(await identity(), after);
  const centered = await signCenter();
  near(centered[1], (await point([788, 258]))[1], 3);
  await canvas.press("Control+z");
  assert.deepEqual(await identity(), before);
  assert.deepEqual(await signCenter(), start);
  await canvas.press("Control+Shift+z");
  assert.deepEqual(await identity(), after);
  assert.deepEqual(await signCenter(), centered);
  await click(1080, 460);
  await screenshot(page, "dragged-coproduct.png");

  const parse = file => new DOMParser().parseFromString(file.buffer.toString(), "application/xml");
  const stepsIn = xml => Array.from(xml.getElementsByTagName("step"));
  const checkSeparator = (xml, linked) => {
    const steps = stepsIn(xml);
    assert.equal(steps.length, 2);
    assert.ok(!steps[0].getAttribute("ReactionStepPlusses"));
    const id = steps[1].getAttribute("ReactionStepPlusses");
    assert.equal(Boolean(id), linked);
    if (linked) assert.equal(Array.from(xml.getElementsByTagName("t")).find(t => t.getAttribute("id") === id)?.textContent, "+");
  };
  const exportedSeparator = async linked => checkSeparator(parse(await save("cdxml")), linked);
  const unlink = page.getByRole("menuitem", { name: "Unlink plus sign", exact: true });
  const openSignMenu = () => sign.click({ button: "right" });
  const files = [await save("cdxml", true), await save("cdx", true)];
  files.push({ name: "chemdraw-coproduct.cdx", mimeType: "application/octet-stream",
    buffer: await readFile(new URL("../fixtures/native/dragged-coproduct.cdx", import.meta.url)) });
  checkSeparator(parse(files[0]), true);

  // Repurposing the styled sign as a caption should release just its separator role.
  await openSignMenu();
  await page.getByRole("menuitem", { name: "Edit caption…", exact: true }).click();
  const editCaption = page.getByRole("dialog", { name: "Edit caption", exact: true });
  await editCaption.getByRole("textbox", { name: "Caption", exact: true }).fill("minor");
  await editCaption.getByRole("button", { name: "Apply", exact: true }).click();
  await editCaption.waitFor({ state: "detached" });
  await canvas.getByText("minor", { exact: true }).waitFor();
  await click(1080, 460);
  await screenshot(page, "caption-in-place-of-separator.png");
  await exportedSeparator(false);
  assert.deepEqual(await identity(), after);
  await canvas.press("ControlOrMeta+z");
  await sign.waitFor();
  assert.deepEqual(await signCenter(), centered);
  await exportedSeparator(true);

  const open = async file => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(23);
    assert.deepEqual(await identity(), after);
    await sign.waitFor();
  };
  for (const file of files) {
    await open(file);
    await openSignMenu();
    await unlink.waitFor();
    await page.keyboard.press("Escape");
  }

  const nativeBonds = await lineGeometry(canvas);
  const nativeCentre = await signCenter();
  await openSignMenu();
  await unlink.click();
  await page.getByRole("status").getByText("Plus sign unlinked", { exact: true }).waitFor();
  assert.deepEqual(await signCenter(), nativeCentre);
  assert.deepEqual(await lineGeometry(canvas), nativeBonds);
  await exportedSeparator(false);
  await screenshot(page, "unlinked-reaction-separator.png");
  const detached = await save("cdx");

  await canvas.press("ControlOrMeta+z");
  await openSignMenu();
  await unlink.waitFor();
  await page.keyboard.press("Escape");
  await canvas.press("ControlOrMeta+Shift+z");
  await exportedSeparator(false);
  await page.mouse.move(...nativeCentre);
  await page.mouse.down();
  await page.mouse.move(nativeCentre[0] + 7, nativeCentre[1]);
  await preview.waitFor();
  await page.mouse.up();
  await exportedSeparator(true);

  await open(detached);
  await openSignMenu();
  await page.getByRole("menu", { name: "Caption options", exact: true }).waitFor();
  assert.equal(await unlink.count(), 0);
  await page.keyboard.press("Escape");
  await exportedSeparator(false);
});

test("link existing captions and a reagent while drawing a reaction arrow", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const condition = side => canvas.locator(`[data-arrow-condition="${side}"]`);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const caption = text => canvas.locator("text").filter({ hasText: new RegExp(`^${text}$`) });
  const status = page.getByRole("status");
  await tool("Ring");
  await click(195, 358);
  await click(595, 358);
  await countBonds(12);
  for (const [text, x, y] of [["EtOH", 319, 315], ["Heat", 340, 415], ["Notebook", 355, 238]]) {
    await tool("Text");
    await click(x, y);
    const editor = page.getByRole("dialog", { name: "Place caption" });
    await editor.getByRole("textbox", { name: "Caption", exact: true }).fill(text);
    await editor.getByRole("button", { name: "Place", exact: true }).click();
    await caption(text).waitFor();
  }
  await tool("Select");
  await click(430, 316);
  await canvas.press("n");
  await caption("NH3").waitFor();
  const positions = async () => {
    const results = [];
    for (const name of ["EtOH", "NH3", "Heat", "Notebook"]) {
      results.push(await caption(name).evaluate(text => [text.getAttribute("x"), text.getAttribute("y")].map(Number)));
    }
    return results;
  };
  const original = await positions();
  await tool("Arrow");

  async function startArrow() {
    await page.mouse.move(...await point([195, 358]));
    await page.mouse.down();
    await page.mouse.move(...await point([595, 358]), { steps: 5 });
    await condition("above").nth(1).waitFor();
    await condition("below").waitFor();
  }
  await startArrow();
  await screenshot(page, "link-existing-conditions-preview.png");
  await page.keyboard.down("Alt");
  await condition("above").first().waitFor({ state: "detached" });
  await page.keyboard.up("Alt");
  await condition("above").nth(1).waitFor();
  await page.keyboard.press("Escape");
  await page.mouse.up();
  await condition("above").first().waitFor({ state: "detached" });
  assert.equal(await shafts.count(), 0);
  assert.deepEqual(await positions(), original);

  await startArrow();
  await page.mouse.up();
  await status.getByText("Reaction step linked", { exact: true }).waitFor();
  assert.deepEqual(await positions(), original);
  await tool("Select");

  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `condition-first-step.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && format !== "smiles") await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }

  await canvas.press("ControlOrMeta+z");
  await shafts.waitFor({ state: "detached" });
  assert.deepEqual(await positions(), original);
  await canvas.press("ControlOrMeta+Shift+z");
  await shafts.waitFor({ state: "attached" });
  assert.equal((await save("smiles")).buffer.toString().trim(), "C1CCCCC1>N>C1CCCCC1");
  const xml = await save("cdxml");
  const doc = new DOMParser().parseFromString(xml.buffer.toString(), "application/xml");
  const step = doc.getElementsByTagName("step")[0];
  assert.equal(step.getAttribute("ReactionStepObjectsAboveArrow").trim().split(/\s+/).length, 2);
  assert.ok(step.getAttribute("ReactionStepObjectsBelowArrow"));
  const note = Array.from(doc.getElementsByTagName("t")).find(text => text.textContent === "Notebook");
  assert.match(note.getElementsByTagName("objecttag")[0].getAttribute("Name"), /^\/molsketch\/reaction-unassigned\/t\//);
  assert.ok(Array.from(doc.getElementsByTagName("arrow")[0].getElementsByTagName("objecttag"))
    .some(tag => /\/reaction-condition\/\d+\/f\//.test(tag.getAttribute("Name"))));
  const binary = await save("cdx");
  const native = await Promise.all(["cdx", "cdxml"].map(async format => {
    const name = `condition-first-tagged.${format}`;
    return { name, mimeType: "application/octet-stream",
      buffer: await readFile(new URL(`../fixtures/native/${name}`, import.meta.url)) };
  }));

  for (const file of [xml, binary, ...native]) {
    const menu = tools.getByText("File", { exact: true });
    await menu.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await menu.click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(12);
    if (native.includes(file)) {
      await status.getByText("Kept saved captions separate", { exact: false }).waitFor();
    }
    assert.equal((await save("smiles")).buffer.toString().trim(), "C1CCCCC1>N>C1CCCCC1");
    const before = await positions();
    const [x, y] = await shafts.evaluate(shaft => {
      const start = shaft.getPointAtLength(shaft.getTotalLength() * 0.25).matrixTransform(shaft.getScreenCTM());
      return [start.x, start.y];
    });
    await page.mouse.move(x, y);
    await page.mouse.down();
    await page.mouse.move(x, y + 32, { steps: 5 });
    await page.mouse.up();
    await page.waitForFunction(previous => {
      const label = [...document.querySelectorAll("svg.canvas text")].find(node => node.textContent === "EtOH");
      return Number(label.getAttribute("y")) > previous + 3;
    }, before[0][1]);
    const moved = await positions();
    for (const index of [1, 2]) near(moved[index][1] - before[index][1], moved[0][1] - before[0][1], 0.02);
    assert.deepEqual(moved[3], before[3]);
  }
});

test("link and move the molecules on both plus-separated sides of a reaction", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  await tool("Bond");
  for (const [from, to] of [
    [[110, 270], [146, 270]], [[146, 270], [164, 239]],
    [[270, 270], [306, 270]], [[306, 270], [324, 301]],
    [[675, 270], [711, 270]], [[711, 270], [729, 301]], [[729, 301], [765, 301]], [[765, 301], [783, 270]],
  ]) await drag(from, to);
  await tool("Double bond");
  for (const x of [306, 711]) await drag([x, 270], [x + 18, 239]);
  await countBonds(10);
  await tool("Oxygen (O)");
  for (const [x, y] of [[164, 239], [324, 239], [324, 301], [729, 239], [729, 301], [941, 270]]) {
    await click(x, y);
  }

  await tool("Arrow");
  const plus = page.getByRole("button", { name: "Plus sign", exact: true });
  for (const x of [218, 852]) {
    await plus.click();
    await click(x, 270);
  }
  const reactants = canvas.locator('[data-arrow-participant="reactant"]');
  const products = canvas.locator('[data-arrow-participant="product"]');
  const separators = canvas.locator("[data-arrow-separator]");
  await page.mouse.move(...await point([306, 270]));
  await page.mouse.down();
  await page.mouse.move(...await point([675, 270]), { steps: 5 });
  await separators.nth(1).waitFor();
  assert.equal(await reactants.count(), 2);
  assert.equal(await products.count(), 2);
  await page.keyboard.down("Alt");
  await separators.first().waitFor({ state: "detached" });
  await page.keyboard.up("Alt");
  await separators.nth(1).waitFor();
  await screenshot(page, "direct-separator-preview.png");
  await canvas.press("Escape");
  await page.mouse.up();
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  await shafts.first().waitFor({ state: "detached" });

  await drag([306, 270], [675, 270]);
  await page.getByText("Reaction step linked", { exact: true }).waitFor();
  await tool("Select");
  await click(1050, 460);
  await screenshot(page, "direct-esterification.png");
  async function save(format, name = "direct-esterification") {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `${name}.${format}`));
    return readFile(await download.path());
  }
  const xml = await save("cdxml");
  const binary = await save("cdx");
  const doc = new DOMParser().parseFromString(xml.toString(), "application/xml");
  const [step] = Array.from(doc.getElementsByTagName("step"));
  const fragments = new Map(Array.from(doc.getElementsByTagName("fragment"), fragment => [fragment.getAttribute("id"), fragment]));
  for (const field of ["Reactants", "Products", "Plusses"]) {
    const ids = step.getAttribute("ReactionStep" + field).trim().split(/\s+/);
    assert.equal(new Set(ids).size, 2);
    if (field !== "Plusses") {
      const centers = ids.map(id => {
        const xs = Array.from(fragments.get(id).getElementsByTagName("n"), node => Number(node.getAttribute("p").split(" ")[0]));
        return xs.reduce((sum, x) => sum + x, 0) / xs.length;
      });
      assert.ok(centers[0] < centers[1]);
    }
  }
  const expected = "CC(=O)O.CCO>>CCOC(C)=O.O";
  const smiles = async () => (await save("smiles")).toString().trim();
  assert.equal(await smiles(), expected);

  const shaftData = () => shafts.first().getAttribute("d");
  const plusPositions = () => canvas.locator('g[shape-rendering="geometricPrecision"] > g:not([data-bond])')
    .evaluateAll(groups => groups.filter(group => group.children.length === 2
      && [...group.children].every(element => element.localName === "line"))
      .map(group => {
        const line = group.firstElementChild;
        return [(line.x1.baseVal.value + line.x2.baseVal.value) / 2, line.y1.baseVal.value];
      }));
  const moveMolecule = async (from, to) => {
    await page.mouse.dblclick(...await point(from));
    await canvas.locator("[data-transform-frame]").waitFor();
    await drag(from, to);
  };
  const originalShaft = await shaftData();
  const originalPluses = await plusPositions();
  assert.equal(originalPluses.length, 2);

  await moveMolecule([110, 270], [78, 327]);
  const separated = await plusPositions();
  assert.ok(separated[0][0] < originalPluses[0][0] - 3);
  assert.ok(separated[0][1] > originalPluses[0][1] + 6);
  assert.deepEqual(separated[1], originalPluses[1]);
  assert.equal(await shaftData(), originalShaft);

  await moveMolecule([306, 270], [348, 237]);
  const movedShaft = await shaftData();
  const movedPluses = await plusPositions();
  assert.notEqual(movedShaft, originalShaft);
  assert.ok(movedPluses[0][0] > separated[0][0] + 3);
  assert.ok(movedPluses[0][1] < separated[0][1] - 3);
  assert.deepEqual(movedPluses[1], originalPluses[1]);

  await drag([941, 270], [961, 326]);
  const finalPluses = await plusPositions();
  assert.deepEqual(finalPluses[0], movedPluses[0]);
  assert.ok(finalPluses[1][1] > originalPluses[1][1] + 6);
  assert.equal(await shaftData(), movedShaft);
  const waitForRightPlus = position => page.waitForFunction(([x, y]) =>
    [...document.querySelectorAll('svg.canvas g[shape-rendering="geometricPrecision"] > g:not([data-bond]) > line')]
      .some(line => (line.x1.baseVal.value + line.x2.baseVal.value) / 2 === x && line.y1.baseVal.value === y),
  position);
  await canvas.press("Control+z");
  await waitForRightPlus(movedPluses[1]);
  assert.deepEqual(await plusPositions(), movedPluses);
  await canvas.press("Control+Shift+z");
  await waitForRightPlus(finalPluses[1]);
  assert.deepEqual(await plusPositions(), finalPluses);
  assert.equal(await shaftData(), movedShaft);
  await click(1050, 460);
  await screenshot(page, "moved-esterification.png");
  const movedXml = await save("cdxml", "moved-esterification");
  const movedBinary = await save("cdx", "moved-esterification");
  for (const [format, buffer] of [["cdxml", xml], ["cdx", binary], ["cdxml", movedXml], ["cdx", movedBinary]]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name: `direct-esterification.${format}`,
      mimeType: "application/octet-stream", buffer });
    await countBonds(10);
    assert.equal(await smiles(), expected);
    const point = await shafts.first().evaluate(path => {
      const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
      return [p.x, p.y];
    });
    await page.mouse.click(...point);
    await page.getByRole("button", { name: "Follow molecules", exact: true, pressed: true }).waitFor();
    await page.getByRole("button", { name: "Reaction steps…", exact: true }).click();
    const scheme = page.getByRole("region", { name: "Reaction scheme editor" });
    const marked = canvas.locator('[data-reaction-role="pluses"]');
    await marked.nth(1).waitFor();
    assert.equal(await marked.count(), 2);
    await scheme.getByRole("button", { name: "Cancel", exact: true }).click();
  }
});

test("place a condition directly on each step of a drawn route", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  await tool("Benzene");
  for (const x of [180, 540, 900]) await click(x, 300);
  await tool("Bond");
  for (const x of [576, 936]) await drag([x, 300], [x + 36, 300]);
  await drag([972, 300], [990, 269]);
  await tool("Oxygen (O)");
  for (const x of [612, 972]) await click(x, 300);
  await countBonds(21);
  await tool("Arrow");
  for (const [x, y] of [[180, 540], [540, 900]]) await drag([x, 300], [y, 300]);

  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const onShaft = (index, fraction = 0.5) => shafts.nth(index).evaluate((path, fraction) => {
    const position = path.getPointAtLength(path.getTotalLength() * fraction).matrixTransform(path.getScreenCTM());
    return [position.x, position.y];
  }, fraction);
  const dialog = page.getByRole("dialog", { name: "Add reaction condition" });
  const entry = dialog.getByRole("textbox", { name: "Reaction condition" });
  const first = canvas.getByText("Oxidation", { exact: true });

  await tool("Text");
  await page.mouse.move(...await onShaft(0));
  await page.getByRole("status").getByText("Click to add a reaction condition", { exact: false }).waitFor();
  await page.mouse.click(...await onShaft(0));
  await entry.fill("Oxidation");
  const firstBox = await first.boundingBox();
  const [, arrowY] = await onShaft(0);
  assert.ok(firstBox.y + firstBox.height < arrowY - 6);
  await dialog.getByRole("button", { name: "Place", exact: true }).click();
  await canvas.press("Control+z");
  await first.waitFor({ state: "detached" });
  await canvas.press("Control+Shift+z");
  await first.waitFor();

  await tool("Select");
  await page.mouse.click(...await onShaft(1));
  const addCondition = page.getByRole("button", { name: "Add condition…", exact: true });
  await addCondition.click();
  await entry.fill("Discard this draft");
  await entry.press("Escape");
  await addCondition.waitFor();
  await canvas.getByText("Discard this draft", { exact: true }).waitFor({ state: "detached" });
  await page.mouse.move(...await onShaft(1, 0.4));
  await canvas.press("t");
  await entry.fill("K₂CO₃");
  await textSettings(dialog);
  await dialog.getByRole("combobox", { name: "Condition position" }).selectOption("below");
  await page.waitForFunction(() => {
    const canvas = document.querySelector("svg.canvas");
    const second = [...canvas.querySelectorAll("text")].find(node => node.textContent === "K₂CO₃");
    const shaft = canvas.querySelectorAll('path[fill="none"][stroke-width]')[1];
    const mid = shaft.getPointAtLength(shaft.getTotalLength() / 2).matrixTransform(shaft.getScreenCTM());
    return second && second.getBoundingClientRect().y > mid.y + 6;
  });
  await entry.press("Enter");
  await dialog.waitFor({ state: "detached" });
  await tool("Select");
  await page.mouse.click(...await point([1120, 440]));
  await screenshot(page, "condition-linked-route.png");

  async function save(format, artifact = false, selection = false) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${selection ? "selection as " : ""}${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (artifact && folder) await download.saveAs(resolve(folder, `condition-linked-route.${format}`));
    return readFile(await download.path());
  }
  function checkLinks(buffer, carbonate, oxidation = "Oxidation") {
    const xml = new DOMParser().parseFromString(buffer.toString(), "application/xml");
    const steps = Array.from(xml.getElementsByTagName("step"));
    const captions = new Map(Array.from(xml.getElementsByTagName("t")).filter(t => t.hasAttribute("id"))
      .map(t => [t.getAttribute("id"), t.textContent]));
    assert.deepEqual(steps.map(step => ["Above", "Below"].map(side =>
      captions.get(step.getAttribute(`ReactionStepObjects${side}Arrow`)) ?? null)),
    [[oxidation, null], [null, carbonate]]);
    assert.equal(steps[0].getAttribute("ReactionStepProducts"), steps[1].getAttribute("ReactionStepReactants"));
  }
  const xml = await save("cdxml", true);
  checkLinks(xml, "K₂CO₃");
  const expected = ["c1ccccc1>>Oc1ccccc1", "Oc1ccccc1>>COc1ccccc1"];
  assert.deepEqual((await save("smiles")).toString().trim().split(/\r?\n/), expected);
  const binary = await save("cdx", true);
  for (const [format, buffer, carbonate] of [["cdxml", xml, "K₂CO₃"], ["cdx", binary, "K2CO3"]]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name: `condition-linked-route.${format}`, mimeType: "application/octet-stream", buffer });
    await countBonds(21);
    checkLinks(await save("cdxml"), carbonate);
    assert.deepEqual((await save("smiles")).toString().trim().split(/\r?\n/), expected);
  }

  const edit = page.getByRole("dialog", { name: "Edit caption", exact: true });
  const caption = edit.getByRole("textbox", { name: "Caption", exact: true });
  const clearCondition = async () => {
    await first.hover();
    await canvas.press("t");
    await caption.fill("");
    await edit.getByRole("button", { name: "Remove", exact: true }).waitFor();
    await first.waitFor({ state: "detached" });
  };
  await clearCondition();
  await caption.press("Escape");
  await first.waitFor();
  await clearCondition();
  await page.mouse.click(...await point([1120, 440]));
  await edit.waitFor({ state: "detached" });
  await first.waitFor({ state: "detached" });
  checkLinks(await save("cdxml"), "K2CO3", null);
  assert.deepEqual((await save("smiles")).toString().trim().split(/\r?\n/), expected);
  await canvas.press("Control+z");
  await first.waitFor();
  checkLinks(await save("cdxml"), "K2CO3");

  const imported = new DOMParser().parseFromString(xml.toString(), "application/xml");
  const oldCaption = Array.from(imported.getElementsByTagName("t")).find(t => t.textContent === "Oxidation");
  oldCaption.removeAttribute("InterpretChemically");
  await tools.getByText("File", { exact: true }).click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({
    name: "native-condition.cdxml", mimeType: "application/xml", buffer: Buffer.from(new XMLSerializer().serializeToString(imported)),
  });
  await countBonds(21);
  await first.hover();
  await canvas.press("t");
  await caption.fill("H2O");
  const preview = canvas.locator("text").filter({ hasText: /^H2O$/ });
  await preview.waitFor({ state: "attached" });
  await edit.getByRole("button", { name: "Format chemical formulas", exact: true }).click();
  await caption.press("Home");
  await caption.press("ArrowRight");
  await caption.press("Shift+ArrowRight");
  await edit.getByRole("button", { name: "Subscript", exact: true }).click();
  await preview.getByText("2", { exact: true }).waitFor({ state: "attached" });
  await caption.press("Control+Enter");
  await edit.waitFor({ state: "detached" });
  const edited = await save("cdxml");
  checkLinks(edited, "K₂CO₃", "H2O");
  const saved = new DOMParser().parseFromString(edited.toString(), "application/xml");
  const water = Array.from(saved.getElementsByTagName("t")).find(t => t.textContent === "H2O");
  assert.equal(water.getAttribute("InterpretChemically"), "no");
  assert.ok(Array.from(water.getElementsByTagName("s")).some(run => run.textContent === "2" && (Number(run.getAttribute("face")) & 32)));
  assert.deepEqual((await save("smiles")).toString().trim().split(/\r?\n/), expected);
  const selected = new DOMParser().parseFromString((await save("cdxml", false, true)).toString(), "application/xml");
  assert.equal(selected.getElementsByTagName("n").length, 0);
  assert.equal(selected.getElementsByTagName("step").length, 0);
  assert.deepEqual(Array.from(selected.getElementsByTagName("t"), t => t.textContent), ["H2O"]);
});

test("place long reaction conditions clear of the neighbouring molecules", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  await tool("Benzene");
  for (const x of [240, 420, 690]) await click(x, 300);
  await tool("Bond");
  await drag([456, 300], [492, 300]);
  await drag([726, 300], [762, 300]);
  await drag([762, 300], [780, 269]);
  await tool("Oxygen (O)");
  for (const x of [492, 762]) await click(x, 300);
  await countBonds(21);
  await tool("Arrow");
  await drag([240, 300], [420, 300]);
  await drag([420, 300], [690, 300]);

  const shaft = canvas.locator('path[fill="none"][stroke-width]').first();
  const [x, y] = await shaft.evaluate(path => {
    const point = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [point.x, point.y];
  });
  const [axisX] = await point([330, 300]);
  const moleculeTop = Math.min(...await canvas.locator("[data-bond]").evaluateAll(bonds =>
    bonds.slice(0, 12).map(bond => bond.getBoundingClientRect().top)));
  await tool("Text");
  await page.mouse.click(x, y);
  const dialog = page.getByRole("dialog", { name: "Add reaction condition" });
  const entry = dialog.getByRole("textbox", { name: "Reaction condition" });
  await entry.fill("PCC");
  const shortBox = await canvas.getByText("PCC", { exact: true }).boundingBox();
  assert.ok(shortBox.y + shortBox.height > moleculeTop);
  const text = "Aqueous H2O2, Fe catalyst, MeCN, 0 °C to rt";
  const caption = canvas.getByText(text, { exact: true });
  await entry.fill(text);
  const above = await caption.boundingBox();
  await screenshot(page, "long-condition-preview.png");
  assert.ok(above.y + above.height < moleculeTop - 4, "long caption overlaps a reactant or product");
  assert.ok(Math.abs(above.x + above.width / 2 - axisX) < 3);
  const editorBox = await entry.boundingBox();
  const controls = await dialog.locator(".caption-tools").boundingBox();
  assert.ok(Math.abs(editorBox.x + editorBox.width / 2 - axisX) < 3);
  assert.ok(controls.y + controls.height < editorBox.y);
  const chooseSide = async (side, boundary) => {
    await textSettings(dialog);
    await dialog.getByRole("combobox", { name: "Condition position" }).selectOption(side);
    await page.waitForFunction(({ text, side, boundary }) => {
      const match = [...document.querySelectorAll("svg.canvas text")].find(node => node.textContent === text);
      const box = match?.getBoundingClientRect();
      return box && (side === "above" ? box.bottom < boundary : box.top > boundary);
    }, { text, side, boundary });
  };
  await chooseSide("below", y + (y - moleculeTop));
  await screenshot(page, "long-condition-below.png");
  await chooseSide("above", moleculeTop - 4);
  await entry.press("Enter");
  await dialog.waitFor({ state: "detached" });
  await canvas.press("Control+z");
  await caption.waitFor({ state: "detached" });
  await canvas.press("Control+Shift+z");
  await caption.waitFor();
  await screenshot(page, "long-reaction-condition.png");

  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `long-reaction-condition.${format}`));
    return readFile(await download.path());
  }
  const expected = ["c1ccccc1>>Oc1ccccc1", "Oc1ccccc1>>COc1ccccc1"];
  assert.deepEqual((await save("smiles")).toString().trim().split(/\r?\n/), expected);
  const native = await readFile(new URL("../fixtures/native/long-reaction-condition.cdx", import.meta.url));
  for (const [name, buffer] of [["browser.cdxml", await save("cdxml")], ["browser.cdx", await save("cdx")], ["native.cdx", native]]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(21);
    const reopened = await caption.boundingBox();
    const top = await canvas.locator("[data-bond]").evaluateAll(bonds =>
      Math.min(...bonds.map(bond => bond.getBoundingClientRect().top)));
    assert.ok(reopened.y + reopened.height < top, `${name} brought the caption onto the molecules`);
    const xml = new DOMParser().parseFromString((await save("cdxml")).toString(), "application/xml");
    const first = xml.getElementsByTagName("step")[0];
    const linked = first.getAttribute("ReactionStepObjectsAboveArrow");
    assert.ok(Array.from(xml.getElementsByTagName("t")).some(t => t.getAttribute("id") === linked && t.textContent === text));
    assert.deepEqual((await save("smiles")).toString().trim().split(/\r?\n/), expected);
  }
});

test("edit a linked reaction condition in place and keep long text clear", async t => {
  const { page, canvas, tools, tool, countBonds, click, drag } = await drawing(t);
  await tool("Benzene");
  for (const x of [270, 450, 720]) await click(x, 310);
  await tool("Bond");
  await drag([486, 310], [522, 310]);
  await tool("Nitrogen (N)");
  await click(522, 310);
  await tool("Arrow");
  for (const [a, b] of [[270, 450], [450, 720]]) await drag([a, 310], [b, 310]);
  await countBonds(19);
  const firstShaft = canvas.locator('path[fill="none"][stroke-width]').first();
  const shaftPoint = await firstShaft.evaluate(path => {
    const point = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [point.x, point.y];
  });
  const original = "Heat";
  const expanded = "Copper catalyst, K2CO3, dioxane, gentle reflux";
  const oldCaption = canvas.getByText(original, { exact: true });
  const newCaption = canvas.getByText(expanded, { exact: true });
  await tool("Text");
  await page.mouse.click(...shaftPoint);
  const add = page.getByRole("dialog", { name: "Add reaction condition" });
  await add.getByRole("textbox", { name: "Reaction condition" }).fill(original);
  await add.getByRole("button", { name: "Place", exact: true }).click();
  await add.waitFor({ state: "detached" });

  const bonds = await lineGeometry(canvas);
  const top = await canvas.locator("[data-bond]").evaluateAll(edges =>
    Math.min(...edges.map(edge => edge.getBoundingClientRect().top)));
  const old = await oldCaption.boundingBox();
  assert.ok(old.y + old.height > top, "short caption should start beside the rings");
  await tool("Select");
  const edit = page.getByRole("dialog", { name: "Edit caption" });
  const entry = edit.getByRole("textbox", { name: "Caption", exact: true });
  async function editOriginal() {
    await oldCaption.hover();
    await canvas.press("t");
    await entry.waitFor();
  }
  await editOriginal();
  const padded = canvas.getByText("Heat only", { exact: true });
  await entry.fill("Heat only");
  near((await padded.boundingBox()).y, old.y, 0.1);
  await entry.fill(expanded);
  await newCaption.waitFor();
  await screenshot(page, "edited-condition-preview.png");
  assert.ok((await newCaption.boundingBox()).y + old.height < top - 4, "an edited caption overlaps the rings");
  await textSettings(edit);
  const side = edit.getByRole("combobox", { name: "Condition position" });
  await side.selectOption("below");
  await page.waitForFunction(({ expanded, y }) => {
    const caption = [...document.querySelectorAll("svg.canvas text")].find(node => node.textContent === expanded);
    return caption && caption.getBoundingClientRect().y > y;
  }, { expanded, y: 2 * shaftPoint[1] - top });
  await screenshot(page, "edited-condition-below-preview.png");
  await entry.press("Escape");
  await edit.waitFor({ state: "detached" });
  near((await oldCaption.boundingBox()).y, old.y, 0.05);

  await editOriginal();
  await entry.fill(expanded);
  await edit.getByRole("button", { name: "Apply", exact: true }).click();
  await edit.waitFor({ state: "detached" });
  await canvas.press("Control+z");
  await oldCaption.waitFor();
  await canvas.press("Control+Shift+z");
  await newCaption.waitFor();
  assert.deepEqual(await lineGeometry(canvas), bonds);
  await screenshot(page, "edited-reaction-condition.png");

  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `edited-reaction-condition.${format}`));
    return readFile(await download.path());
  }
  const smiles = "c1ccccc1>>Nc1ccccc1\nNc1ccccc1>>c1ccccc1";
  const check = async (side = "Above") => {
    const xml = new DOMParser().parseFromString((await save("cdxml")).toString(), "application/xml");
    const [first, second] = Array.from(xml.getElementsByTagName("step"));
    const id = first.getAttribute(`ReactionStepObjects${side}Arrow`);
    const opposite = side === "Above" ? "Below" : "Above";
    assert.ok(!first.getAttribute(`ReactionStepObjects${opposite}Arrow`));
    assert.ok(Array.from(xml.getElementsByTagName("t")).some(t => t.getAttribute("id") === id && t.textContent === expanded));
    assert.equal(first.getAttribute("ReactionStepProducts"), second.getAttribute("ReactionStepReactants"));
    assert.equal((await save("smiles")).toString().trim(), smiles);
  };
  await check();
  await newCaption.hover();
  await canvas.press("t");
  await textSettings(edit);
  await side.selectOption("below");
  await edit.getByRole("button", { name: "Apply", exact: true }).click();
  await check("Below");
  await canvas.press("Control+z");
  await check();
  const native = await readFile(new URL("../fixtures/native/edited-reaction-condition.cdxml", import.meta.url));
  const files = [["browser.cdx", await save("cdx")], ["browser.cdxml", await save("cdxml")], ["native.cdxml", native]];
  for (const [name, buffer] of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(19);
    const reopened = await newCaption.boundingBox();
    const top = await canvas.locator("[data-bond]").evaluateAll(edges =>
      Math.min(...edges.map(edge => edge.getBoundingClientRect().top)));
    assert.ok(reopened.y + reopened.height < top, `${name} brought the edited caption onto the rings`);
    await check();
  }
});

test("attach a caption by dragging, move its step or side, and reopen its role", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  for (const [name, x] of [["Benzene", 180], ["Ring", 500], ["5-ring", 820]]) {
    await tool(name);
    await click(x, 300);
  }
  await countBonds(17);
  const bonds = await lineGeometry(canvas);
  await tool("Arrow");
  for (const x of [180, 500]) await drag([x, 300], [x + 320, 300]);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const midpoint = index => shafts.nth(index).evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  const shaftPoints = await Promise.all([midpoint(0), midpoint(1)]);
  const dialog = page.getByRole("dialog", { name: "Add reaction condition" });
  const entry = dialog.getByRole("textbox", { name: "Reaction condition" });
  await tool("Text");
  await page.mouse.click(...shaftPoints[1]);
  await entry.fill("H2O");
  await textSettings(dialog);
  await dialog.getByRole("combobox", { name: "Condition position" }).selectOption("below");
  await entry.press("Enter");
  await dialog.waitFor({ state: "detached" });
  await click(260, 140);
  const free = page.getByRole("dialog", { name: "Place caption", exact: true });
  await free.getByRole("textbox", { name: "Caption", exact: true }).fill("Heat");
  await textSettings(free);
  await free.getByRole("spinbutton", { name: "Caption size in points" }).fill("9");
  await free.getByRole("button", { name: "Place", exact: true }).click();
  await free.waitFor({ state: "detached" });
  await tool("Select");
  const heat = canvas.getByText("Heat", { exact: true });
  const water = canvas.getByText("H2O", { exact: true });
  const heatY = async () => (await heat.boundingBox()).y;
  const moveHeat = async (index, offset) => {
    const { x, y, width, height } = await heat.boundingBox();
    await page.mouse.move(x + width / 2, y + height / 2);
    await page.mouse.down();
    await page.mouse.move(shaftPoints[index][0], shaftPoints[index][1] + offset, { steps: 8 });
  };
  const save = async (format, artifact = false) => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && artifact) await download.saveAs(resolve(folder, `moved-reaction-condition.${format}`));
    return readFile(await download.path());
  };
  const roles = buffer => {
    const xml = new DOMParser().parseFromString(buffer.toString(), "application/xml");
    const text = new Map(Array.from(xml.getElementsByTagName("t"), node => [node.getAttribute("id"), node.textContent]));
    return Array.from(xml.getElementsByTagName("step"), step =>
      ["Above", "Below"].map(side => (step.getAttribute(`ReactionStepObjects${side}Arrow`) ?? "")
        .split(/\s+/).filter(Boolean).map(id => text.get(id))));
  };
  const unlinked = [[[], []], [[], ["H2O"]]];
  const original = [[["Heat"], []], [[], ["H2O"]]];
  const marker = canvas.locator("[data-condition-drop]");
  const freeY = await heatY();
  assert.deepEqual(roles(await save("cdxml")), unlinked);
  await moveHeat(0, 0);
  await marker.waitFor();
  assert.equal(await marker.getAttribute("data-condition-drop"), "above");
  await page.keyboard.down("Shift");
  await marker.waitFor({ state: "detached" });
  await page.keyboard.up("Shift");
  await marker.waitFor();
  await canvas.press("Escape");
  await marker.waitFor({ state: "detached" });
  await page.mouse.up();
  assert.deepEqual(roles(await save("cdxml")), unlinked);
  near(await heatY(), freeY, 0.05);
  await moveHeat(0, -29);
  await marker.waitFor();
  await screenshot(page, "link-free-condition-preview.png");
  await page.mouse.up();
  assert.deepEqual(roles(await save("cdxml")), original);
  const initialY = await heatY();
  await canvas.press("Control+z");
  assert.deepEqual(roles(await save("cdxml")), unlinked);
  near(await heatY(), freeY, 0.05);
  await canvas.press("Control+Shift+z");
  assert.deepEqual(roles(await save("cdxml")), original);
  near(await heatY(), initialY, 0.05);

  await moveHeat(0, 29);
  await page.mouse.up();
  assert.deepEqual(roles(await save("cdxml")), [[[], ["Heat"]], [[], ["H2O"]]]);
  assert.ok(await heatY() > shaftPoints[0][1]);
  await canvas.press("Control+z");
  assert.deepEqual(roles(await save("cdxml")), original);
  near(await heatY(), initialY, 0.05);

  await moveHeat(0, 118);
  await marker.waitFor({ state: "detached" });
  await page.mouse.up();
  assert.deepEqual(roles(await save("cdxml")), original);
  assert.ok(await heatY() > shaftPoints[0][1] + 90);
  await canvas.press("Control+z");
  assert.deepEqual(roles(await save("cdxml")), original);

  await moveHeat(1, -29);
  await marker.waitFor();
  assert.equal(await marker.getAttribute("data-condition-drop"), "above");
  await page.keyboard.down("Alt");
  await marker.waitFor({ state: "detached" });
  await heat.nth(1).waitFor();
  await page.keyboard.up("Alt");
  await marker.waitFor();
  await canvas.press("Escape");
  await marker.waitFor({ state: "detached" });
  await page.mouse.up();
  assert.deepEqual(roles(await save("cdxml")), original);

  await moveHeat(1, 29);
  await marker.waitFor();
  assert.equal(await marker.getAttribute("data-condition-drop"), "below");
  const waterBox = await water.boundingBox();
  await screenshot(page, "move-reaction-condition-preview.png");
  const waterBottom = waterBox.y + waterBox.height;
  const stackedY = await heatY();
  assert.ok(stackedY > waterBottom, `Heat starts at ${stackedY}, H2O ends at ${waterBottom}`);
  await page.mouse.up();
  assert.deepEqual(await lineGeometry(canvas), bonds);
  assert.deepEqual(await Promise.all([midpoint(0), midpoint(1)]), shaftPoints);
  const updated = [[[], []], [[], ["H2O", "Heat"]]];
  await canvas.press("Control+z");
  assert.deepEqual(roles(await save("cdxml")), original);
  await canvas.press("Control+Shift+z");
  const xml = await save("cdxml", true);
  assert.deepEqual(roles(xml), updated);
  const smiles = "c1ccccc1>>C1CCCCC1\nC1CCCCC1>>C1CCCC1";
  assert.equal((await save("smiles")).toString().trim(), smiles);
  const files = [["cdxml", xml], ["cdx", await save("cdx", true)]];
  for (const [format, buffer] of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name: `condition-drop.${format}`,
      mimeType: "application/octet-stream", buffer });
    await countBonds(17);
    assert.deepEqual(roles(await save("cdxml")), updated);
    assert.equal((await save("smiles")).toString().trim(), smiles);
  }

  await tools.getByText("Tools", { exact: true }).click();
  await tools.getByRole("button", { name: "Commands…" }).click();
  const panel = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = panel.getByRole("textbox", { name: "Drawing snapshot" });
  const before = JSON.parse(await snapshot.inputValue());
  const id = before.objects.find(object => object.text === "Heat").id;
  const [arrow] = before.schemes[0].steps[0].arrows;
  await panel.getByRole("textbox", { name: "Command plan" }).fill(JSON.stringify({
    version: 1, base: before.revision,
    commands: [{ op: "move-reaction-condition", id, arrow, side: "above" }],
  }));
  await panel.getByRole("button", { name: "Preview commands" }).click();
  await panel.getByRole("img", { name: "After commands" }).waitFor();
  await panel.getByText("Preview snapshot", { exact: true }).click();
  const after = JSON.parse(await panel.getByRole("textbox", { name: "Preview snapshot" }).inputValue());
  assert.deepEqual(after.nodes, before.nodes);
  assert.deepEqual(after.bonds, before.bonds);
  assert.deepEqual(after.schemes[0].steps[0].above, [{ object: id }]);
  assert.ok(after.objects.find(object => object.id === id).pos[1] < before.objects.find(object => object.id === arrow).from[1]);
  assert.deepEqual(JSON.parse(await snapshot.inputValue()).schemes, before.schemes);
  await panel.getByRole("button", { name: "Apply commands" }).click();
  await panel.getByRole("button", { name: "Close drawing commands" }).click();
  assert.deepEqual(roles(await save("cdxml")), original);
  await canvas.press("Control+z");
  assert.deepEqual(roles(await save("cdxml")), updated);
});

test("link and unlink a caption along a curved reaction shaft", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const heat = canvas.locator("text").filter({ hasText: /^Heat$/ });
  const marker = canvas.locator("[data-condition-drop]");
  const bend = canvas.locator('[data-arrow-handle=":bend"]');
  const midpoint = (index = 0) => shafts.nth(index).evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  const bendPoint = () => bend.evaluate(circle => {
    const p = new DOMPoint(circle.cx.baseVal.value, circle.cy.baseVal.value).matrixTransform(circle.getScreenCTM());
    return [p.x, p.y];
  });
  const heatOrigin = () => heat.evaluate(text => [text.getAttribute("x"), text.getAttribute("y")]);
  const waitForCurve = data => page.waitForFunction(path =>
    document.querySelector('svg.canvas [data-canvas-layer] path[fill="none"][stroke-width]')?.getAttribute("d") === path, data);
  const waitForHeat = position => page.waitForFunction(([x, y]) =>
    [...document.querySelectorAll("svg.canvas text")].some(text =>
      text.textContent === "Heat" && text.getAttribute("x") === x && text.getAttribute("y") === y), position);
  const dragHeatTo = async (x, y) => {
    const box = await heat.boundingBox();
    await page.mouse.move(box.x + box.width / 2, box.y + box.height / 2);
    await page.mouse.down();
    await page.mouse.move(x, y, { steps: 7 });
  };
  const save = async format => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `curved-reaction-condition.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && format !== "smiles") await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  };
  const stepRoles = buffer => {
    const xml = new DOMParser().parseFromString(buffer.toString(), "application/xml");
    const text = new Map(Array.from(xml.getElementsByTagName("t"), node => [node.getAttribute("id"), node.textContent]));
    return Array.from(xml.getElementsByTagName("step"), step =>
      ["Above", "Below"].map(side => (step.getAttribute(`ReactionStepObjects${side}Arrow`) ?? "")
        .split(/\s+/).filter(Boolean).map(id => text.get(id))));
  };

  for (const [name, x] of [["Benzene", 125], ["Ring", 535], ["5-ring", 945]]) {
    await tool(name);
    await click(x, 350);
  }
  await countBonds(17);
  await tool("Arrow");
  for (const x of [125, 535]) await drag([x, 350], [x + 410, 350]);
  await shafts.nth(1).waitFor({ state: "attached" });
  const originalBonds = await lineGeometry(canvas);
  const uncurved = await midpoint();
  await tool("Select");
  await page.mouse.click(...uncurved);
  const [bx, by] = await bendPoint();
  await page.mouse.move(bx, by);
  await page.mouse.down();
  await page.mouse.move(bx, by - 108, { steps: 6 });
  await page.mouse.up();
  const bow = await midpoint();
  assert.ok(uncurved[1] - bow[1] > 95);
  const curvedPath = await shafts.first().getAttribute("d");
  const secondArrow = await shafts.nth(1).getAttribute("d");

  await tool("Text");
  await click(190, 490);
  const free = page.getByRole("dialog", { name: "Place caption", exact: true });
  await free.getByRole("textbox", { name: "Caption" }).fill("Heat");
  await free.getByRole("button", { name: "Place", exact: true }).click();
  await free.waitFor({ state: "detached" });
  await tool("Select");
  const freePosition = await heatOrigin();
  await dragHeatTo(bow[0], bow[1] - 25);
  await marker.and(canvas.locator('[data-condition-drop="above"]')).waitFor();
  await screenshot(page, "curved-condition-drop-preview.png");
  await page.mouse.up();
  await marker.waitFor({ state: "detached" });
  const abovePosition = await heatOrigin();
  assert.ok((await heat.boundingBox()).y + (await heat.boundingBox()).height < bow[1]);
  await canvas.press("Control+z");
  await waitForHeat(freePosition);
  await canvas.press("Control+Shift+z");
  await waitForHeat(abovePosition);

  await page.mouse.click(...bow);
  const grip = await bendPoint();
  const finish = [grip[0], grip[1] + 30];
  const previewBend = async () => {
    await page.mouse.move(...grip);
    await page.mouse.down();
    await page.mouse.move(...finish, { steps: 5 });
  };
  const pinned = page.getByRole("status").getByText("Conditions stay in place", { exact: false });
  const carried = page.getByRole("status").getByText("Conditions move with the arrow", { exact: false });
  await previewBend();
  await carried.waitFor();
  assert.notDeepEqual(await heatOrigin(), abovePosition);
  await page.keyboard.down("Alt");
  await pinned.waitFor();
  assert.deepEqual(await heatOrigin(), abovePosition);
  const fixedPath = await shafts.first().getAttribute("d");
  assert.notEqual(fixedPath, curvedPath);
  await canvas.press("Escape");
  await page.mouse.up();
  await page.keyboard.up("Alt");
  await waitForCurve(curvedPath);

  await page.mouse.click(...bow);
  await page.keyboard.down("Alt");
  await previewBend();
  await pinned.waitFor();
  assert.deepEqual(await heatOrigin(), abovePosition);
  assert.equal(await shafts.first().getAttribute("d"), fixedPath);
  await page.keyboard.up("Alt");
  await carried.waitFor();
  assert.notDeepEqual(await heatOrigin(), abovePosition);
  await canvas.press("Escape");
  await page.mouse.up();
  await waitForHeat(abovePosition);
  await waitForCurve(curvedPath);

  await dragHeatTo(bow[0], bow[1] + 27);
  await marker.and(canvas.locator('[data-condition-drop="below"]')).waitFor();
  await page.mouse.up();
  await marker.waitFor({ state: "detached" });
  const belowPosition = await heatOrigin();
  assert.ok((await heat.boundingBox()).y > uncurved[1]);
  const linked = [[[], ["Heat"]], [[], []]];
  assert.deepEqual(stepRoles((await save("cdxml")).buffer), linked);
  assert.deepEqual(await lineGeometry(canvas), originalBonds);
  assert.deepEqual(await shafts.evaluateAll(paths => paths.map(path => path.getAttribute("d"))), [curvedPath, secondArrow]);

  await heat.click({ button: "right" });
  await page.getByRole("menuitem", { name: "Unlink reaction condition", exact: true }).click();
  await page.getByRole("status").getByText("Reaction condition unlinked", { exact: true }).waitFor();
  assert.deepEqual(await heatOrigin(), belowPosition);
  assert.deepEqual(stepRoles((await save("cdxml")).buffer), [[[], []], [[], []]]);
  await canvas.press("Control+z");
  const exports = [await save("cdxml"), await save("cdx")];
  assert.deepEqual(stepRoles(exports[0].buffer), linked);
  const identity = "c1ccccc1>>C1CCCCC1\nC1CCCCC1>>C1CCCC1";
  assert.equal((await save("smiles")).buffer.toString().trim(), identity);

  const nativeSaves = ["curved-reaction-chord", "curved-reaction-chord-up"].flatMap(name =>
    ["cdxml", "cdx"].map(format => resolve(import.meta.dirname, `../fixtures/native/${name}.${format}`)));
  for (const payload of [...exports, ...nativeSaves]) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(payload);
    await countBonds(17);
    await heat.waitFor();
    assert.equal(await shafts.count(), 2);
    assert.ok((await heat.boundingBox()).y > (await midpoint())[1]);
    assert.deepEqual(stepRoles((await save("cdxml")).buffer), linked);
    assert.equal((await save("smiles")).buffer.toString().trim(), identity);
  }
});

test("drag a drawn reagent onto a reaction step and transfer it to the next step", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  for (const [name, x, y] of [["Benzene", 180, 310], ["Ring", 510, 310], ["5-ring", 840, 310], ["Benzene", 540, 148]]) {
    await tool(name);
    await click(x, y);
  }
  await countBonds(23);
  const reagent = () => canvas.locator("[data-bond]").evaluateAll(bonds => {
    const vertices = bonds.slice(17).flatMap(bond => {
      const line = bond.querySelector("line");
      return [1, 2].map(end => {
        const p = new DOMPoint(line[`x${end}`].baseVal.value, line[`y${end}`].baseVal.value)
          .matrixTransform(line.getScreenCTM());
        return [p.x, p.y];
      });
    });
    const center = [0, 1].map(i => (Math.min(...vertices.map(p => p[i])) + Math.max(...vertices.map(p => p[i]))) / 2);
    const grip = vertices[8].map((value, i) => (value + vertices[9][i]) / 2);
    return { center, grip, vertex: vertices[0] };
  });
  await tool("Nitrogen (N)");
  await page.mouse.click(...(await reagent()).vertex);
  await canvas.getByText("N", { exact: true }).waitFor();
  await tool("Arrow");
  for (const x of [180, 510]) await drag([x, 310], [x + 330, 310]);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const middle = index => shafts.nth(index).evaluate(path => {
    const point = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [point.x, point.y];
  });
  const arrows = await Promise.all([middle(0), middle(1)]);
  const file = tools.getByText("File", { exact: true });
  const save = async format => {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `dragged-reagent.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, buffer: await readFile(await download.path()) };
  };
  const smiles = async () => (await save("smiles")).buffer.toString().trim().split(/\n/);
  const original = ["c1ccccc1>>C1CCCCC1", "C1CCCCC1>>C1CCCC1", "c1ccncc1"];
  const aboveFirst = ["c1ccccc1>c1ccncc1>C1CCCCC1", original[1]];
  const belowSecond = [original[0], "C1CCCCC1>c1ccncc1>C1CCCC1"];
  assert.deepEqual(await smiles(), original);

  await tool("Select");
  const initial = await reagent();
  await page.mouse.dblclick(...initial.grip);
  const beginMove = async (step, dy) => {
    const { center, grip } = await reagent();
    const target = [arrows[step][0], arrows[step][1] + dy];
    await page.mouse.move(...grip);
    await page.mouse.down();
    await page.mouse.move(...grip.map((value, i) => value + target[i] - center[i]), { steps: 8 });
  };
  const marker = canvas.locator("[data-condition-drop]");
  await beginMove(0, -25);
  await marker.waitFor();
  assert.equal(await marker.getAttribute("data-condition-drop"), "above");
  await page.keyboard.down("Shift");
  await marker.waitFor({ state: "detached" });
  await page.keyboard.up("Shift");
  await marker.waitFor();
  await canvas.press("Escape");
  await marker.waitFor({ state: "detached" });
  await page.mouse.up();
  assert.deepEqual(await reagent(), initial);
  assert.deepEqual(await smiles(), original);

  const geometry = await lineGeometry(canvas);
  await beginMove(0, -25);
  await marker.waitFor();
  await page.mouse.up();
  assert.deepEqual(await smiles(), aboveFirst);
  // The painted shaft stops before the arrowhead, and the visible bond ends stop at N.
  near((await reagent()).center[0], arrows[0][0], 16);
  assert.ok((await reagent()).center[1] < arrows[0][1] - 35);

  await beginMove(1, 29);
  await marker.waitFor();
  assert.equal(await marker.getAttribute("data-condition-drop"), "below");
  await screenshot(page, "move-reagent-to-next-step.png");
  await page.mouse.up();
  assert.deepEqual(await smiles(), belowSecond);
  assert.deepEqual((await lineGeometry(canvas)).slice(0, 20), geometry.slice(0, 20));
  for (const [index, line] of (await lineGeometry(canvas)).entries()) near(bondLength(line), bondLength(geometry[index]), 0.0001);
  await canvas.press("Control+z");
  assert.deepEqual(await smiles(), aboveFirst);
  await canvas.press("Control+Shift+z");
  assert.deepEqual(await smiles(), belowSecond);
  const linked = await reagent();
  await page.mouse.click(...linked.grip, { button: "right" });
  await page.getByRole("menuitem", { name: "Unlink reaction reagent", exact: true }).click();
  assert.deepEqual(await smiles(), original);
  assert.deepEqual(await reagent(), linked);
  await canvas.press("Control+z");
  assert.deepEqual(await smiles(), belowSecond);

  for (const format of ["cdxml", "cdx"]) {
    const sample = await save(format);
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await file.click();
    await tools.locator('input[type=file]').setInputFiles({ ...sample, mimeType: "application/octet-stream" });
    await countBonds(23);
    assert.deepEqual(await smiles(), belowSecond);
  }
  await tools.getByText("Tools", { exact: true }).click();
  await tools.getByRole("button", { name: "Commands…" }).click();
  const panel = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = JSON.parse(await panel.getByRole("textbox", { name: "Drawing snapshot" }).inputValue());
  const atom = snapshot.nodes.find(atom => atom.elem === "N").id;
  const arrow = snapshot.schemes[0].steps[0].arrows[0];
  await panel.getByRole("textbox", { name: "Command plan" }).fill(JSON.stringify({
    version: 1, base: snapshot.revision,
    commands: [{ op: "move-reaction-condition", atom, arrow, side: "above" }],
  }));
  await panel.getByRole("button", { name: "Preview commands" }).click();
  await panel.getByRole("button", { name: "Apply commands" }).click();
  await panel.getByRole("button", { name: "Close drawing commands" }).click();
  assert.deepEqual(await smiles(), aboveFirst);
  await canvas.press("Control+z");
  assert.deepEqual(await smiles(), belowSecond);
});

test("transform just the selected reaction arrow and carry its conditions", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const geometry = index => shafts.nth(index).evaluate(path => {
    const matrix = path.getScreenCTM();
    const length = path.getTotalLength();
    return [0, length / 2, length].map(distance => {
      const point = path.getPointAtLength(distance).matrixTransform(matrix);
      return [point.x, point.y];
    });
  });
  const text = name => canvas.getByText(name, { exact: true });
  const center = async label => {
    const box = await text(label).boundingBox();
    return [box.x + box.width / 2, box.y + box.height / 2];
  };
  const firstCaption = "Hydrogen";
  const secondCaption = "Heat";
  for (const [name, x] of [["Benzene", 200], ["Ring", 560], ["5-ring", 920]]) {
    await tool(name);
    await click(x, 305);
  }
  await countBonds(17);
  await tool("Arrow");
  for (const x of [200, 560]) await drag([x, 305], [x + 360, 305]);
  await tool("Text");
  const placement = page.getByRole("dialog", { name: "Add reaction condition" });
  const entry = placement.getByRole("textbox", { name: "Reaction condition", exact: true });
  for (const [index, caption] of [[0, firstCaption], [1, secondCaption]]) {
    await page.mouse.click(...(await geometry(index))[1]);
    await entry.fill(caption);
    await entry.press("Enter");
    await placement.waitFor({ state: "detached" });
    await text(caption).waitFor();
  }
  await tool("Select");
  const rings = await lineGeometry(canvas);
  const first = await geometry(0);
  const second = await geometry(1);
  const fontSize = () => text(firstCaption).evaluate(node => getComputedStyle(node).fontSize);
  const size = await fontSize();
  const original = await center(firstCaption);
  const stationary = await center(secondCaption);
  assert.ok(original[1] < first[1][1] - 8);
  const selectArrow = async () => page.mouse.click(...(await geometry(0))[1]);
  const fixed = async () => {
    assert.deepEqual(await lineGeometry(canvas), rings);
    assert.deepEqual(await geometry(1), second);
    assert.deepEqual(await center(secondCaption), stationary);
  };
  const flip = async () => {
    await selectArrow();
    await tools.getByText("Edit", { exact: true }).click();
    await tools.getByLabel("Arrange selection").selectOption("flip-y");
    await page.getByText("Selection arranged", { exact: true }).waitFor();
  };
  await flip();
  const reflected = await center(firstCaption);
  assert.ok(reflected[1] > first[1][1] + 8, "flipping only the arrow carries the caption below its shaft");
  near(reflected[0], original[0], 0.01);
  near(reflected[1] + original[1], 2 * first[1][1], 6);
  assert.equal(await fontSize(), size);
  await fixed();
  await canvas.press("ControlOrMeta+z");
  await page.getByText("Undone", { exact: true }).waitFor();
  assert.deepEqual(await center(firstCaption), original);

  const dialog = page.getByRole("dialog", { name: "Transform selection", exact: true });
  const openTransform = async () => {
    await selectArrow();
    await canvas.press("Shift+d");
    await dialog.waitFor();
    const x = dialog.getByLabel("Centre X (pt)");
    await x.fill(String(Number(await x.inputValue()) + 8));
    await dialog.getByLabel("Rotation (°)").fill("35");
    await dialog.getByLabel("Scale (%)").fill("80");
    await page.waitForFunction(() => {
      const path = document.querySelector('svg.canvas path[fill="none"][stroke-width]');
      return Math.abs(path.getPointAtLength(0).y - path.getPointAtLength(path.getTotalLength()).y) > 30;
    });
  };
  await openTransform();
  const previewGeometry = await geometry(0);
  const previewCaption = await center(firstCaption);
  const [x1, y1] = previewGeometry[0], [x2, y2] = previewGeometry[2];
  const [cx, cy] = previewCaption;
  const projected = ((cx - x1) * (x2 - x1) + (cy - y1) * (y2 - y1)) / ((x2 - x1) ** 2 + (y2 - y1) ** 2);
  assert.ok(projected > 0.46 && projected < 0.56, "the caption stays centred along the rotated shaft");
  assert.ok(Math.abs(previewCaption[0] - original[0]) > 6);
  assert.equal(await fontSize(), size);
  await fixed();
  await dialog.getByRole("button", { name: "Cancel", exact: true }).click();
  await dialog.waitFor({ state: "detached" });
  assert.deepEqual(await center(firstCaption), original);
  await openTransform();
  await dialog.getByRole("button", { name: "Apply", exact: true }).click();
  await dialog.waitFor({ state: "detached" });
  assert.deepEqual(await center(firstCaption), previewCaption);
  await canvas.press("ControlOrMeta+z");
  await page.getByText("Undone", { exact: true }).waitFor();
  assert.deepEqual(await center(firstCaption), original);
  await canvas.press("ControlOrMeta+Shift+z");
  await page.getByText("Redone", { exact: true }).waitFor();
  assert.deepEqual(await center(firstCaption), previewCaption);
  await fixed();
  await canvas.press("ControlOrMeta+z");
  await page.getByText("Undone", { exact: true }).waitFor();
  await flip();
  await click(1080, 490);
  await screenshot(page, "flipped-reaction-condition.png");

  const file = tools.getByText("File", { exact: true });
  async function save(format) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const name = `flipped-reaction-condition.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  const native = resolve(import.meta.dirname, "../fixtures/native/flipped-reaction-condition.cdx");
  const copies = [await save("cdxml"), await save("cdx"), await save("svg"), native];
  const xml = new DOMParser().parseFromString(copies[0].buffer.toString(), "application/xml");
  const captions = [...xml.getElementsByTagName("t")];
  const [step, next] = [...xml.getElementsByTagName("step")];
  const captionId = label => captions.find(caption => caption.textContent.trim() === label).getAttribute("id");
  assert.equal(step.getAttribute("ReactionStepObjectsBelowArrow"), captionId(firstCaption));
  assert.equal(next.getAttribute("ReactionStepObjectsAboveArrow"), captionId(secondCaption));
  for (const saved of copies) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(saved);
    await countBonds(17);
    assert.ok((await center(firstCaption))[1] > (await geometry(0))[1][1] + 8);
    assert.ok((await center(secondCaption))[1] < (await geometry(1))[1][1] - 8);
    const output = (await save("smiles")).buffer.toString().trim().split(/\r?\n/);
    assert.deepEqual(output, ["c1ccccc1>>C1CCCCC1", "C1CCCCC1>>C1CCCC1"]);
  }
});

test("resize a drawn reaction route without bringing its conditions onto the shafts", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  for (const [name, x] of [["Benzene", 180], ["Ring", 540], ["5-ring", 900]]) {
    await tool(name);
    await click(x, 300);
  }
  await countBonds(17);
  await tool("Arrow");
  for (const x of [180, 540]) await drag([x, 300], [x + 360, 300]);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const middle = index => shafts.nth(index).evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  const placement = page.getByRole("dialog", { name: "Add reaction condition" });
  const entry = placement.getByRole("textbox", { name: "Reaction condition", exact: true });
  await tool("Text");
  for (const [index, caption, side] of [[0, "H₂, Pd/C", "above"], [0, "EtOH, 25 °C", "above"], [1, "Heat", "below"]]) {
    await page.mouse.click(...await middle(index));
    await entry.fill(caption);
    await textSettings(placement);
    await placement.getByRole("combobox", { name: "Condition position" }).selectOption(side);
    await entry.press("Enter");
    await placement.waitFor({ state: "detached" });
  }
  await tool("Select");
  await canvas.press("Control+a");
  const transform = async () => {
    await tools.getByText("Edit", { exact: true }).click();
    await tools.getByRole("combobox", { name: "Arrange selection" }).selectOption("transform");
  };
  const dialog = page.getByRole("dialog", { name: "Transform selection", exact: true });
  const scale = dialog.getByRole("spinbutton", { name: "Scale (%)", exact: true });
  const angle = dialog.getByRole("spinbutton", { name: "Rotation (°)", exact: true });
  const initial = await lineGeometry(canvas);
  const boxes = async () => Promise.all([/^H[₂2], Pd\/C$/, "EtOH, 25 °C", "Heat"].map(caption =>
    canvas.getByText(caption, { exact: true }).boundingBox()));
  const bottom = box => box.y + box.height;
  const turnedClearances = async () => {
    const [closer, farther, above] = await boxes();
    const [[, firstY], [, secondY]] = await Promise.all([middle(0), middle(1)]);
    assert.ok(closer.y > firstY + 3 && farther.y > bottom(closer), "both rows fit below the turned arrow");
    assert.ok(bottom(above) < secondY - 3, "Heat fits above the second arrow");
  };
  const waitForGeometry = lines => page.waitForFunction(x => {
    const bonds = document.querySelectorAll("svg.canvas [data-bond] line");
    return bonds[bonds.length - 1]?.x1.baseVal.value === x;
  }, lines.at(-1)[0]);
  const corner = async id => {
    const { x, y, width, height } = await canvas.locator(`[data-transform-handle="${id}"]`).boundingBox();
    return [x + width / 2, y + height / 2];
  };
  const [fixed, grip] = await Promise.all([corner(0), corner(2)]);
  await page.mouse.move(...grip);
  await page.mouse.down();
  await page.mouse.move(...grip.map((value, i) => fixed[i] + 0.45 * (value - fixed[i])), { steps: 5 });
  await screenshot(page, "resized-reaction-route-preview.png");
  const [closer, farther, below] = await boxes();
  const [[, firstY], [, secondY]] = await Promise.all([middle(0), middle(1)]);
  assert.ok(bottom(closer) < firstY - 3, `first caption ends at ${bottom(closer)}, shaft is at ${firstY}`);
  assert.ok(bottom(farther) < closer.y, "the two caption rows are separate");
  assert.ok(below.y > secondY + 3, "the caption under the second arrow clears its shaft");
  const outline = await canvas.locator("[data-transform-frame] polygon").boundingBox();
  assert.ok(outline.y < farther.y && bottom(outline) > bottom(below), "the preview outline encloses the captions");
  const preview = await lineGeometry(canvas);
  near(bondLength(preview.at(-1)), 0.45 * bondLength(initial.at(-1)), 0.04);
  await canvas.press("Escape");
  await page.mouse.up();
  await waitForGeometry(initial);
  assert.deepEqual(await lineGeometry(canvas), initial);

  await transform();
  await scale.fill("45");
  await angle.fill("180");
  await page.waitForFunction(() => {
    const shaft = document.querySelector('svg.canvas path[fill="none"][stroke-width]');
    return shaft && shaft.getPointAtLength(0).x > shaft.getPointAtLength(shaft.getTotalLength()).x;
  });
  await turnedClearances();
  const turned = await lineGeometry(canvas);
  const firstDirection = lines => Math.sign(lines.at(-1)[2] - lines.at(-1)[0]);
  assert.equal(firstDirection(turned), -firstDirection(initial));
  near(bondLength(turned.at(-1)), 0.45 * bondLength(initial.at(-1)));
  await dialog.getByRole("button", { name: "Apply", exact: true }).click();
  await dialog.waitFor({ state: "detached" });
  await canvas.press("Control+z");
  await waitForGeometry(initial);
  assert.deepEqual(await lineGeometry(canvas), initial);
  await canvas.press("Control+Shift+z");
  await waitForGeometry(turned);
  assert.deepEqual(await lineGeometry(canvas), turned);
  await click(1100, 440);
  await screenshot(page, "turned-reaction-route.png");

  const save = async (format, artifact = false) => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && artifact) await download.saveAs(resolve(folder, `transformed-reaction-route.${format}`));
    return readFile(await download.path());
  };
  const roles = buffer => {
    const xml = new DOMParser().parseFromString(buffer.toString(), "application/xml");
    const captions = new Map(Array.from(xml.getElementsByTagName("t"),
      node => [node.getAttribute("id"), node.textContent.replace("₂", "2")]));
    return Array.from(xml.getElementsByTagName("step"), step =>
      ["Above", "Below"].map(side => (step.getAttribute(`ReactionStepObjects${side}Arrow`) ?? "")
        .split(/\s+/).filter(Boolean).map(id => captions.get(id))));
  };
  const expected = [[[], ["H2, Pd/C", "EtOH, 25 °C"]], [["Heat"], []]];
  const smiles = "c1ccccc1>>C1CCCCC1\nC1CCCCC1>>C1CCCC1";
  const xml = await save("cdxml", true);
  assert.deepEqual(roles(xml), expected);
  const files = [["cdxml", xml], ["cdx", await save("cdx", true)]];
  for (const [format, buffer] of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name: `transformed-route.${format}`,
      mimeType: "application/octet-stream", buffer });
    await countBonds(17);
    assert.deepEqual(roles(await save("cdxml")), expected);
    assert.equal((await save("smiles")).toString().trim(), smiles);
  }
});

test("paste a mapped route with one editable intermediate and reopen its file exports", async t => {
  const { page, canvas, tools, click, countBonds } = await drawing(t);
  const input = "[CH3:1001][CH2:2]Br>O>[CH3:1001][CH2:2]O\n"
    + "O[CH2:2][CH3:1001].CC(=O)O>O=S(=O)(O)O>CC(=O)O[CH2:2][CH3:1001]";
  const dialog = page.getByRole("dialog", {name: "Insert a structure"});
  const checkbox = dialog.getByRole("checkbox", {name: "Link matching reaction steps"});
  const status = page.getByRole("status");
  const file = tools.getByText("File", {exact: true});
  const frame = canvas.locator("[data-transform-frame]");
  const shafts = () => canvas.locator('path[fill="none"][stroke-width]').evaluateAll(paths =>
    paths.map(path => path.getAttribute("d")));
  async function insert(link) {
    await canvas.press("Control+k");
    const field = dialog.getByRole("textbox");
    await field.fill(input.split("\n")[0]);
    await dialog.getByRole("button", { name: "Insert", exact: true })
      .and(dialog.locator("button:enabled")).waitFor();
    assert.equal(await checkbox.count(), 0);
    await field.fill(input);
    await checkbox.waitFor();
    assert.equal(await checkbox.isChecked(), false);
    if (link) {
      await checkbox.click();
      await dialog.locator("input:checked").waitFor();
    }
    await dialog.getByRole("button", {name: link ? "Preview placement" : "Insert", exact: true}).click();
    await dialog.waitFor({state: "detached"});
  }
  async function inspect() {
    await tools.getByText("Tools", {exact: true}).click();
    await tools.getByRole("button", {name: "Commands…", exact: true}).click();
    const panel = page.getByRole("dialog", {name: "Drawing commands"});
    const drawing = JSON.parse(await panel.getByRole("textbox", {name: "Drawing snapshot"}).inputValue());
    await panel.getByRole("button", {name: "Close drawing commands"}).click();
    return drawing;
  }
  function checkRoute(drawing) {
    assert.equal(drawing.nodes.length, 22);
    assert.equal(drawing.schemes.length, 1);
    const [a, b] = drawing.schemes[0].steps;
    const middle = a.products[0];
    assert.deepEqual(b.reactants.find(atoms => atoms.includes(middle[0])), middle);
    assert.equal(a.above.length, 1);
    assert.equal(b.above.length, 1);
    assert.equal(b.pluses.length, 1);
    assert.deepEqual(a["atom-map"].map(pair => pair[1]).sort(), b["atom-map"].map(pair => pair[0]).sort());
    assert.equal(a["atom-map"].length, 2);
    assert.ok(a["follow-participants?"] && b["follow-participants?"]);
    return middle;
  }
  async function save(format, artifact) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", {name: `Save ${format.toUpperCase()}`, exact: true}).click()]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && artifact) await download.saveAs(resolve(folder, `linked-smiles-route.${format}`));
    return readFile(await download.path());
  }

  await insert(false);
  await countBonds(18);
  assert.equal((await inspect()).schemes.length, 2);
  const originalSmiles = (await save("smiles")).toString();
  await canvas.press("Control+z");
  await countBonds(0);

  await canvas.press("Control+k");
  await dialog.getByRole("textbox").fill(input);
  await checkbox.press("Escape");
  await dialog.waitFor({state: "detached"});
  await insert(true);
  await status.getByText("Click or press Enter to place", {exact: false}).waitFor();
  await canvas.press("Escape");
  await countBonds(0);
  await insert(true);
  await status.getByText("Click or press Enter to place", {exact: false}).waitFor();
  await canvas.press("Enter");
  await status.getByText("Placed imported drawing", {exact: false}).waitFor();
  await countBonds(16);
  await canvas.press("f");
  await click(16, 16);
  await frame.waitFor({state: "detached"});
  const before = await inspect();
  const middle = checkRoute(before);
  assert.equal((await save("smiles")).toString(), originalSmiles);
  await screenshot(page, "linked-smiles-route.png");

  const bond = before.bonds.find(({ends}) => ends.every(id => middle.includes(id)));
  const contact = await canvas.locator(`[data-bond="${bond.id}"] line`).first().evaluate(line => {
    const p = new DOMPoint((line.x1.baseVal.value + line.x2.baseVal.value) / 2,
      (line.y1.baseVal.value + line.y2.baseVal.value) / 2).matrixTransform(line.getScreenCTM());
    return [p.x, p.y];
  });
  const beforeMove = await shafts();
  assert.equal(beforeMove.length, 2);
  await page.mouse.dblclick(...contact);
  await frame.waitFor();
  await page.mouse.move(...contact);
  await page.mouse.down();
  await page.mouse.move(contact[0] + 10, contact[1] + 45, {steps: 6});
  await page.waitForFunction(before => {
    const paths = Array.from(document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]'));
    return paths.length === 2 && paths[0].getAttribute("d") !== before[0];
  }, beforeMove);
  await page.mouse.up();
  assert.equal((await shafts())[1], beforeMove[1]);
  const moved = await inspect();
  checkRoute(moved);
  const plusId = before.schemes[0].steps[1].pluses[0];
  const plusPosition = document => document.objects.find(object => object.id === plusId).pos;
  assert.notDeepEqual(plusPosition(moved), plusPosition(before));
  await canvas.press("Control+z");
  await status.getByText("Undone", {exact: true}).waitFor();
  assert.deepEqual(await shafts(), beforeMove);

  const outputs = new Map();
  for (const format of ["cdxml", "cdx", "svg"]) outputs.set(format, await save(format, true));
  for (const [format, buffer] of outputs) {
    await file.click();
    await tools.getByRole("button", {name: "New drawing", exact: true}).click();
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles({name: `linked-smiles-route.${format}`, mimeType: "application/octet-stream", buffer});
    await countBonds(16);
    checkRoute(await inspect());
  }
});

test("move a selected fused reaction intermediate by its shared bond without stretching", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  const arrows = canvas.locator('path[fill="none"][stroke-width]');
  const shafts = () => arrows.evaluateAll(paths => paths.map(path => path.getAttribute("d")));
  const caption = canvas.getByText("Heat", { exact: true });
  const conditions = () => caption.evaluate(node =>
    ["x", "y"].map(key => node.closest("text").getAttribute(key)));
  const clickArrow = async index => page.mouse.click(...await arrows.nth(index).evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  }));
  const intermediate = async (x, y) => {
    await page.mouse.dblclick(...await point([x, y]));
    await canvas.locator("[data-transform-frame]").waitFor();
  };
  const save = async (format, name) => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && name) await download.saveAs(resolve(folder, name));
    return readFile(await download.path());
  };
  const follow = page.getByRole("button", { name: "Follow molecules", exact: true });

  await tool("Benzene");
  for (const x of [190, 495, 800]) await click(x, 285);
  await tool("5-ring");
  await drag([505, 254], [505, 220]);
  await countBonds(22);
  await tool("Arrow");
  await drag([190, 285], [495, 285]);
  await page.getByText("Reaction step linked", { exact: true }).waitFor();
  await drag([495, 285], [800, 285]);
  await arrows.nth(1).waitFor({ state: "attached" });
  await tool("Text");
  await click(329, 239);
  const text = page.getByRole("dialog", { name: "Place caption" });
  await text.getByRole("textbox", { name: "Caption" }).fill("Heat");
  await text.getByRole("button", { name: "Place", exact: true }).click();
  await caption.waitFor();
  await tool("Select");
  await clickArrow(0);
  await follow.waitFor();
  assert.equal(await follow.getAttribute("aria-pressed"), "true");
  await page.getByRole("button", { name: "Reaction steps…", exact: true }).click();
  const editor = page.getByRole("region", { name: "Reaction scheme editor" });
  await editor.getByRole("button", { name: "Above arrow", exact: true }).click();
  await caption.click();
  await editor.getByRole("button", { name: "Apply scheme", exact: true }).click();
  await editor.waitFor({ state: "detached" });

  const original = await shafts();
  const originalCaption = await conditions();
  const originalBonds = await lineGeometry(canvas);
  await click(1010, 490);
  if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) await save("cdxml", "before-intermediate-bond-drag.cdxml");
  const sharedBond = [495, 254];
  const destination = [440, 144];
  await intermediate(...sharedBond);
  await page.keyboard.down("Alt");
  await drag(sharedBond, destination);
  await page.keyboard.up("Alt");
  await countBonds(32);
  assert.deepEqual(await shafts(), original);
  await canvas.press("Control+z");
  await countBonds(22);
  assert.deepEqual(await lineGeometry(canvas), originalBonds);
  await click(1010, 490);
  await intermediate(...sharedBond);
  await page.mouse.move(...await point(sharedBond));
  await canvas.locator("[data-bond-highlight]").waitFor();
  await page.mouse.down();
  await page.mouse.move(...await point(destination), { steps: 6 });
  await page.waitForFunction(before => Array.from(document.querySelectorAll("svg.canvas [data-bond] line"))
    .some((line, i) => line.x1.baseVal.value !== before[i][0] || line.y1.baseVal.value !== before[i][1]), originalBonds);
  await screenshot(page, "reaction-intermediate-bond-drag.png");
  const shifted = await shafts();
  const shiftedCaption = await conditions();
  const shiftedBonds = await lineGeometry(canvas);
  assert.ok(shifted.every((path, i) => path !== original[i]));
  assert.notDeepEqual(shiftedCaption, originalCaption);
  assert.deepEqual(shiftedBonds.slice(0, 9), originalBonds.slice(0, 9));
  assert.deepEqual(shiftedBonds.slice(18, 27), originalBonds.slice(18, 27));
  assert.equal(shiftedBonds.length, originalBonds.length);
  const displacement = shiftedBonds[9].slice(0, 2).map((value, axis) => value - originalBonds[9][axis]);
  assert.ok(displacement.every(value => value < 0), "the fused intermediate moves together");
  for (const index of [...originalBonds.keys()].filter(i => (9 <= i && i < 18) || i >= 27)) {
    shiftedBonds[index].forEach((value, axis) => near(value - originalBonds[index][axis], displacement[axis % 2], 0.00005));
  }
  await page.getByText("Moving artwork · Alt to duplicate", { exact: true }).waitFor();
  await page.keyboard.down("Alt");
  await countBonds(32);
  assert.deepEqual(await shafts(), original);
  assert.deepEqual(await conditions(), originalCaption);
  assert.deepEqual((await lineGeometry(canvas)).slice(0, originalBonds.length), originalBonds);
  await page.keyboard.up("Alt");
  await countBonds(22);
  assert.deepEqual(await lineGeometry(canvas), shiftedBonds);
  await page.mouse.up();

  await canvas.press("Control+z");
  await page.waitForFunction(d => [...document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]')]
    .every((path, i) => path.getAttribute("d") === d[i]), original);
  assert.deepEqual(await conditions(), originalCaption);
  assert.deepEqual(await lineGeometry(canvas), originalBonds);
  await canvas.press("Control+Shift+z");
  await page.waitForFunction(d => [...document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]')]
    .every((path, i) => path.getAttribute("d") === d[i]), shifted);
  assert.deepEqual(await conditions(), shiftedCaption);

  await clickArrow(0);
  await follow.click();
  await page.getByRole("button", { name: "Follow molecules", exact: true, pressed: false }).waitFor();
  await intermediate(469, 191);
  await drag([469, 191], [469, 148]);
  const independent = await shafts();
  assert.equal(independent[0], shifted[0]);
  assert.notEqual(independent[1], shifted[1]);
  await canvas.press("Control+z");
  await canvas.press("Control+z");
  await click(1010, 490);
  await page.waitForFunction(d => [...document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]')]
    .every((path, i) => path.getAttribute("d") === d[i]), shifted);
  assert.deepEqual(await conditions(), shiftedCaption);
  await screenshot(page, "follow-reaction-molecules.png");

  const reaction = "c1ccccc1>>c1ccc2c(c1)CCC2\nc1ccc2c(c1)CCC2>>c1ccccc1";
  assert.equal((await save("smiles")).toString().trim(), reaction);
  const files = [];
  for (const format of ["cdxml", "cdx"]) {
    const name = `follow-reaction-molecules.${format}`;
    files.push({ name, mimeType: "application/octet-stream", buffer: await save(format, name) });
  }
  for (const file of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(22);
    assert.equal((await save("smiles")).toString().trim(), reaction);
    for (const index of [0, 1]) {
      await clickArrow(index);
      await follow.waitFor();
      assert.equal(await follow.getAttribute("aria-pressed"), "true");
    }
  }
});

test("grow a reaction intermediate through the space used by its conditions", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  await tool("Benzene");
  for (const x of [240, 420, 690]) await click(x, 300);
  await tool("Bond");
  await drag([456, 300], [492, 300]);
  await drag([726, 300], [762, 300]);
  await drag([762, 300], [780, 269]);
  await tool("Oxygen (O)");
  for (const x of [492, 762]) await click(x, 300);
  await countBonds(21);
  await tool("Arrow");
  for (const [a, b] of [[240, 420], [420, 690]]) await drag([a, 300], [b, 300]);

  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const mid = index => shafts.nth(index).evaluate(path => {
    const point = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [point.x, point.y];
  });
  const title = "Aqueous H2O2, Fe catalyst, MeCN, 0 °C to rt";
  const caption = canvas.getByText(title, { exact: true });
  const control = canvas.getByText("MeI", { exact: true });
  const dialog = page.getByRole("dialog", { name: "Add reaction condition" });
  await tool("Text");
  for (const [i, value] of [[0, title], [1, "MeI"]]) {
    await page.mouse.click(...await mid(i));
    await dialog.getByRole("textbox", { name: "Reaction condition" }).fill(value);
    await dialog.getByRole("button", { name: "Place", exact: true }).click();
    await dialog.waitFor({ state: "detached" });
  }

  await tool("Bond");
  const start = await point([438, 269]);
  const end = await point([438, 232]);
  const old = await caption.boundingBox();
  const controlBox = await control.boundingBox();
  const waitForCaptionY = y => page.waitForFunction(({ title, y }) => {
    const caption = [...document.querySelectorAll("svg.canvas text")].find(node => node.textContent === title);
    return caption && Math.abs(caption.getBoundingClientRect().y - y) < 0.1;
  }, { title, y });
  await page.mouse.move(...start);
  await page.mouse.down();
  await page.mouse.move(...end, { steps: 4 });
  await countBonds(22);
  await screenshot(page, "growing-intermediate-condition-preview.png");
  const preview = await caption.boundingBox();
  assert.ok(preview.y + preview.height < end[1] - 5, "new bond reaches through the condition");
  near(preview.x, old.x, 0.1);
  assert.deepEqual(await control.boundingBox(), controlBox);
  await canvas.press("Escape");
  await page.mouse.up();
  await countBonds(21);
  await waitForCaptionY(old.y);

  await tool("Select");
  await canvas.dblclick({ position: { x: 420, y: 269 } });
  await drag([420, 269], [420, 227]);
  await canvas.press("Escape");
  const intermediate = await canvas.locator("[data-bond]").evaluateAll(edges => {
    const ring = edges.slice(6, 12).map(edge => edge.getBoundingClientRect());
    return { left: Math.min(...ring.map(box => box.left)), top: Math.min(...ring.map(box => box.top)) };
  });
  const moved = await caption.boundingBox();
  assert.ok(intermediate.top < start[1] - 30, "the intermediate moved as one molecule");
  assert.ok(moved.y + moved.height < intermediate.top || moved.x + moved.width < intermediate.left,
    "a moved intermediate reaches through the condition");
  await screenshot(page, "moved-intermediate-condition.png");
  await canvas.press("Control+z");
  await waitForCaptionY(old.y);

  await tool("Bond");
  await drag([438, 269], [438, 232]);
  await countBonds(22);
  await waitForCaptionY(preview.y);
  await canvas.press("Control+z");
  await countBonds(21);
  await waitForCaptionY(old.y);
  await canvas.press("Control+Shift+z");
  await countBonds(22);
  await waitForCaptionY(preview.y);
  await screenshot(page, "grown-intermediate-condition.png");

  async function save(format, artifact = false) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (artifact && folder) await download.saveAs(resolve(folder, `grown-intermediate-condition.${format}`));
    return readFile(await download.path());
  }
  const verify = async () => {
    const xml = new DOMParser().parseFromString((await save("cdxml")).toString(), "application/xml");
    const steps = Array.from(xml.getElementsByTagName("step"));
    const captions = new Map(Array.from(xml.getElementsByTagName("t"), t => [t.getAttribute("id"), t.textContent]));
    assert.deepEqual(steps.map(s => captions.get(s.getAttribute("ReactionStepObjectsAboveArrow"))), [title, "MeI"]);
    assert.equal(steps[0].getAttribute("ReactionStepProducts"), steps[1].getAttribute("ReactionStepReactants"));
    const smiles = (await save("smiles")).toString().trim().split(/\r?\n/);
    assert.deepEqual(smiles, ["c1ccccc1>>Cc1ccccc1O", "Cc1ccccc1O>>COc1ccccc1"]);
  };
  await verify();
  const files = [["browser.cdx", await save("cdx", true)], ["browser.cdxml", await save("cdxml", true)]];
  for (const format of ["cdx", "cdxml"]) {
    const name = `grown-intermediate-tagged-native.${format}`;
    files.push([name, await readFile(new URL(`../fixtures/native/${name}`, import.meta.url))]);
  }
  for (const [name, buffer] of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(22);
    await caption.waitFor();
    await verify();
  }
});

test("split a linked intermediate with the eraser and move each new participant", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  await tool("Benzene");
  for (const x of [145, 475]) await click(x, 288);
  await tool("5-ring");
  await click(810, 288);
  await tool("Bond");
  await drag([439, 288], [403, 288]);
  await drag([403, 288], [385, 257]);
  await countBonds(19);
  await tool("Arrow");
  for (const x of [145, 475]) await drag([x, 288], [x === 145 ? 475 : 810, 288]);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  await shafts.nth(1).waitFor({ state: "attached" });
  const geometry = () => shafts.evaluateAll(paths => paths.map(path => path.getAttribute("d")));
  const mid = index => shafts.nth(index).evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });

  await tool("Text");
  for (const [i, text] of [[0, "Heat"], [1, "Workup"]]) {
    await page.mouse.click(...await mid(i));
    const condition = page.getByRole("dialog", { name: "Add reaction condition" });
    await condition.getByRole("textbox", { name: "Reaction condition" }).fill(text);
    await condition.getByRole("button", { name: "Place", exact: true }).click();
    await condition.waitFor({ state: "detached" });
  }
  await tool("Select");
  const commands = page.getByRole("dialog", { name: "Drawing commands" });
  const steps = async () => {
    await canvas.press("Control+Shift+k");
    const snapshot = JSON.parse(await commands.getByRole("textbox", { name: "Drawing snapshot" }).inputValue());
    await commands.getByRole("button", { name: "Close drawing commands" }).click();
    return snapshot.schemes[0].steps;
  };
  const original = await steps();
  assert.equal(original[0].products[0].length, 8);
  assert.deepEqual(original[0].products, original[1].reactants);
  const arrows = await geometry();
  const source = await saveChainFixture(page, tools, "unsplit-intermediate", "cdxml");

  await tool("Eraser");
  await page.mouse.move(...await point([421, 288]));
  await page.mouse.down();
  await countBonds(18);
  await canvas.press("Escape");
  await page.mouse.up();
  await countBonds(19);
  await tool("Eraser");
  await click(421, 288);
  await countBonds(18);
  await tool("Select");
  const separated = await steps();
  assert.deepEqual(separated[0].products.map(atoms => atoms.length).sort(), [2, 6]);
  assert.deepEqual(separated[0].products, separated[1].reactants);
  assert.deepEqual(separated.map(step => step.above), original.map(step => step.above));
  const detached = await geometry();

  const heat = canvas.getByText("Heat", { exact: true });
  const workup = canvas.getByText("Workup", { exact: true });
  const heatBefore = await heat.boundingBox();
  const workupBefore = await workup.boundingBox();
  await page.mouse.dblclick(...await point([394, 272.5]));
  await drag([394, 272.5], [385, 214]);
  const moved = await geometry();
  assert.notEqual(moved[0], detached[0]);
  assert.equal(moved[1], detached[1]);
  assert.notDeepEqual(await heat.boundingBox(), heatBefore);
  assert.deepEqual(await workup.boundingBox(), workupBefore);
  const movedHeat = await heat.boundingBox();
  await page.mouse.dblclick(...await point([475, 257]));
  await drag([475, 257], [514, 303]);
  const rearranged = await geometry();
  assert.equal(rearranged[0], moved[0]);
  assert.notEqual(rearranged[1], moved[1]);
  assert.deepEqual(await heat.boundingBox(), movedHeat);
  assert.notDeepEqual(await workup.boundingBox(), workupBefore);
  await canvas.press("Control+z");
  assert.deepEqual(await steps(), separated);
  assert.deepEqual(await geometry(), moved);
  await canvas.press("Control+z");
  assert.deepEqual(await steps(), separated);
  assert.deepEqual(await geometry(), detached);
  await canvas.press("Control+z");
  await countBonds(19);
  assert.deepEqual(await steps(), original);
  assert.deepEqual(await geometry(), arrows);
  await canvas.press("Control+Shift+z");
  await countBonds(18);
  await canvas.press("Control+Shift+z");
  await canvas.press("Control+Shift+z");
  assert.deepEqual(await steps(), separated);
  assert.deepEqual(await geometry(), rearranged);
  await click(1080, 500);
  await screenshot(page, "split-reaction-intermediate.png");

  const save = async (format, artifact = false) => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [file] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `split-intermediate.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && artifact) await file.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await file.path()) };
  };
  const identity = async () => (await save("smiles")).buffer.toString().trim();
  const reaction = "c1ccccc1>>CC.c1ccccc1\nCC.c1ccccc1>>C1CCCC1";
  assert.equal(await identity(), reaction);
  const files = [await save("cdxml", true), await save("cdx", true), {
    name: "split-intermediate-native.cdx", mimeType: "application/octet-stream",
    buffer: await readFile(new URL("../fixtures/native/split-intermediate.cdx", import.meta.url)),
  }];
  const open = async file => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
  };
  for (const file of files) {
    await open(file);
    await countBonds(18);
    assert.equal(await identity(), reaction);
    const reopened = await steps();
    assert.deepEqual(reopened[0].products.map(atoms => atoms.length).sort(), [2, 6]);
    assert.deepEqual(reopened[0].products, reopened[1].reactants);
  }
  const parse = file => new DOMParser().parseFromString(file.buffer.toString(), "application/xml");
  const participant = new Set(separated[0].products[0].map(String));
  const middle = new Set(original[0].products[0].map(String));
  const cutBond = Array.from(parse(source).getElementsByTagName("b")).find(bond => {
    const ends = ["B", "E"].map(key => bond.getAttribute(key));
    return ends.every(id => middle.has(id)) && ends.filter(id => participant.has(id)).length === 1;
  });
  assert.ok(cutBond);
  await open(source);
  await countBonds(19);
  await tool("Eraser");
  const cutLine = canvas.locator(`[data-bond="${cutBond.getAttribute("id")}"] line`);
  const cutPoint = await cutLine.evaluate(line => {
    const position = line.getPointAtLength(line.getTotalLength() / 2).matrixTransform(line.getScreenCTM());
    return [position.x, position.y];
  });
  await page.mouse.click(...cutPoint);
  await countBonds(18);
  await canvas.press("ControlOrMeta+z");
  await countBonds(19);
  await canvas.press("ControlOrMeta+Shift+z");
  await countBonds(18);
  const split = parse(await saveChainFixture(page, tools, "split-imported-intermediate", "cdxml"));
  assert.equal(split.getElementsByTagName("fragment").length, 4);
  const [first, second] = Array.from(split.getElementsByTagName("step"));
  const products = first.getAttribute("ReactionStepProducts").trim().split(/\s+/);
  assert.equal(new Set(products).size, 2);
  assert.equal(first.getAttribute("ReactionStepProducts"), second.getAttribute("ReactionStepReactants"));
  const binary = await saveChainFixture(page, tools, "split-imported-intermediate", "cdx");
  await tool("Select");
  await page.context().grantPermissions(["clipboard-read", "clipboard-write"]);
  await canvas.press("ControlOrMeta+a");
  const file = tools.getByText("File", { exact: true });
  await file.click();
  await tool("Copy vector artwork");
  await page.getByRole("status").getByText(/SVG (artwork|link) copied/).waitFor();
  const vector = await page.evaluate(() => navigator.clipboard.readText());
  assert.match(vector, /^data:image\/svg\+xml;base64,/);
  await open(binary);
  await countBonds(18);
  assert.equal(await identity(), reaction);

  await file.click();
  await tool("New drawing");
  await countBonds(0);
  await tool("Ring");
  await click(115, 150);
  await countBonds(6);
  await tool("Select");
  await canvas.press("Shift+m");
  const style = page.getByRole("dialog", { name: "Drawing style" });
  await style.getByLabel("Line width (pt)", { exact: true }).fill("1.5");
  await style.getByRole("button", { name: "Apply", exact: true }).click();
  await style.waitFor({ state: "detached" });
  await page.mouse.move(...await point([650, 250]));
  const png = [...await readFile(new URL("../fixtures/transfer/transparent-artwork.png", import.meta.url))];
  await canvas.evaluate((element, { vector, png }) => {
    const clipboardData = new DataTransfer();
    clipboardData.setData("text/plain", vector);
    clipboardData.items.add(new File([new Uint8Array(png)], "preview.png", { type: "image/png" }));
    element.dispatchEvent(new ClipboardEvent("paste", { clipboardData, bubbles: true, cancelable: true }));
  }, { vector, png });
  await countBonds(24);
  assert.equal(await canvas.locator("[data-raster-artwork]").count(), 0);
  await canvas.press("ControlOrMeta+z");
  await countBonds(6);
  await canvas.press("ControlOrMeta+Shift+z");
  await countBonds(24);
  const widths = async () => canvas.locator("[data-bond] line").evaluateAll(lines =>
    [...new Set(lines.map(line => Number(line.getAttribute("stroke-width"))))].sort((a, b) => a - b));
  const [sourceWidth, hostWidth] = await widths();
  near(sourceWidth, 0.907, 0.001);
  near(hostWidth, 1.5, 0.001);
  const pastedSteps = await steps();
  assert.deepEqual(pastedSteps[0].products.map(atoms => atoms.length).sort(), [2, 6]);
  assert.deepEqual(pastedSteps[0].products, pastedSteps[1].reactants);
  await heat.waitFor();
  await workup.waitFor();
  const savedCopy = parse(await saveChainFixture(page, tools, "pasted-split-route", "cdxml"));
  assert.equal(savedCopy.getElementsByTagName("fragment").length, 5);
  assert.equal(savedCopy.getElementsByTagName("step").length, 2);
  await open(await saveChainFixture(page, tools, "pasted-split-route", "cdx"));
  await countBonds(24);
  assert.deepEqual(await widths(), [sourceWidth, hostWidth]);
  assert.equal(await identity(), reaction + "\nC1CCCCC1");
});

test("edit an intermediate without drawing through its linked arrow", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  await tool("Benzene");
  for (const x of [180, 470, 760]) await click(x, 280);
  await countBonds(18);
  await tool("Arrow");
  await drag([180, 280], [470, 280]);
  await page.getByText("Reaction step linked", { exact: true }).waitFor();
  await drag([470, 280], [760, 280]);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  await shafts.nth(1).waitFor({ state: "attached" });
  await tool("Text");
  const atArrow = await shafts.first().evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  await page.mouse.click(...atArrow);
  const dialog = page.getByRole("dialog", { name: "Add reaction condition" });
  await dialog.getByRole("textbox", { name: "Reaction condition" }).fill("Heat");
  await dialog.getByRole("button", { name: "Place", exact: true }).click();
  const caption = canvas.getByText("Heat", { exact: true });
  await caption.waitFor();

  const geometry = () => shafts.evaluateAll(paths => paths.map(path => {
    const endpoints = [0, path.getTotalLength()].map(length => path.getPointAtLength(length));
    const head = path.nextElementSibling.getPointAtLength(0);
    return [...endpoints, head].flatMap(p => [p.x, p.y]);
  }));
  const conditionX = () => caption.evaluate(node => Number(node.closest("text").getAttribute("x")));
  const original = await geometry();
  const originalCondition = await conditionX();
  const edge = [434, 280], terminal = [398, 280];
  const extend = async () => {
    await page.mouse.move(...await point(edge));
    await page.mouse.down();
    await page.mouse.move(...await point(terminal), { steps: 5 });
    await countBonds(19);
  };
  await tool("Bond");
  await extend();
  const preview = await geometry();
  near(original[0][4] - preview[0][4], 14.3984, 0.1);
  near(preview[0][5], original[0][5], 0.01);
  preview[1].forEach((value, i) => near(value, original[1][i], 0.01));
  assert.ok(await conditionX() < originalCondition - 4);
  await canvas.press("Escape");
  await page.mouse.up();
  await countBonds(18);
  assert.deepEqual(await geometry(), original);
  near(await conditionX(), originalCondition);

  await extend();
  await page.mouse.up();
  assert.deepEqual(await geometry(), preview);
  await tool("Select");
  await page.mouse.move(...await point(terminal));
  await canvas.press("o");
  const oxygen = canvas.locator("text").filter({ hasText: /^(HO|OH)$/ });
  await oxygen.waitFor();
  const labelled = await geometry();
  assert.ok(labelled[0][4] < preview[0][4] - 2);
  near(labelled[0][5], original[0][5], 0.01);
  labelled[1].forEach((value, i) => near(value, original[1][i], 0.01));
  const label = await oxygen.boundingBox();
  const headX = await shafts.first().evaluate(path => {
    const head = path.nextElementSibling;
    return head.getPointAtLength(0).matrixTransform(head.getScreenCTM()).x;
  });
  assert.ok(label.x - headX > 12);
  await canvas.press("Control+z");
  await oxygen.waitFor({ state: "detached" });
  assert.deepEqual(await geometry(), preview);
  await canvas.press("Control+z");
  await countBonds(18);
  assert.deepEqual(await geometry(), original);
  await canvas.press("Control+Shift+z");
  await countBonds(19);
  await canvas.press("Control+Shift+z");
  await oxygen.waitFor();
  assert.deepEqual(await geometry(), labelled);
  await click(970, 470);
  await screenshot(page, "standalone-intermediate-edit.png");

  async function save(format, retain = false) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (retain && folder) await download.saveAs(resolve(folder, `standalone-intermediate-edit.${format}`));
    return readFile(await download.path());
  }
  const identity = ["c1ccccc1>>Oc1ccccc1", "Oc1ccccc1>>c1ccccc1"];
  assert.deepEqual((await save("smiles")).toString().trim().split(/\r?\n/), identity);
  const files = [];
  for (const format of ["cdxml", "cdx"]) files.push({
    name: `standalone-intermediate-edit.${format}`, mimeType: "application/octet-stream", buffer: await save(format, true),
  });
  for (const file of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(19);
    await oxygen.waitFor();
    assert.deepEqual((await save("smiles")).toString().trim().split(/\r?\n/), identity);
    const restored = await geometry();
    restored.forEach((coords, i) => {
      near(coords[4] - coords[0], labelled[i][4] - labelled[i][0], 0.02);
      near(coords[5] - coords[1], labelled[i][5] - labelled[i][1], 0.02);
    });
  }
  await tool("Select");
  await oxygen.click();
  await canvas.press("Delete");
  await countBonds(18);
  (await geometry()).forEach((coords, i) => {
    near(coords[4] - coords[0], original[i][4] - original[i][0], 0.02);
  });
});

test("fit a linked arrow as a molecule grows into a narrow gap", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  await tool("Benzene");
  await click(180, 280);
  await click(351, 280);
  await countBonds(12);
  await tool("Arrow");
  await drag([180, 280], [351, 280]);
  const shaft = canvas.locator('path[fill="none"][stroke-width]').first();
  await shaft.waitFor({ state: "attached" });
  const zoom = () => shaft.evaluate(path => path.getScreenCTM().a);
  const ends = () => shaft.evaluate(path => {
    const tip = path.nextElementSibling;
    return [path, tip].map(element => {
      const p = element.getPointAtLength(0).matrixTransform(element.getScreenCTM());
      return [p.x, p.y];
    });
  });
  const originalScale = await zoom();
  const original = await ends();
  const edge = [315, 280], terminal = [279, 280], crowded = [243, 280];
  await tool("Bond");
  await drag(edge, terminal);
  await countBonds(13);
  const extended = await ends();
  assert.ok(extended[0][0] < original[0][0]);
  assert.ok(extended[1][0] < original[1][0] - 22);

  await tool("Select");
  await page.mouse.move(...await point(terminal));
  await canvas.press("o");
  const label = canvas.locator("text").filter({ hasText: /^(HO|OH)$/ });
  await label.waitFor();
  const compact = await ends();
  near(compact[0][1], compact[1][1], 0.01);
  assert.ok(compact[0][0] - (await point([216, 280]))[0] > 4);
  assert.ok((await label.boundingBox()).x - compact[1][0] > 4);
  assert.ok(compact[1][0] - compact[0][0] < 36);
  assert.ok(await shaft.evaluate(path => path.getTotalLength()) > 3);

  await tool("Bond");
  await page.mouse.move(...await point(terminal));
  await page.mouse.down();
  await page.mouse.move(...await point(crowded), { steps: 5 });
  await countBonds(14);
  const warning = page.getByRole("status").getByText("Leave more space between the molecules for the linked arrow");
  await warning.waitFor();
  await page.mouse.up();
  await warning.waitFor();
  await canvas.press("Control+z");
  await countBonds(13);
  await label.waitFor();
  await warning.waitFor({ state: "detached" });
  assert.deepEqual(await ends(), compact);
  await tool("Select");
  await click(720, 385);
  await screenshot(page, "compact-reaction.png");

  await tools.getByText("File", { exact: true }).click();
  await tools.getByLabel("Export format").selectOption("cdx");
  const [download] = await Promise.all([
    page.waitForEvent("download"),
    tools.getByRole("button", { name: "Save CDX", exact: true }).click(),
  ]);
  const name = "compact-reaction.cdx";
  const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
  if (folder) await download.saveAs(resolve(folder, name));
  const buffer = await readFile(await download.path());
  await tools.getByText("File", { exact: true }).click();
  await tools.getByRole("button", { name: "New drawing", exact: true }).click();
  await countBonds(0);
  await tools.getByText("File", { exact: true }).click();
  await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
  await countBonds(13);
  await label.waitFor();
  const loaded = await ends();
  const loadedScale = await zoom();
  near((loaded[1][0] - loaded[0][0]) / loadedScale, (compact[1][0] - compact[0][0]) / originalScale, 0.02);
  assert.ok((await label.boundingBox()).x - loaded[1][0] > 4);
  await label.click();
  await canvas.press("Delete");
  await countBonds(12);
  const expanded = await ends();
  near((expanded[1][0] - expanded[0][0]) / loadedScale, (original[1][0] - original[0][0]) / originalScale, 0.02);
});

test("start and branch a linked route without overlapping the existing product", async t => {
  const { page, canvas, tools, tool, click, point, countBonds } = await drawing(t);
  const extension = page.getByRole("region", { name: "Extend reaction" });
  const newArt = canvas.locator("[data-reaction-placement]");
  const previewGeometry = () => newArt.locator("[data-bond] line").evaluateAll(lines =>
    lines.map(line => ["x1", "y1", "x2", "y2"].map(key => line[key].baseVal.value)));
  const previewEnds = () => newArt.locator('path[fill="none"][stroke-width]').getAttribute("d");
  const rightmost = lines => lines.flatMap(([x1, y1, x2, y2]) => [[x1, y1], [x2, y2]])
    .reduce((right, p) => p[0] > right[0] ? p : right);
  const screenPoint = p => canvas.locator("[data-canvas-layer]").evaluate((layer, [x, y]) => {
    const point = new DOMPoint(x, y).matrixTransform(layer.getScreenCTM());
    return [point.x, point.y];
  }, p);
  const pickRoot = async () => page.mouse.dblclick(...await point([274, 380]));
  const beginWithPointer = async () => {
    await page.getByRole("button", { name: "Extend reaction…", exact: true }).click();
    await extension.waitFor();
    await newArt.locator("[data-bond]").nth(5).waitFor();
  };
  const addSubstituent = async geometry => {
    await tool("Bond");
    await page.mouse.click(...await screenPoint(rightmost(geometry)));
    await tool("Select");
  };

  await tool("Benzene");
  await click(310, 380);
  await countBonds(6);
  const rootBonds = await lineGeometry(canvas);
  await tool("Select");
  await pickRoot();
  await canvas.press("Alt+r");
  await extension.waitFor();
  await newArt.locator("[data-bond]").nth(5).waitFor();
  const first = await previewGeometry();
  const primaryEnd = rightmost(first);
  assert.ok((await screenPoint(primaryEnd))[0] > (await point([310, 380]))[0] + 150);
  await canvas.press("Enter");
  await extension.waitFor({ state: "detached" });
  await countBonds(12);
  await addSubstituent(first);
  await countBonds(13);
  await page.mouse.move(...await screenPoint(rightmost(await lineGeometry(canvas))));
  await canvas.press("o");
  await canvas.locator("text").filter({ hasText: "O" }).waitFor();

  await pickRoot();
  await beginWithPointer();
  const branch = await previewGeometry();
  const shaft = await previewEnds();
  const ys = lines => lines.flatMap(([, y1, , y2]) => [y1, y2]);
  assert.ok(Math.max(...ys(branch)) + 4 < Math.min(...ys(first)));
  await page.setViewportSize({ width: 1340, height: 850 });
  await page.waitForFunction(() => document.querySelector("svg.canvas").getBoundingClientRect().width >= 1340);
  assert.deepEqual(await previewGeometry(), branch);
  assert.equal(await previewEnds(), shaft);
  await screenshot(page, "branch-preview.png");
  const existingProduct = [
    (Math.max(...first.flatMap(([x1, , x2]) => [x1, x2])) + Math.min(...first.flatMap(([x1, , x2]) => [x1, x2]))) / 2,
    (Math.max(...ys(first)) + Math.min(...ys(first))) / 2,
  ];
  await page.mouse.move(...await screenPoint(existingProduct));
  const blocked = canvas.locator('[data-reaction-placement="blocked"]');
  const place = extension.getByRole("button", { name: "Place step", exact: true });
  await blocked.waitFor();
  assert.equal(await place.isDisabled(), true, "the preview cannot place the new product over the existing one");
  await screenshot(page, "blocked-branch-preview.png");
  await page.mouse.click(...await screenPoint(existingProduct));
  await canvas.press("Enter");
  await blocked.waitFor();
  await page.keyboard.down("Alt");
  await blocked.waitFor({ state: "detached" });
  assert.equal(await place.isEnabled(), true);
  await page.keyboard.up("Alt");
  await blocked.waitFor();
  await canvas.press("Escape");
  await extension.waitFor({ state: "detached" });
  await countBonds(13);

  await beginWithPointer();
  assert.deepEqual(await previewGeometry(), branch);
  await extension.getByRole("button", { name: "Place step", exact: true }).click();
  await countBonds(19);
  await canvas.press("Control+z");
  await countBonds(13);
  await canvas.press("Control+Shift+z");
  await countBonds(19);
  await addSubstituent(branch);
  await countBonds(20);
  assert.deepEqual((await lineGeometry(canvas)).slice(0, rootBonds.length), rootBonds);
  await click(1000, 600);
  await screenshot(page, "branched-extension.png");

  const files = [];
  for (const format of ["cdxml", "cdx"]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `branched-extension.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    files.push({ name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) });
  }
  const xml = new DOMParser().parseFromString(files[0].buffer.toString("utf8"), "application/xml");
  const steps = Array.from(xml.getElementsByTagName("step"));
  assert.equal(steps.length, 2);
  assert.equal(steps[0].getAttribute("ReactionStepReactants"), steps[1].getAttribute("ReactionStepReactants"));
  assert.notEqual(steps[0].getAttribute("ReactionStepProducts"), steps[1].getAttribute("ReactionStepProducts"));
  for (const step of steps) assert.equal(step.getAttribute("ReactionStepAtomMap").trim().split(/\s+/).length, 12);

  for (const file of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(20);
    const shaft = await canvas.locator('path[fill="none"][stroke-width]').first().evaluate(path => {
      const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
      return [p.x, p.y];
    });
    await page.mouse.click(...shaft);
    await page.getByRole("button", { name: "Reaction steps…", exact: true }).click();
    const scheme = page.getByRole("region", { name: "Reaction scheme editor" });
    await scheme.waitFor();
    assert.equal(await scheme.getByLabel("Reaction step", { exact: true }).locator("option").count(), 2);
    await scheme.getByRole("button", { name: "Cancel", exact: true }).click();
  }
});

test("add a precursor to a linked route and reopen all its steps", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  await tool("Benzene");
  for (const x of [350, 680, 1010]) await click(x, 360);
  await tool("Bond");
  for (const x of [716, 1046]) await drag([x, 360], [x + 36, 360]);
  await drag([1082, 360], [1100, 329]);
  await tool("Oxygen (O)");
  for (const x of [752, 1082]) await click(x, 360);
  await countBonds(21);
  await canvas.locator("text").filter({ hasText: "O" }).nth(1).waitFor();
  const original = await lineGeometry(canvas);
  await tool("Arrow");
  for (const x of [350, 680]) await drag([x, 360], [x + 330, 360]);
  await tool("Select");
  const firstArrow = canvas.locator('path[fill="none"][stroke-width]').first();
  const midpoint = await firstArrow.evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  await page.mouse.click(...midpoint);

  const panel = page.getByRole("region", { name: "Extend reaction" });
  const precursorChoice = panel.getByRole("button", { name: "Precursor", exact: true });
  const preview = canvas.locator('[data-reaction-placement="ready"]');
  const begin = async () => {
    await page.getByRole("button", { name: "Extend reaction…", exact: true }).click();
    await precursorChoice.click();
    await panel.getByRole("button", { name: "Precursor", exact: true, pressed: true }).waitFor();
    await preview.waitFor();
  };
  await begin();
  const endpoints = pathPoints(await preview.locator('path[fill="none"][stroke-width]').getAttribute("d"));
  assert.ok(endpoints[1][0] > endpoints[0][0], "the new arrow points from the copy towards the old reactant");
  assert.ok(endpoints[1][0] < original[0][0], "the arrow and new molecule are upstream of the original drawing");
  const top = await preview.locator("[data-bond] line").evaluateAll(lines => {
    const ends = lines.flatMap(line => [1, 2].map(i => ({
      x: line[`x${i}`].baseVal.value, y: line[`y${i}`].baseVal.value,
    })));
    const p = ends.reduce((highest, candidate) => candidate.y < highest.y ? candidate : highest);
    return [p.x, p.y];
  });
  assert.equal(await preview.getByText("OH", { exact: true }).count(), 0);
  assert.ok((await panel.boundingBox()).height <= 48);
  await screenshot(page, "precursor-preview.png");
  await page.setViewportSize({ width: 360, height: 650 });
  assert.ok((await panel.boundingBox()).height <= 48, "the placement controls fit on one row at 360 px");
  await page.setViewportSize({ width: 1280, height: 850 });
  await canvas.press("Escape");
  await panel.waitFor({ state: "detached" });
  await countBonds(21);

  await begin();
  await panel.getByRole("button", { name: "Place step", exact: true }).click();
  await countBonds(27);
  await canvas.press("Control+z");
  await countBonds(21);
  await canvas.press("Control+Shift+z");
  await countBonds(27);
  assert.deepEqual((await lineGeometry(canvas)).slice(0, original.length), original);
  const [x, y] = await canvas.locator("[data-canvas-layer]").evaluate((layer, [x, y]) => {
    const p = new DOMPoint(x, y).matrixTransform(layer.getScreenCTM());
    return [p.x, p.y];
  }, top);
  await tool("Bond");
  await page.mouse.click(x, y);
  await countBonds(28);
  await page.mouse.move(...await lineEnd(canvas, (await lineGeometry(canvas)).length - 1, 2));
  await canvas.press("Shift+c");
  await canvas.getByText("Cl", { exact: true }).waitFor();
  await tool("Select");
  await click(1250, 580);
  await screenshot(page, "precursor-route.png");

  const save = async (format, artifact = false) => {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder && artifact) await download.saveAs(resolve(folder, `precursor-route.${format}`));
    return readFile(await download.path());
  };
  const checkSteps = buffer => {
    const xml = new DOMParser().parseFromString(buffer.toString(), "application/xml");
    const entries = Array.from(xml.getElementsByTagName("step")).filter(step => step.parentNode.nodeName === "scheme");
    const [incoming, first, second, extra] = entries;
    assert.ok(incoming && first && second && !extra);
    assert.equal(incoming.getAttribute("ReactionStepProducts"), first.getAttribute("ReactionStepReactants"));
    assert.equal(first.getAttribute("ReactionStepProducts"), second.getAttribute("ReactionStepReactants"));
    const precursor = Array.from(xml.getElementsByTagName("fragment"))
      .find(fragment => fragment.getAttribute("id") === incoming.getAttribute("ReactionStepReactants"));
    assert.ok(precursor, "the incoming step links its own fragment");
    const atoms = Array.from(precursor.getElementsByTagName("n"));
    assert.equal(atoms.filter(n => n.getAttribute("Element") === "17").length, 1);
    const reactants = new Set(atoms.map(atom => atom.getAttribute("id")));
    const pairs = incoming.getAttribute("ReactionStepAtomMap").trim().split(/\s+/);
    assert.equal(pairs.length, 12);
    assert.ok(pairs.every((id, index) => reactants.has(id) === (index % 2 === 0)));
  };
  const xml = await save("cdxml", true);
  checkSteps(xml);
  const smiles = (await save("smiles")).toString().trim().split(/\r?\n/);
  assert.equal(smiles.length, 3);
  assert.match(smiles[0], /^Cl.*>>/);
  assert.deepEqual(smiles.slice(1), ["c1ccccc1>>Oc1ccccc1", "Oc1ccccc1>>COc1ccccc1"]);
  const native = await readFile(resolve(import.meta.dirname, "../fixtures/native/precursor-route.cdx"));
  const files = [["precursor-route.cdxml", xml], ["precursor-route.cdx", await save("cdx", true)],
    ["precursor-native-resave.cdx", native]];
  for (const [name, buffer] of files) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name, mimeType: "application/octet-stream", buffer });
    await countBonds(28);
    checkSteps(await save("cdxml"));
    assert.deepEqual((await save("smiles")).toString().trim().split(/\r?\n/), smiles);
  }
});

test("draw, arrange, and reopen a mapped three-step cycle", async t => {
  const { page, canvas, tools, tool, click, drag, countBonds } = await drawing(t);
  const rings = [[475, 180], [702, 349], [322, 422]];
  await tool("Ring");
  for (const [x, y] of rings) await click(x, y);
  await countBonds(18);
  await tool("Double bond");
  await drag([511, 180], [547, 180]);
  await click(322, 391);
  await tool("Bond");
  await drag([738, 349], [774, 349]);
  await tool("Oxygen (O)");
  await click(547, 180);
  await click(774, 349);
  await countBonds(20);

  await tool("Arrow");
  for (const [i, start] of rings.entries()) await drag(start, rings[(i + 1) % rings.length]);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const midpoint = i => shafts.nth(i).evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  const geometry = () => shafts.evaluateAll(paths => paths.map(path => path.getAttribute("d")));
  const captions = ["Reduction", "Dehydration", "Selective oxidation"];
  const condition = page.getByRole("dialog", { name: "Add reaction condition" });
  for (const [i, caption] of captions.entries()) {
    await page.mouse.move(...await midpoint(i));
    await canvas.press("t");
    const field = condition.getByRole("textbox", { name: "Reaction condition" });
    await field.fill(caption);
    if (i === 2) {
      await textSettings(condition);
      await condition.getByLabel("Condition position").selectOption("below");
    }
    await condition.getByRole("button", { name: "Place", exact: true }).click();
    await condition.waitFor({ state: "detached" });
  }
  await tool("Select");
  await page.mouse.click(...await midpoint(0));

  const open = page.getByRole("button", { name: "Reaction steps…", exact: true });
  const scheme = page.getByRole("region", { name: "Reaction scheme editor" });
  const arrange = scheme.getByRole("button", { name: "Arrange reaction", exact: true });
  const steps = scheme.getByLabel("Reaction step", { exact: true });
  const oxygen = canvas.locator("text").filter({ hasText: /^O$/ });
  const alcohol = canvas.locator("text").filter({ hasText: /^(OH|HO)$/ });
  const labelCentre = async locator => {
    const { x, y, width, height } = await locator.boundingBox();
    return [x + width / 2, y + height / 2];
  };
  await open.click();
  await scheme.waitFor();
  assert.equal(await steps.locator("option").count(), 3);
  await steps.selectOption("0");
  await scheme.getByLabel("Pick reaction role").selectOption("atom-map");
  await page.mouse.click(...await labelCentre(oxygen));
  await page.mouse.click(...await labelCentre(alcohol));
  await scheme.getByRole("button", { name: "Apply scheme", exact: true }).click();
  await scheme.waitFor({ state: "detached" });
  const before = await geometry();
  const originalBonds = await lineGeometry(canvas);

  await open.click();
  await arrange.click();
  await scheme.getByRole("button", { name: "Arrange reaction", exact: true, pressed: true }).waitFor();
  assert.notDeepEqual(await geometry(), before);
  await screenshot(page, "cyclic-reaction-preview.png");
  await scheme.getByRole("button", { name: "Cancel", exact: true }).click();
  await scheme.waitFor({ state: "detached" });
  assert.deepEqual(await geometry(), before);
  assert.deepEqual(await lineGeometry(canvas), originalBonds);

  if (!(await open.isVisible())) await page.mouse.click(...await midpoint(0));
  await open.click();
  await arrange.click();
  await scheme.getByRole("button", { name: "Apply scheme", exact: true }).click();
  await scheme.waitFor({ state: "detached" });
  const arranged = await geometry();
  const arrangedBonds = await lineGeometry(canvas);
  assert.notDeepEqual(arranged, before);
  await canvas.press("Control+z");
  await page.waitForFunction(expected => Array.from(document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]'),
    path => path.getAttribute("d")).every((path, i) => path === expected[i]), before);
  assert.deepEqual(await lineGeometry(canvas), originalBonds);
  await canvas.press("Control+Shift+z");
  await page.waitForFunction(expected => Array.from(document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]'),
    path => path.getAttribute("d")).every((path, i) => path === expected[i]), arranged);
  assert.deepEqual(await lineGeometry(canvas), arrangedBonds);
  await click(1020, 500);
  await screenshot(page, "cyclic-reaction-arranged.png");

  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `cyclic-reaction.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  function checkCycle(buffer) {
    const xml = new DOMParser().parseFromString(buffer.toString(), "application/xml");
    const steps = Array.from(xml.getElementsByTagName("step"));
    const captionsById = new Map(Array.from(xml.getElementsByTagName("t"), text => [text.getAttribute("id"), text.textContent]));
    assert.equal(steps.length, 3);
    assert.equal(new Set(steps.map(step => step.getAttribute("ReactionStepReactants"))).size, 3);
    for (const [i, step] of steps.entries()) {
      const captionRole = i === 2 ? "Below" : "Above";
      assert.equal(step.getAttribute("ReactionStepProducts"), steps[(i + 1) % steps.length].getAttribute("ReactionStepReactants"));
      assert.equal(captionsById.get(step.getAttribute(`ReactionStepObjects${captionRole}Arrow`)), captions[i]);
    }
    assert.equal(steps[0].getAttribute("ReactionStepAtomMapManual").trim().split(/\s+/).length, 2);
  }
  const xml = await save("cdxml");
  const binary = await save("cdx");
  checkCycle(xml.buffer);
  const expected = ["C1CCC(=[O:1])CC1>>C1CCC([OH:1])CC1", "OC1CCCCC1>>C1=CCCCC1", "C1=CCCCC1>>O=C1CCCCC1"];
  assert.deepEqual((await save("smiles")).buffer.toString().trim().split(/\r?\n/), expected);
  for (const file of [xml, binary]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(20);
    checkCycle((await save("cdxml")).buffer);
  }
});

test("arrange a hand-drawn cycle with an incoming step and a branch", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  const sites = [[450, 170], [697, 340], [305, 400], [264, 618], [125, 125]];
  await tool("Ring");
  for (const [x, y] of sites) await click(x, y);
  await countBonds(30);
  await tool("Double bond");
  await drag([486, 170], [522, 170]);
  await click(305, 369);
  await tool("Bond");
  await drag([733, 340], [769, 340]);
  await drag([300, 618], [336, 618]);
  await tool("Oxygen (O)");
  await click(522, 170);
  await click(769, 340);
  await page.mouse.move(...await point([336, 618]));
  await canvas.press("b");
  await canvas.getByText("Br", { exact: true }).waitFor();
  await countBonds(33);

  await tool("Arrow");
  for (const [a, b] of [[0, 1], [1, 2], [2, 0], [2, 3], [4, 0]]) await drag(sites[a], sites[b]);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const midpoint = i => shafts.nth(i).evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  const geometry = () => shafts.evaluateAll(paths => paths.map(path => path.getAttribute("d")));
  const condition = page.getByRole("dialog", { name: "Add reaction condition" });
  for (const [i, text] of [[0, "Ring reduction"], [3, "Side product"], [4, "Starting material"]]) {
    await page.mouse.move(...await midpoint(i));
    await canvas.press("t");
    await condition.getByRole("textbox", { name: "Reaction condition" }).fill(text);
    if (i === 3) {
      await textSettings(condition);
      await condition.getByLabel("Condition position").selectOption("below");
    }
    await condition.getByRole("button", { name: "Place", exact: true }).click();
    await condition.waitFor({ state: "detached" });
  }

  const open = page.getByRole("button", { name: "Reaction steps…", exact: true });
  const panel = page.getByRole("region", { name: "Reaction scheme editor" });
  const step = panel.getByLabel("Reaction step", { exact: true });
  const apply = panel.getByRole("button", { name: "Apply scheme", exact: true });
  await tool("Select");
  await page.mouse.click(...await midpoint(0));
  await open.click();
  await step.waitFor();
  assert.equal(await step.locator("option").count(), 5);
  await step.selectOption("4");
  await panel.getByLabel("Pick reaction role").selectOption("atom-map");
  await click(323, 369);
  await click(300, 618);
  await apply.click();
  await panel.waitFor({ state: "detached" });

  const before = await geometry();
  await open.click();
  await panel.getByRole("button", { name: "Arrange reaction", exact: true }).click();
  await panel.getByRole("button", { name: "Arrange reaction", exact: true, pressed: true }).waitFor();
  await canvas.press("f");
  const preview = await geometry();
  assert.notDeepEqual(preview, before);
  await screenshot(page, "branched-cycle-preview.png");
  await apply.click();
  await panel.waitFor({ state: "detached" });
  assert.deepEqual(await geometry(), preview);
  const expectGeometry = async expected => page.waitForFunction(expected => {
    const paths = Array.from(document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]'), path => path.getAttribute("d"));
    return paths.length === expected.length && paths.every((path, i) => path === expected[i]);
  }, expected);
  await canvas.press("Control+z");
  await expectGeometry(before);
  await canvas.press("Control+Shift+z");
  await expectGeometry(preview);
  await canvas.press("Escape");
  await screenshot(page, "branched-cycle.png");

  async function save(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const name = `branched-cycle.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  function checkSteps(buffer) {
    const xml = new DOMParser().parseFromString(buffer.toString("utf8"), "application/xml");
    const steps = Array.from(xml.getElementsByTagName("step"));
    const reactants = steps.map(step => step.getAttribute("ReactionStepReactants"));
    const products = steps.map(step => step.getAttribute("ReactionStepProducts"));
    assert.equal(steps.length, 5);
    assert.equal(new Set([...reactants, ...products]).size, 5);
    assert.deepEqual(products.slice(0, 4), [reactants[1], reactants[2], reactants[3], reactants[1]]);
    assert.equal(reactants[4], reactants[3]);
    assert.equal(steps[4].getAttribute("ReactionStepAtomMapManual").trim().split(/\s+/).length, 2);
    const captions = new Map(Array.from(xml.getElementsByTagName("t"), text => [text.getAttribute("id"), text.textContent]));
    for (const [i, side, label] of [[0, "Above", "Starting material"], [1, "Above", "Ring reduction"], [4, "Below", "Side product"]]) {
      assert.equal(captions.get(steps[i].getAttribute(`ReactionStepObjects${side}Arrow`)), label);
    }
  }
  const xml = await save("cdxml");
  const binary = await save("cdx");
  checkSteps(xml.buffer);
  const identities = (await save("smiles")).buffer.toString("utf8").trim().split(/\r?\n/);
  assert.equal(identities.length, 5);
  assert.deepEqual(identities.slice(0, 4), ["C1CCCCC1>>O=C1CCCCC1", "O=C1CCCCC1>>OC1CCCCC1",
    "OC1CCCCC1>>C1=CCCCC1", "C1=CCCCC1>>O=C1CCCCC1"]);
  assert.match(identities[4], /\[CH:1\].*>>.*\[CH:1\]/);
  for (const file of [xml, binary]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles(file);
    await countBonds(33);
    checkSteps((await save("cdxml")).buffer);
    assert.deepEqual((await save("smiles")).buffer.toString("utf8").trim().split(/\r?\n/), identities);
  }
});

test("draw and export a reductive amination with a co-reactant", async t => {
  const { page, canvas, tools, tool, click, point, drag, countBonds } = await drawing(t);
  await tool("Benzene");
  for (const x of [120, 525, 905]) await click(x, 270);
  await countBonds(18);
  await tool("Bond");
  for (const x of [156, 561, 941]) await drag([x, 270], [x + 36, 270]);
  await drag([258, 270], [294, 270]);
  await drag([977, 270], [995, 239]);
  await drag([995, 239], [1031, 239]);
  await tool("Double bond");
  for (const x of [192, 597]) await drag([x, 270], [x + 18, 239]);
  await tool("Bond");
  await drag([615, 239], [651, 239]);
  await countBonds(27);
  await tool("Oxygen (O)");
  await click(210, 239);
  await tool("Nitrogen (N)");
  for (const [x, y] of [[294, 270], [615, 239], [995, 239]]) await click(x, y);

  await tool("Arrow");
  const plus = page.getByRole("button", { name: "Plus sign", exact: true });
  const preview = canvas.locator("[data-plus-preview]");
  for (const place of [false, true]) {
    await plus.click();
    await page.mouse.move(...await point([230, 270]));
    await preview.waitFor();
    if (place) await click(230, 270);
    else await canvas.press("Escape");
    await preview.waitFor({ state: "detached" });
    assert.equal(await plus.getAttribute("aria-pressed"), "false");
  }
  // Leave these arrows free so the walkthrough exercises the later role suggestion.
  await page.keyboard.down("Alt");
  await drag([330, 270], [437, 270]);
  await drag([708, 270], [817, 270]);
  await page.keyboard.up("Alt");
  await tool("Text");
  const caption = page.getByRole("dialog", { name: "Place caption" });
  for (const [x, label] of [[357, "−H₂O"], [731, "H₂ / Pd"]]) {
    await click(x, 241);
    await caption.getByRole("textbox", { name: "Caption" }).fill(label);
    await textSettings(caption);
    await caption.getByLabel("Caption size in points").fill("9");
    await caption.getByRole("button", { name: "Place", exact: true }).click();
    await caption.waitFor({ state: "detached" });
  }

  await tool("Select");
  await drag([62, 155], [1080, 324]);
  await page.getByRole("button", { name: "Reaction steps…", exact: true }).click();
  const scheme = page.getByRole("region", { name: "Reaction scheme editor" });
  await scheme.getByText("Review suggested roles", { exact: false }).waitFor();
  await scheme.getByRole("button", { name: "Arrange reaction", exact: true }).click();
  await scheme.getByRole("button", { name: "Arrange reaction", exact: true, pressed: true }).waitFor();
  await scheme.getByRole("button", { name: "Apply scheme" }).click();
  await page.getByText("Reaction scheme saved", { exact: true }).waitFor();
  await click(1130, 440);
  await canvas.locator("[data-transform-frame]").waitFor({ state: "detached" });
  await screenshot(page, "reductive-amination.png");

  async function exportDrawing(format) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([
      page.waitForEvent("download", { timeout: 10000 }),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click(),
    ]);
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, `reductive-amination.${format}`));
    return readFile(await download.path());
  }
  const file = await exportDrawing("cdxml");
  await page.getByRole("status").getByText("retain their reaction-step links for reopening in Molsketch", { exact: false }).waitFor();
  const xml = new DOMParser().parseFromString(file.toString(), "application/xml");
  const [first, second, ...extra] = Array.from(xml.getElementsByTagName("step"));
  assert.equal(extra.length, 0);
  assert.equal(first.getAttribute("ReactionStepReactants").trim().split(/\s+/).length, 2);
  assert.equal(first.getAttribute("ReactionStepProducts"), second.getAttribute("ReactionStepReactants"));
  const separators = Array.from(xml.getElementsByTagName("t")).filter(caption => caption.textContent.trim() === "+");
  assert.equal(separators.length, 1);
  assert.equal(separators[0].getAttribute("InterpretChemically"), "no");
  assert.equal(first.getAttribute("ReactionStepPlusses"), separators[0].getAttribute("id"));
  assert.equal(second.getAttribute("ReactionStepPlusses"), null);
  const expected = ["CN.O=Cc1ccccc1>>C/N=C/c1ccccc1", "C/N=C/c1ccccc1>>CNCc1ccccc1"];
  assert.deepEqual((await exportDrawing("smiles")).toString().trim().split(/\r?\n/), expected);
  const binary = await exportDrawing("cdx");
  const status = page.getByRole("status");
  await status.getByText("uses an en dash for Unicode minus signs", { exact: false }).waitFor();
  assert.ok(!(await status.innerText()).includes("can truncate Unicode captions"));
  for (const [format, buffer] of [["cdxml", file], ["cdx", binary]]) {
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name: `reductive-amination.${format}`, mimeType: "application/octet-stream", buffer });
    await countBonds(27);
    if (format === "cdx") {
      const caption = canvas.locator("text").filter({ hasText: "–H2O" });
      await caption.waitFor();
      const runs = await caption.locator("tspan").evaluateAll(spans => spans.map(span =>
        [span.textContent, Number(span.getAttribute("y")), Number(span.getAttribute("font-size"))]));
      assert.deepEqual(runs.map(([text]) => text), ["–H", "2", "O"]);
      assert.equal(runs[0][1], runs[2][1]);
      assert.ok(runs[1][1] > runs[0][1] && runs[1][2] < runs[0][2]);
      await canvas.locator("text").filter({ hasText: "H2 / Pd" }).waitFor();
    } else {
      await canvas.getByText("−H₂O", { exact: true }).waitFor();
      await canvas.getByText("H₂ / Pd", { exact: true }).waitFor();
    }
    assert.deepEqual((await exportDrawing("smiles")).toString().trim().split(/\r?\n/), expected);
  }
});

test("edit restored plus-sign roles after ChemDraw re-saves either format", async t => {
  const { page, canvas, tools, countBonds } = await drawing(t);
  const scheme = page.getByRole("region", { name: "Reaction scheme editor" });
  const plus = canvas.getByText("+", { exact: true });
  const role = canvas.locator('[data-reaction-role="pluses"]');
  const openFirstStep = async () => {
    const shaft = await canvas.locator('path[fill="none"][stroke-width]').first().evaluate(path => {
      const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
      return [p.x, p.y];
    });
    await page.mouse.click(...shaft);
    await page.getByRole("button", { name: "Reaction steps…", exact: true }).click();
  };
  for (const [format, filename] of [["cdxml", "reaction-route.cdxml"], ["cdx", "styled-reaction-captions.cdx"]]) {
    const buffer = await readFile(new URL(`../fixtures/native/${filename}`, import.meta.url));
    await tools.getByText("File", { exact: true }).click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await tools.getByText("File", { exact: true }).click();
    await tools.locator("input[type=file]").setInputFiles({ name: filename,
      mimeType: "application/octet-stream", buffer });
    await countBonds(27);
    await plus.waitFor();
    const captions = format === "cdx" ? ["–H2O", "H2 / Pd"] : ["−H₂O", "H₂ / Pd"];
    for (const caption of captions) await canvas.locator("text").filter({ hasText: caption }).waitFor();
    await openFirstStep();
    const step = scheme.getByLabel("Reaction step", { exact: true });
    await role.waitFor();
    assert.equal(await step.locator("option").count(), 2);
    await step.selectOption("1");
    await role.waitFor({ state: "detached" });
    await step.selectOption("0");
    await role.waitFor();
    await scheme.getByLabel("Pick reaction role", { exact: true }).selectOption("pluses");
    await plus.click();
    await role.waitFor({ state: "detached" });
    await scheme.getByRole("button", { name: "Apply scheme" }).click();
    await page.getByText("Reaction scheme saved", { exact: true }).waitFor();
    await canvas.press("Control+z");
    await page.getByRole("button", { name: "Reaction steps…", exact: true }).waitFor({ state: "detached" });
    await openFirstStep();
    await role.waitFor();
    await scheme.getByRole("button", { name: "Cancel", exact: true }).click();
  }
});

test("edit atom lists from their visible labels and reopen the query exports", async t => {
  const { page, canvas, tools, tool, countBonds } = await drawing(t);
  const file = tools.getByText("File", { exact: true });
  const source = await readFile(new URL("../fixtures/transfer/atom-lists.mol", import.meta.url));
  const label = text => canvas.getByText(text, { exact: true });
  const formula = page.getByRole("textbox", { name: "Atom or label", exact: true });
  async function open(drawingFile) {
    await file.click();
    await tools.locator('input[type="file"]').setInputFiles(drawingFile);
    await countBonds(8);
  }

  await open({ name: "atom-lists.mol", mimeType: "chemical/x-mdl-molfile", buffer: source });
  await label("NOT [N,O]").waitFor();
  await label("[F,Cl,Br]").click({ button: "right" });
  await page.getByRole("menuitem", { name: "Edit atom list…", exact: true }).click();
  assert.equal(await formula.inputValue(), "[F,Cl,Br]");
  await formula.fill("NOT [F,Cl,Br]");
  await label("NOT [F,Cl,Br]").waitFor();
  await formula.press("Escape");
  await label("[F,Cl,Br]").waitFor();
  await label("[F,Cl,Br]").hover();
  await canvas.press("t");
  await formula.fill("[F,Cl,Q]");
  await page.getByRole("alert").getByText("Enter elements as", { exact: false }).waitFor();
  await formula.fill("NOT [F,Cl,Br]");
  await formula.press("Enter");
  await formula.waitFor({ state: "detached" });
  await label("NOT [F,Cl,Br]").waitFor();
  await canvas.press("Control+z");
  await label("[F,Cl,Br]").waitFor();
  await canvas.press("Control+Shift+z");
  await label("NOT [F,Cl,Br]").waitFor();

  await tool("Text");
  await label("NOT [N,O]").click();
  assert.equal(await formula.inputValue(), "NOT [N,O]");
  await formula.fill("[N,O,S]");
  await formula.press("Enter");
  await formula.waitFor({ state: "detached" });
  await label("[N,O,S]").waitFor();
  await tool("Select");
  await canvas.press("Control+Shift+c");
  await page.getByText("Use MOL, SDF, CDX or CDXML to export query atom lists", { exact: false }).waitFor();
  await screenshot(page, "atom-lists-browser.png");

  const files = [];
  for (const format of ["mol", "sdf", "cdx", "cdxml", "svg"]) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `atom-lists-edited.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    files.push({ name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) });
  }
  assert.match(files[0].buffer.toString("utf8"), /M  ALS\s+7\s+3 T F\s+Cl\s+Br/);
  assert.match(files[3].buffer.toString("utf8"), /ElementList="NOT 9 17 35"/);
  for (const drawingFile of files) {
    await file.click();
    await tools.getByRole("button", { name: "New drawing", exact: true }).click();
    await countBonds(0);
    await open(drawingFile);
    await label("[N,O,S]").waitFor();
    await label("NOT [F,Cl,Br]").waitFor();
  }

  await label("NOT [F,Cl,Br]").hover();
  await canvas.press("t");
  await formula.fill("I");
  await formula.press("Enter");
  await label("I").waitFor();
  await label("NOT [F,Cl,Br]").waitFor({ state: "detached" });
});

async function stampReferenceBranches(t, example) {
  const { page, tools, canvas, tool, click, drag, point, countBonds } = await drawing(t);
  const hydrazide = example === "tricarbohydrazide";
  const branchBonds = hydrazide ? 3 : 2;
  const firstCount = 6 + branchBonds, secondCount = firstCount + branchBonds, fullCount = secondCount + branchBonds;
  const status = page.getByRole("status");
  const centre = [480, 310], r = 36;
  const vertex = degrees => centre.map((v, axis) => v + r * [Math.cos, Math.sin][axis](degrees * Math.PI / 180));
  const [ne, south, nw] = [-30, 90, 210].map(vertex);
  const stem = ne.map((v, axis) => v + ne[axis] - centre[axis]);
  const oxygen = [stem[0] + r * Math.cos(Math.PI / 6), stem[1] + r / 2];
  const sourceBond = ne.map((v, axis) => (v + stem[axis]) / 2);
  const highlight = canvas.locator("[data-branch-copy-preview]");
  const label = canvas.getByText("O", { exact: true });
  await tool("Benzene");
  await drag(centre, vertex(30));
  await countBonds(6);
  await tool("Bond");
  await drag(ne, stem);
  await tool("Double bond");
  await drag(stem, oxygen);
  await tool("Oxygen (O)");
  await click(...oxygen);
  await label.waitFor();
  if (hydrazide) {
    const tip = [stem[0], stem[1] - r];
    await tool("Bond");
    await drag(stem, tip);
    await tool("Text");
    await click(...tip);
    const formula = page.getByRole("textbox", { name: "Atom or label", exact: true });
    await formula.fill("NHNH₂");
    await formula.press("Enter");
    await formula.waitFor({ state: "detached" });
  }
  await countBonds(firstCount);
  const original = await lineGeometry(canvas);

  async function copyBranch() {
    await canvas.click({ position: { x: sourceBond[0], y: sourceBond[1] }, button: "right" });
    await page.getByRole("menuitem", { name: "Copy branch to atom…" }).click();
    await page.getByRole("button", { name: "Done copying" }).waitFor();
  }
  async function hoverAt(site) {
    await page.mouse.move(...await point(site));
  }

  await copyBranch();
  await hoverAt(ne);
  await status.getByText("This atom has no room for a copied branch").waitFor();
  assert.equal(await highlight.count(), 0);
  await hoverAt(south);
  await highlight.waitFor();
  await countBonds(secondCount);
  await screenshot(page, `copied-${example}-preview.png`);
  await canvas.press("Escape");
  await countBonds(firstCount);
  assert.deepEqual(await lineGeometry(canvas), original);

  await copyBranch();
  await click(...south);
  await status.getByText("Branch copied", { exact: false }).waitFor();
  await countBonds(secondCount);
  await hoverAt(nw);
  await highlight.waitFor();
  await click(...nw);
  await page.getByRole("button", { name: "Done copying" }).click();
  await countBonds(fullCount);
  await label.nth(2).waitFor();
  await canvas.press("Control+z");
  await countBonds(secondCount);
  await canvas.press("Control+z");
  await countBonds(firstCount);
  assert.deepEqual(await lineGeometry(canvas), original);
  await canvas.press("Control+Shift+z");
  await countBonds(secondCount);
  await canvas.press("Control+Shift+z");
  await countBonds(fullCount);
  await click(850, 410);
  await screenshot(page, `copied-${example}-reference.png`);

  const file = tools.getByText("File", {exact: true});
  async function save(format) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button", { name: `Save ${format.toUpperCase()}`, exact: true }).click()]);
    const name = `copied-${example}-reference.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, buffer: await readFile(await download.path()), mimeType: "application/octet-stream" };
  }
  const expected = hydrazide ? "NNC(=O)c1cc(C(=O)NN)cc(C(=O)NN)c1" : "O=Cc1cc(C=O)cc(C=O)c1";
  const identity = async () => assert.equal((await save("smiles")).buffer.toString().trim(), expected);
  await identity();
  const xml = await save("cdxml");
  const binary = await save("cdx");
  for (const drawingFile of [xml, binary]) {
    await file.click();
    await tools.getByRole("button", {name: "New drawing", exact: true}).click();
    await countBonds(0);
    await file.click();
    await tools.locator('input[type="file"]').setInputFiles(drawingFile);
    await countBonds(fullCount);
    await identity();
  }
  const parsed = new DOMParser().parseFromString(xml.buffer.toString(), "application/xml");
  const fragment = parsed.getElementsByTagName("fragment")[0];
  const items = Array.from(fragment.childNodes);
  const coordinates = new Map(items.filter(n => n.nodeName === "n").map(n => [
    n.getAttribute("id"), n.getAttribute("p").split(" ").map(Number),
  ]));
  for (const b of items.filter(item => item.nodeName === "b")) {
    const [p,q] = ["B","E"].map(key => coordinates.get(b.getAttribute(key)));
    near(Math.hypot(p[0]-q[0],p[1]-q[1]), 14.3984375, 0.005);
  }
}

for (const example of ["triformyl", "tricarbohydrazide"]) {
  test(`stamp the reference ${example} branches from a blank canvas`, t => stampReferenceBranches(t, example));
}

test("move a formyl branch to another site on a hand-drawn benzene", async t => {
  const { page, tools, canvas, tool, click, drag, point, countBonds } = await drawing(t);
  const centre = [480, 310], radius = 36;
  const vertex = degrees => {
    const angle = degrees * Math.PI / 180;
    return [centre[0] + radius * Math.cos(angle), centre[1] + radius * Math.sin(angle)];
  };
  const [source, target, methyl] = [-30, 30, 210].map(vertex);
  const outer = ([x, y]) => [2 * x - centre[0], 2 * y - centre[1]];
  const root = outer(source);
  const oxygen = [root[0] + radius * Math.cos(Math.PI / 6), root[1] + radius / 2];
  const attachment = source.map((coordinate, axis) => (coordinate + root[axis]) / 2);
  await tool("Benzene");
  await drag(centre, target);
  await countBonds(6);
  await tool("Bond");
  await drag(methyl, outer(methyl));
  await drag(source, root);
  await tool("Double bond");
  await drag(root, oxygen);
  await tool("Oxygen (O)");
  await click(...oxygen);
  await canvas.getByText("O", { exact: true }).waitFor();
  await countBonds(9);
  await tool("Select");
  const before = await lineGeometry(canvas);
  const bondIds = () => canvas.locator("[data-bond]").evaluateAll(elements => elements.map(el => el.dataset.bond));
  const ids = await bondIds();
  const preview = canvas.locator("[data-branch-move-preview]");
  const status = page.getByRole("status");
  async function startMove() {
    await canvas.click({ position: { x: attachment[0], y: attachment[1] }, button: "right" });
    await page.getByRole("menuitem", { name: "Move branch to atom…", exact: true }).click();
    await page.getByRole("button", { name: "Cancel move", exact: true }).waitFor();
  }
  await startMove();
  await page.mouse.move(...await point(root));
  await status.getByText("Choose another atom on the stationary part of this molecule").waitFor();
  assert.equal(await preview.count(), 0);
  await page.mouse.move(...await point(target));
  await preview.waitFor();
  const after = await lineGeometry(canvas);
  assert.notDeepEqual(after, before);
  assert.deepEqual(await bondIds(), ids);
  await screenshot(page, "move-formyl-branch-preview.png");
  await page.mouse.down();
  await page.mouse.move(...await point(centre));
  await status.getByText("The branch would overlap nearby artwork", { exact: false }).waitFor();
  await page.mouse.move(...await point(outer(target)));
  await preview.waitFor();
  await canvas.press("Escape");
  await page.mouse.up();
  await preview.waitFor({ state: "detached" });
  assert.deepEqual(await lineGeometry(canvas), before);

  await startMove();
  await click(...target);
  await status.getByText("Branch moved", { exact: true }).waitFor();
  assert.deepEqual(await lineGeometry(canvas), after);
  assert.deepEqual(await bondIds(), ids);
  await canvas.press("ControlOrMeta+z");
  await status.getByText("Undone", { exact: true }).waitFor();
  assert.deepEqual(await lineGeometry(canvas), before);
  await canvas.press("ControlOrMeta+Shift+z");
  await status.getByText("Redone", { exact: true }).waitFor();
  assert.deepEqual(await lineGeometry(canvas), after);

  await canvas.press("ControlOrMeta+z");
  await status.getByText("Undone", { exact: true }).waitFor();
  await canvas.press("ControlOrMeta+Shift+k");
  const commands = page.getByRole("dialog", { name: "Drawing commands" });
  const snapshot = JSON.parse(await commands.getByLabel("Drawing snapshot").inputValue());
  const carbonyl = snapshot.nodes.find(node => node.elem === "O");
  const rootId = snapshot.bonds.find(bond => bond.ends.includes(carbonyl.id)).ends.find(id => id !== carbonyl.id);
  const stem = snapshot.bonds.find(bond => bond.order === 1 && bond.ends.includes(rootId));
  const fixed = snapshot.nodes.find(node => stem.ends.includes(node.id) && node.id !== rootId);
  const destination = snapshot.nodes.find(node => node.id !== fixed.id && Math.abs(node.pos[0] - fixed.pos[0]) < 0.001);
  await commands.getByLabel("Command plan").fill(JSON.stringify({
    version: 1, base: snapshot.revision,
    commands: [{ op: "move-branch", bond: stem.id, root: rootId, atom: destination.id }],
  }));
  await commands.getByRole("button", { name: "Preview commands" }).click();
  await commands.getByRole("img", { name: "After commands" }).waitFor();
  await commands.getByRole("button", { name: "Apply commands" }).click();
  await commands.getByRole("button", { name: "Close drawing commands" }).click();
  assert.deepEqual(await lineGeometry(canvas), after);

  const file = tools.getByText("File", { exact: true });
  async function save(format) {
    await file.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"), tool(`Save ${format.toUpperCase()}`)]);
    const name = `moved-formyl-branch.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder, name));
    return { name, mimeType: "application/octet-stream", buffer: await readFile(await download.path()) };
  }
  async function checkIdentity() {
    assert.equal((await save("smiles")).buffer.toString().trim(), "Cc1ccc(C=O)cc1");
  }
  await checkIdentity();
  const outputs = [await save("cdxml"), await save("cdx")];
  for (const output of outputs) {
    await file.click();
    await tool("New drawing");
    await countBonds(0);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(output);
    await countBonds(9);
    await checkIdentity();
  }
});

test("arrange a two-step route around neighbouring artwork", async t => {
  const {page, canvas, tools, tool, click, drag, countBonds} = await drawing(t);
  const centres = [[160,180],[470,360],[800,305]];
  await tool("Ring");
  for (const p of centres) await click(...p);
  await countBonds(18);
  await tool("Double bond");
  await drag([196,180],[232,180]);
  await click(827,321);
  await tool("Bond");
  await drag([506,360],[542,360]);
  await tool("Oxygen (O)");
  await click(232,180);
  await click(542,360);
  await countBonds(20);
  await tool("Arrow");
  await drag(centres[0],centres[1]);
  await drag(centres[1],centres[2]);
  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const midpoint = i => shafts.nth(i).evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength()/2).matrixTransform(path.getScreenCTM());
    return [p.x,p.y];
  });
  const condition = page.getByRole("dialog", {name:"Add reaction condition"});
  for (const [i, value] of ["NaBH₄","−H₂O"].entries()) {
    await page.mouse.move(...await midpoint(i));
    await canvas.press("t");
    await condition.getByRole("textbox",{name:"Reaction condition"}).fill(value);
    await condition.getByRole("button",{name:"Place",exact:true}).click();
    await condition.waitFor({state:"detached"});
  }
  await tool("Benzene");
  await click(413,267);
  await countBonds(26);
  await tool("Text");
  await canvas.click({position:{x:637,y:269},modifiers:["Alt"]});
  const caption = page.getByRole("dialog",{name:"Place caption"});
  await caption.getByRole("textbox",{name:"Caption"}).fill("Comparison standard");
  await caption.getByRole("button",{name:"Place",exact:true}).click();
  await caption.waitFor({state:"detached"});
  await tool("Select");

  const bondBoxes = () => canvas.locator("[data-bond]").evaluateAll(groups => Object.fromEntries(
    groups.map(g => {
      const {x,y,width,height} = g.getBBox();
      return [g.getAttribute("data-bond"),[x,y,x+width,y+height]];
    })
  ));
  const union = boxes => [0,1,2,3].map(i => (i<2?Math.min:Math.max)(...boxes.map(b=>b[i])));
  const textBox = text => canvas.getByText(text,{exact:true}).evaluate(node => {
    const {x,y,width,height} = node.closest("text").getBBox();
    return [x,y,x+width,y+height];
  });
  const routeGeometry = async () => ({
    bonds:await bondBoxes(),
    shafts:await shafts.evaluateAll(paths=>paths.map(path=>path.getAttribute("d"))),
    caption:await textBox("Comparison standard"),
  });
  const drawn = await routeGeometry();
  const obstacle = Object.keys(drawn.bonds).slice(-6);
  const staticRing = union(obstacle.map(id=>drawn.bonds[id]));
  const staticCaption = drawn.caption;
  const bounds = (geometry, ids) => union(ids.map(id=>geometry.bonds[id]));
  const parts = Object.keys(drawn.bonds).filter(id=>!obstacle.includes(id));
  const overlaps = ([l,t,r,b],[a,d,c,h]) => l<c && a<r && t<h && d<b;
  const scheme = page.getByRole("region",{name:"Reaction scheme editor"});
  const open = page.getByRole("button",{name:"Reaction steps…",exact:true});
  const arrange = scheme.getByRole("button",{name:"Arrange reaction",exact:true});
  async function arrangeRoute() {
    await page.mouse.click(...await midpoint(0));
    await open.click();
    await arrange.click();
    await scheme.getByRole("button",{name:"Arrange reaction",exact:true,pressed:true}).waitFor();
  }

  const fileMenu = tools.getByText("File",{exact:true});
  async function save(format, base = "crowded-route") {
    await fileMenu.click();
    await tools.getByLabel("Export format").selectOption(format);
    const [download] = await Promise.all([page.waitForEvent("download"),
      tools.getByRole("button",{name:`Save ${format.toUpperCase()}`,exact:true}).click()]);
    const name = `${base}.${format}`;
    const folder = process.env.MOLSKETCH_BROWSER_ARTIFACTS;
    if (folder) await download.saveAs(resolve(folder,name));
    return {name,buffer:await readFile(await download.path()),mimeType:"application/octet-stream"};
  }
  await page.mouse.click(...await midpoint(0));
  await open.click();
  await scheme.getByLabel("Pick reaction role").selectOption("atom-map");
  for (const symbol of [/^O$/, /^(OH|HO)$/]) {
    await canvas.locator("text").filter({hasText:symbol}).click();
  }
  await scheme.getByRole("button",{name:"Apply scheme",exact:true}).click();
  await scheme.waitFor({state:"detached"});
  await save("cdxml","crowded-route-unarranged");
  await arrangeRoute();
  await scheme.getByRole("status").getByText("Shifted to clear nearby artwork",{exact:false}).waitFor();
  const arranged = await routeGeometry();
  assert.notDeepEqual(arranged.shafts,drawn.shafts);
  assert.deepEqual(bounds(arranged,obstacle),staticRing);
  assert.deepEqual(arranged.caption,staticCaption);
  await screenshot(page,"crowded-route-preview.png");
  for (const id of parts) {
    assert.ok(!overlaps(arranged.bonds[id],staticRing),`bond ${id} overlaps the neighbouring ring`);
    assert.ok(!overlaps(arranged.bonds[id],staticCaption),`bond ${id} overlaps the neighbouring caption`);
  }
  const inkBoxes = await shafts.evaluateAll(paths=>paths.map(path=>{
    const {x,y,width,height} = path.getBBox();
    const pad = Number(path.getAttribute("stroke-width"))/2;
    return [x-pad,y-pad,x+width+pad,y+height+pad];
  }));
  for (const ink of inkBoxes) {
    assert.ok(!overlaps(ink,staticRing));
    assert.ok(!overlaps(ink,staticCaption));
  }

  await scheme.getByRole("button",{name:"Cancel",exact:true}).click();
  await scheme.waitFor({state:"detached"});
  assert.deepEqual(await routeGeometry(),drawn);
  await arrangeRoute();
  await scheme.getByRole("button",{name:"Apply scheme",exact:true}).click();
  await scheme.waitFor({state:"detached"});
  assert.deepEqual(await routeGeometry(),arranged);
  await canvas.press("Control+z");
  await page.waitForFunction(initial=>Array.from(document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]'),
    p=>p.getAttribute("d")).every((path,i)=>path===initial[i]),drawn.shafts);
  assert.deepEqual(await routeGeometry(),drawn);
  await canvas.press("Control+Shift+z");
  await page.waitForFunction(layout=>Array.from(document.querySelectorAll('svg.canvas path[fill="none"][stroke-width]'),
    p=>p.getAttribute("d")).every((path,i)=>path===layout[i]),arranged.shafts);
  assert.deepEqual(await routeGeometry(),arranged);

  const expected = ["C1CCC(=[O:1])CC1>>C1CCC([OH:1])CC1","OC1CCCCC1>>C1=CCCCC1","c1ccccc1"];
  const checkIdentity = async () => assert.deepEqual((await save("smiles")).buffer.toString().trim().split(/\r?\n/),expected);
  function checkScheme(buffer) {
    const xml = new DOMParser().parseFromString(buffer.toString(),"application/xml");
    const [first,second,...other] = Array.from(xml.getElementsByTagName("step"));
    assert.equal(other.length,0);
    assert.equal(first.getAttribute("ReactionStepProducts"),second.getAttribute("ReactionStepReactants"));
    assert.equal(first.getAttribute("ReactionStepAtomMapManual").trim().split(/\s+/).length,2);
    assert.ok(first.getAttribute("ReactionStepObjectsAboveArrow"));
    assert.ok(second.getAttribute("ReactionStepObjectsAboveArrow"));
  }
  await checkIdentity();
  const xml = await save("cdxml"), binary = await save("cdx");
  checkScheme(xml.buffer);
  for (const drawingFile of [xml,binary]) {
    await fileMenu.click();
    await tools.getByRole("button",{name:"New drawing",exact:true}).click();
    await countBonds(0);
    await fileMenu.click();
    await tools.locator('input[type="file"]').setInputFiles(drawingFile);
    await countBonds(26);
    await checkIdentity();
    checkScheme((await save("cdxml","crowded-route-reopened")).buffer);
  }
});

test("arrange a route without crowding a mechanism arrow at its labelled attachment", async t => {
  const { page, canvas, tools, tool, click, drag, point, countBonds } = await drawing(t);
  const centres = [[160, 230], [530, 410], [845, 323]];
  const oxygen = [602, 410];
  await tool("Ring");
  for (const centre of centres) await click(...centre);
  await tool("Double bond");
  await drag([566, 410], oxygen);
  await countBonds(19);
  await tool("Select");
  await page.mouse.move(...await point(oxygen));
  await canvas.press("t");
  const formula = page.getByRole("textbox", { name: "Atom or label" });
  await formula.fill("¹⁸O");
  await formula.press("Enter");
  const label = canvas.locator("text").filter({ hasText: /^18O$/ });
  await label.waitFor();
  await tool("Arrow");
  await drag(centres[0], centres[1]);
  await drag(centres[1], centres[2]);
  await arrowStyle(tools, "Curved arrow");
  await page.getByRole("slider", { name: "New arrow bend" }).fill("5");
  await page.mouse.move(...await point([611, 300]));
  await page.mouse.down();
  await page.mouse.move(...await point(oxygen), { steps: 5 });
  await canvas.locator("[data-curve-contact]").waitFor();
  await page.mouse.up();
  await tool("Select");

  const shafts = canvas.locator('path[fill="none"][stroke-width]');
  const head = canvas.locator('path[stroke-width][fill]:not([fill="none"])').last();
  await shafts.nth(2).waitFor();
  const snapshot = async () => ({
    bonds: await lineGeometry(canvas),
    paths: await shafts.evaluateAll(paths => paths.map(path => path.getAttribute("d"))),
    head: await head.getAttribute("d"),
  });
  const tip = () => head.evaluate(path => {
    const p = path.getPointAtLength(0).matrixTransform(path.getScreenCTM());
    return p.x;
  });
  const mechanismTail = () => shafts.nth(2).evaluate(path => {
    const p = path.getPointAtLength(0);
    return [p.x, p.y];
  });
  async function checkClearance() {
    const box = await label.boundingBox();
    const gap = await tip() - (box.x + box.width);
    assert.ok(gap >= -1 && gap < 10, `arrowhead gap at the isotope label: ${gap}px`);
  }
  async function checkGeometry(expected) {
    await page.waitForFunction(value =>
      Array.from(document.querySelectorAll('svg.canvas path[stroke-width][fill]:not([fill="none"])'))
        .at(-1)?.getAttribute("d") === value, expected.head);
    assert.deepEqual(await snapshot(), expected);
  }
  const midpoint = () => shafts.first().evaluate(path => {
    const p = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM());
    return [p.x, p.y];
  });
  const scheme = page.getByRole("region", { name: "Reaction scheme editor" });
  async function arrangeRoute() {
    await page.mouse.click(...await midpoint());
    await page.getByRole("button", { name: "Reaction steps…", exact: true }).click();
    await scheme.getByRole("button", { name: "Arrange reaction", exact: true }).click();
    await scheme.getByRole("button", { name: "Arrange reaction", exact: true, pressed: true }).waitFor();
  }

  const original = await snapshot();
  const freeEnd = await mechanismTail();
  const save = (format, name = "arranged-mechanism") => saveChainFixture(page, tools, name, format);
  if (process.env.MOLSKETCH_BROWSER_ARTIFACTS) await save("cdxml", "unarranged-mechanism");
  await arrangeRoute();
  await screenshot(page, "route-mechanism-clearance-preview.png");
  const arranged = await snapshot();
  assert.notDeepEqual(arranged.bonds, original.bonds);
  assert.notEqual(arranged.head, original.head);
  await checkClearance();
  (await mechanismTail()).forEach((coordinate, index) => near(coordinate, freeEnd[index]));
  await scheme.getByRole("button", { name: "Cancel", exact: true }).click();
  await scheme.waitFor({ state: "detached" });
  await checkGeometry(original);
  await arrangeRoute();
  await scheme.getByRole("button", { name: "Apply scheme", exact: true }).click();
  await scheme.waitFor({ state: "detached" });
  await checkGeometry(arranged);
  await canvas.press("ControlOrMeta+z");
  await checkGeometry(original);
  await canvas.press("ControlOrMeta+Shift+z");
  await checkGeometry(arranged);

  function checkRouteAndAttachment(buffer) {
    const xml = new DOMParser().parseFromString(buffer.toString(), "application/xml");
    const [first, second, ...others] = Array.from(xml.getElementsByTagName("step"));
    assert.equal(others.length, 0);
    assert.equal(first.getAttribute("ReactionStepProducts"), second.getAttribute("ReactionStepReactants"));
    const mechanisms = Array.from(xml.getElementsByTagName("arrow")).filter(arrow => Number(arrow.getAttribute("AngularSize")) !== 0);
    assert.equal(mechanisms.length, 1);
    const label = Array.from(xml.getElementsByTagName("n")).find(atom => atom.getAttribute("Isotope") === "18");
    assert.ok(Array.from(label.getElementsByTagName("objecttag")).some(tag =>
      tag.getAttribute("Name") === `/molsketch/arrow-anchor/to/${mechanisms[0].getAttribute("id")}`));
  }
  checkRouteAndAttachment((await save("cdxml")).buffer);
  const file = tools.getByText("File", { exact: true });
  for (const format of ["cdx", "cdxml", "svg"]) {
    const saved = await save(format);
    await file.click();
    await tools.locator("input[type=file]").setInputFiles(saved);
    await page.getByRole("status").getByText(`Opened ${saved.name}`, { exact: false }).waitFor();
    await countBonds(19);
    await checkClearance();
    checkRouteAndAttachment((await save("cdxml", `reopened-mechanism-${format}`)).buffer);
    assert.equal((await save("smiles")).buffer.toString().trim(),
      "C1CCCCC1>>[18O]=C1CCCCC1\n[18O]=C1CCCCC1>>C1CCCCC1");
  }
});
