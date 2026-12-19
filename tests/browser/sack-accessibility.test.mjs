// npm run test:sack:accessibility — real AC boot, synthetic files and account.
import { PNG } from "pngjs";
import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { createRequire } from "node:module";
import { fileURLToPath } from "node:url";
import { chromium } from "playwright";

const require = createRequire(import.meta.url);
const path = name => fileURLToPath(new URL(name, import.meta.url));
const file = { id: "fixture", name: "Studio master.wav", bytes: 64044, type: "audio/wav",
  inline: "/test-audio.wav", download: "/test-download.wav" };
const sack = { code: "ax1", name: "Studio masters", handle: "@fixture", bytes: file.bytes, files: [file], zip: "/test.zip" };
const mine = { handle: "@fixture", used: file.bytes, fileLimit: 10e9, limit: 50e9, sacks: [] };
const wav = Buffer.alloc(file.bytes);
wav.write("RIFF"); wav.writeUInt32LE(wav.length - 8, 4); wav.write("WAVEfmt ", 8);
wav.writeUInt32LE(16, 16); wav.writeUInt16LE(1, 20); wav.writeUInt16LE(1, 22);
wav.writeUInt32LE(8000, 24); wav.writeUInt32LE(16000, 28); wav.writeUInt16LE(2, 32);
wav.writeUInt16LE(16, 34); wav.write("data", 36); wav.writeUInt32LE(wav.length - 44, 40);

async function audit(page, state) {
  await page.addScriptTag({ path: require.resolve("axe-core/axe.min.js") });
  const violations = await page.evaluate(async () => {
    const tags = ["wcag2a","wcag2aa","wcag21a","wcag21aa","wcag22aa"];
    const results = await window.axe.run(document, { runOnly: { type: "tag", values: tags } });
    return results.violations.map(rule => ({ rule: rule.id, targets: rule.nodes.map(n => n.target) }));
  });
  assert.deepEqual(violations, [], state + ": " + JSON.stringify(violations));
  console.log("Passed axe checks — " + state);
}

// Hiding the whole native layer must leave both text and controls on screen.
async function checkCanvas(page) {
  const play = page.getByRole("button", { name: /^(Play|Resume) Studio master/ });
  await page.locator("#sack[data-ac-painted]").waitFor();
  await play.scrollIntoViewIfNeeded();
  assert.equal(await play.evaluate(n => getComputedStyle(n).color), "rgba(0, 0, 0, 0)");
  const pos = await play.boundingBox();
  const title = await page.locator(".file-title").first().boundingBox();
  const containsInk = async (rect, rgb) => {
    const shot = PNG.sync.read(await page.screenshot({ clip: {
      x: Math.ceil(rect.x), y: Math.max(0, Math.ceil(rect.y)), width: Math.floor(rect.width),
      height: Math.floor(rect.height) } }));
    for (let i = 0; i < shot.data.length; i += 4) {
      if (rgb.every((v, ch) => shot.data[i + ch] === v)) return true;
    }
    return false;
  };
  // Wait for the worker paint to reach the compositor after native scrolling.
  await page.waitForFunction(() => new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(() => resolve(true)))));
  assert.ok(await containsInk(pos, [163,237,175]), "AC draws the Play button at its native target");
  if (title.y >= 0 && title.y + title.height <= page.viewportSize().height)
    assert.ok(await containsInk(title, [255,244,222]), "AC paints the actual filename");
}

// Only the canvas paints the white keyboard outline. Sample just outside the
// native target so a matching label or the previous button cannot pass.
async function checkPaintedFocus(page) {
  const viewport = page.viewportSize();
  const until = performance.now() + 3000;
  while (performance.now() < until) {
    const b = await page.locator("#sack :focus").boundingBox();
    if (!b) break;
    const x = Math.max(0, Math.floor(b.x) - 9), y = Math.max(0, Math.floor(b.y + b.height / 2) - 2);
    if (y < viewport.height - 4 && b.x - x >= 2) {
      const shot = PNG.sync.read(await page.screenshot({ clip: { x, y, width: Math.ceil(b.x - x), height: 4 } }));
      for (let i = 0; i < shot.data.length; i += 4) {
        if (shot.data[i] === 255 && shot.data[i + 1] === 255 && shot.data[i + 2] === 255) return;
      }
    }
    await page.evaluate(() => new Promise(requestAnimationFrame));
  }
  const active = page.locator("#sack :focus");
  throw new Error("Missing painted keyboard focus for " + (await active.getAttribute("aria-label") || await active.innerText()) +
    " at " + JSON.stringify(await active.boundingBox()));
}

async function checkTabOrder(page, names) {
  await page.getByRole("main").focus();
  async function step(key, expected) {
    await page.keyboard.press(key);
    const active = await page.evaluate(() => {
      const node = document.activeElement, box = node.getBoundingClientRect();
      return { name: node.getAttribute("aria-label") || node.textContent,
        visible: node.matches(":focus-visible") && box.bottom > 0 && box.top < innerHeight };
    });
    assert.deepEqual(active, { name: expected, visible: true }, key + " to " + expected);
    await checkPaintedFocus(page);
  }
  for (const name of names) await step("Tab", name);
  for (const name of names.slice(0, -1).reverse()) await step("Shift+Tab", name);
  console.log("Tab and Shift+Tab reached " + names.length + " named controls in order");
}

async function measureLargeSack(page) {
  const started = performance.now();
  await page.goto(new URL("/sack~large", page.url()).href, { waitUntil: "domcontentloaded" });
  await page.getByRole("link", { name: "Download Take 0256.wav" }).waitFor({ timeout: 45000 });
  const readyMs = Math.round(performance.now() - started);
  const titles = page.locator(".file-title");
  const second = page.getByRole("button", { name: "Play Take 0002.wav" });
  await page.waitForFunction(() => {
    const [a, b] = document.querySelectorAll(".file-title");
    return a.offsetWidth > 0 && b.offsetLeft > a.offsetLeft && a.offsetTop === b.offsetTop;
  });
  const firstBox = await titles.first().boundingBox(), secondBox = await titles.nth(1).boundingBox();
  assert.ok(firstBox.x < 80 && firstBox.x + firstBox.width < secondBox.x, "wide files start at the left and have a gutter");
  await page.getByRole("link", { name: "Download Take 0001.wav" }).focus();
  await page.keyboard.press("Tab");
  assert.ok(await second.evaluate(n => n === document.activeElement), "Tab follows file order across columns");
  await checkPaintedFocus(page);
  await page.setViewportSize({ width: 320, height: 640 });
  await page.waitForFunction(() => {
    const [a, b] = document.querySelectorAll(".file-title");
    return a.offsetLeft === b.offsetLeft && b.offsetTop > a.offsetTop;
  });
  assert.ok(await second.evaluate(n => n === document.activeElement), "reflow preserves file focus");
  await page.setViewportSize({ width: 1920, height: 960 });
  await page.waitForFunction(() => {
    const [a, b] = document.querySelectorAll(".file-title");
    return b.offsetLeft > a.offsetLeft;
  });
  const metrics = await page.evaluate(async () => {
    const root = document.querySelector("#sack");
    const frames = [], longTasks = [];
    const observer = new PerformanceObserver(list => longTasks.push(...list.getEntries().map(e => e.duration)));
    observer.observe({ type: "longtask" });
    const next = () => new Promise(resolve => requestAnimationFrame(resolve));
    let previous = await next();
    for (let i = 1; i <= 120; i++) {
      root.scrollTop = (root.scrollHeight - root.clientHeight) * i / 120;
      const now = await next();
      frames.push(now - previous); previous = now;
    }
    observer.disconnect();
    frames.sort((a, b) => a - b);
    return { medianFrameMs: +frames[59].toFixed(1), p95FrameMs: +frames[113].toFixed(1),
      elapsedMs: Math.round(frames.reduce((a, b) => a + b)), longTasks: longTasks.length,
      longestTaskMs: Math.round(Math.max(0, ...longTasks)) };
  });
  const last = page.getByRole("button", { name: "Play Take 0256.wav" });
  await last.focus();
  const focusAt = performance.now();
  await page.keyboard.press("Tab");
  await checkPaintedFocus(page);
  const focusObservedMs = Math.round(performance.now() - focusAt);
  assert.ok(await page.getByRole("link", { name: "Download Take 0256.wav" }).evaluate(n => n === document.activeElement));
  // Exercise the browser's own text finder against a real offscreen label.
  const found = await page.evaluate(() => {
    const root = document.querySelector("#sack");
    root.scrollTop = 0; getSelection().removeAllRanges();
    const found = window.find("Take 0255.wav", false, false, true);
    return { found, text: getSelection().toString(), scroll: root.scrollTop };
  });
  assert.equal(found.text, "Take 0255.wav");
  assert.ok(found.found, "the browser can search offscreen AC filenames");
  console.log("256-file performance " + JSON.stringify({ readyMs, focusObservedMs, ...metrics }));
}

async function checkTrash(ctx, page, base) {
  const changes = [];
  const item = { code: sack.code, name: sack.name, bytes: file.bytes, files: 1 };
  let state = "active", purging = false;
  await ctx.route("**/api/sack*", route => {
    const request = route.request(), query = new URL(request.url()).searchParams;
    if (request.method() === "GET") {
      if (query.has("code")) return route.fulfill({ json: { sack } });
      const entry = state === "trash" ? { ...item, trashId: "visit", purging } : item;
      const visible = (query.has("trash") ? state === "trash" : state === "active")
        && (!query.has("only") || query.get("only") === item.code);
      return route.fulfill({ json: { ...mine, sacks: visible ? [entry] : [] } });
    }
    assert.equal(request.method(), "POST");
    const { action, code, trashId } = request.postDataJSON();
    assert.equal(code, item.code);
    assert.equal(request.headers().authorization, "Bearer sack-fixture");
    assert.equal(state, action === "trash" ? "active" : "trash");
    if (state === "trash") assert.equal(trashId, "visit");
    changes.push(action);
    if (action === "purge" && !purging) {
      purging = true;
      return route.fulfill({ status: 503, json: { error: "Deletion incomplete. Retry in Trash." } });
    }
    state = { trash: "trash", restore: "active", purge: "gone" }[action];
    const result = { trash: "trashed", restore: "restored", purge: "purged" }[action];
    return route.fulfill({ json: { code, [result]: true } });
  });
  const visit = path => page.goto(base + path, { waitUntil: "domcontentloaded" });
  const click = async (name, expected, accept = true) => {
    const prompt = page.waitForEvent("dialog");
    const pressed = page.getByRole("button", { name, exact: true }).click();
    const dialog = await prompt;
    const message = dialog.message();
    if (accept) await dialog.accept();
    else await dialog.dismiss();
    await pressed;
    assert.match(message, expected);
  };
  const move = "Move to Trash Studio masters (sack ax1)";
  const restore = "Restore Studio masters (sack ax1)";
  const purge = "Delete forever Studio masters (sack ax1)";
  await page.setViewportSize({ width: 320, height: 640 });
  await visit("/prompt~de");
  const input = page.locator("#software-keyboard-input");
  await page.waitForFunction(() => document.querySelector("#software-keyboard-input")?.value === "de");
  await input.focus();
  await page.keyboard.press("End");
  await page.keyboard.type("lete sack ax1", { delay: 35 });
  assert.equal(await input.inputValue(), "delete sack ax1");
  await page.keyboard.press("Enter");
  await page.getByRole("button", { name: move }).waitFor();
  assert.equal(new URL(page.url()).pathname, "/delete~sack~ax1");
  await page.reload({ waitUntil: "domcontentloaded" });
  await page.getByRole("button", { name: move }).waitFor();
  await audit(page, "delete sack by code");
  await checkTabOrder(page, ["Sack home", "Your sacks", "Trash", "Open", move]);
  await click(move, /shared links will stop working/, false);
  assert.deepEqual(changes, [], "neither following a link nor cancelling can delete a sack");
  await visit("/delete~sack~missing");
  await page.getByRole("alert").filter({ hasText: "No such sack of yours." }).waitFor();
  assert.equal(await page.getByRole("button", { name: /Move to Trash/ }).count(), 0);
  await visit("/delete~account");
  await page.getByRole("heading", { name: "Sacks" }).waitFor();
  await visit("/sack");
  await page.getByRole("link", { name: "Delete a sack" }).click();
  await page.getByRole("button", { name: move }).waitFor();
  assert.equal(await page.getByRole("button", { name: "Upload files" }).count(), 0);
  await click(move, /sack ax1/);
  await page.getByRole("button", { name: restore }).waitFor();
  assert.equal(new URL(page.url()).pathname, "/trash");
  await audit(page, "Trash at 320px");
  await checkTabOrder(page, ["Sack home", "Your sacks", restore, purge]);
  await click(purge, /cannot be undone/, false);
  assert.deepEqual(changes, ["trash"]);
  await click(restore, /original link/);
  await page.getByRole("button", { name: "Delete sack Studio masters" }).waitFor();
  assert.equal(new URL(page.url()).pathname, "/sack~ax1");
  await click("Delete sack Studio masters", /Move .* to Trash/);
  await page.getByRole("button", { name: purge }).waitFor();
  await click(purge, /cannot be undone/);
  await page.getByRole("alert").filter({ hasText: "Deletion incomplete" }).waitFor();
  assert.equal(await page.getByRole("button", { name: restore }).count(), 0);
  await click("Retry deletion Studio masters (sack ax1)", /cannot be undone/);
  await page.getByRole("status").filter({ hasText: "Deleted Studio masters forever." }).waitFor();
  assert.deepEqual(changes, ["trash", "restore", "trash", "purge", "purge"]);
  await visit("/trash");
  await page.getByRole("status").filter({ hasText: "Trash is empty." }).waitFor();
  console.log("Confirmed owner review, cancellation, Trash, restore and purge retry");

  const guest = await ctx.browser().newPage({ serviceWorkers: "block" });
  const requests = [];
  await guest.route("**/api/sack*", route => {
    requests.push(route.request().method());
    return route.fulfill({ status: 401, json: { error: "Sign in" } });
  });
  for (const path of ["/trash", "/delete~sack~ax1"]) {
    await guest.goto(base + path, { waitUntil: "domcontentloaded" });
    await guest.getByRole("button", { name: "Log in", exact: true }).waitFor();
    assert.equal(await guest.getByRole("button").count(), 1);
  }
  assert.deepEqual(requests, [], "signed-out views do not fetch sack data");
  await guest.close();
  console.log("Signed-out views offer login only");
}

let server, browser;
try {
  let base = process.env.AC_TEST_URL;
  if (!base) {
    server = spawn(process.execPath, [path("./ac-static-server.mjs"), path("../../system/public/aesthetic.computer"), "0"]);
    base = await new Promise((resolve, reject) => {
      server.once("error", reject);
      server.once("exit", code => reject(new Error("Test server exited: " + code)));
      server.stdout.on("data", chunk => {
        const match = chunk.toString().match(/http:\/\/localhost:\d+/);
        if (match) resolve(match[0]);
      });
    });
  }
  browser = await chromium.launch(process.env.AC_BROWSER_EXECUTABLE
    ? { executablePath: process.env.AC_BROWSER_EXECUTABLE } : { channel: "chrome" });
  const ctx = await browser.newContext({ viewport: { width: 1100, height: 760 }, serviceWorkers: "block" });
  let owner = true;
  // Exercise the owner UI with synthetic metadata, without a signed-in session.
  await ctx.addInitScript(() => { window.acTOKEN = "sack-fixture"; });
  await ctx.route("**/api/sack*", route => {
    const url = new URL(route.request().url());
    if (route.request().method() === "POST") {
      const body = route.request().postDataJSON();
      if (body.action === "begin") {
        assert.equal(body.files[0].name, "notes.txt");
        return route.fulfill({ json: { code: "ax1", partBytes: 64, uploads: [
          { id: "new", name: "notes.txt", parts: [base + "/test-upload"] },
        ] } });
      }
      assert.equal(body.action, "commit");
      sack.files.push({ id: "new", name: "notes.txt", bytes: 5, type: "text/plain", download: "/test-notes" });
      return route.fulfill({ json: { sack, failed: [] } });
    }
    assert.equal(route.request().method(), "GET", "Cancel must never issue a DELETE");
    if (url.searchParams.get("code") === "large") return route.fulfill({ json: { sack: {
      ...sack, name: "Full session", files: Array.from({ length: 256 }, (_, i) => ({
        ...file, id: "take-" + i, name: "Take " + String(i + 1).padStart(4, "0") + ".wav",
      })),
    } } });
    if (url.searchParams.get("code") === "missing") return route.fulfill({ status: 404, json: { error: "No such sack." } });
    return route.fulfill({ json: url.searchParams.has("code") ? { sack } : owner ? mine : { ...mine, handle: "@visitor" } });
  });
  await ctx.route("**/test-audio.wav", route => {
    const range = /^bytes=(\d+)-(\d*)$/.exec(route.request().headers().range || "");
    const headers = { "Accept-Ranges": "bytes" };
    if (!range) return route.fulfill({ headers, body: wav, contentType: "audio/wav" });
    const start = Number(range[1]), end = Math.min(Number(range[2] || wav.length - 1), wav.length - 1);
    if (start > end) return route.fulfill({ status: 416, headers: { "Content-Range": "bytes */" + wav.length } });
    headers["Content-Range"] = `bytes ${start}-${end}/${wav.length}`;
    return route.fulfill({ status: 206, headers, body: wav.subarray(start, end + 1), contentType: "audio/wav" });
  });
  await ctx.route("**/test-upload", r => r.fulfill({ status: 200, body: "" }));
  const page = await ctx.newPage();
  await page.goto(base + "/sack~ax1", { waitUntil: "domcontentloaded" });
  const upload = page.getByRole("button", { name: "Upload files" });
  await upload.waitFor({ timeout: 35000 });
  await checkCanvas(page);
  await upload.focus();
  for (const expected of ["1", "0"]) {
    await page.keyboard.press("Backquote");
    await page.waitForFunction(value => localStorage.getItem("ac:fps-hud") === value &&
      Boolean(window.acReleaseMeter) === (value === "1"), expected, { timeout: 6000 });
    assert.ok(await upload.evaluate(n => n === document.activeElement), "the runtime shortcut preserves native focus");
  }
  assert.equal(await page.locator("#sack nav a[href='/prompt']").count(), 0);
  const headingHeight = await page.locator("h1").evaluate(n => n.offsetHeight);
  const zoomText = await page.addStyleTag({ content: ":root { font-size: 200% !important }" });
  await page.waitForFunction(before => document.querySelector("h1").offsetHeight >= 2 * before, headingHeight);
  await zoomText.evaluate(n => n.remove());
  await page.waitForFunction(before => document.querySelector("h1").offsetHeight === before, headingHeight);
  await audit(page, "owner");
  const nav = ["Sack home", "@fixture", "Download ZIP", "Copy link"];
  const actions = ["Download Studio master.wav", "Remove Studio master.wav"];
  await checkTabOrder(page, [...nav, "Upload files", "Play Studio master.wav", ...actions, "Delete sack Studio masters", "Trash"]);
  const play = page.getByRole("button", { name: "Play Studio master.wav" });
  // Start at the landmark and reach the file through the page's native tab order.
  await page.getByRole("main").focus();
  for (let i = 0; i < 16 && !await play.evaluate(n => n === document.activeElement); i++) await page.keyboard.press("Tab");
  assert.ok(await play.evaluate(n => n === document.activeElement && n.matches(":focus-visible")));
  assert.ok(await play.evaluate(n => n.dispatchEvent(new KeyboardEvent("keydown",
    { key: "+", ctrlKey: true, bubbles: true, cancelable: true }))), "Sack permits browser text zoom");
  await page.keyboard.press("Enter");
  await page.getByRole("button", { name: "Pause Studio master.wav" }).waitFor();
  await page.keyboard.press("Space");
  await page.getByRole("button", { name: "Resume Studio master.wav" }).waitFor();
  const seek = page.getByRole("slider", { name: "Seek in Studio master.wav" });
  await page.waitForFunction(() => document.querySelector(".transport input:enabled")?.max === "4");
  await seek.focus();
  await page.keyboard.press("Home"); await page.keyboard.press("ArrowRight");
  assert.ok(Number(await seek.inputValue()) >= 1, "seek responds to the keyboard");
  assert.ok(await seek.evaluate(n => n === document.activeElement), "playback updates preserve focus");
  assert.match(await seek.getAttribute("aria-valuetext"), /1 second of 4 seconds/);
  const session = await ctx.newCDPSession(page);
  const { nodes } = await session.send("Accessibility.getFullAXTree");
  const slider = nodes.find(n => n.role.value === "slider" && n.name?.value === "Seek in Studio master.wav");
  assert.equal(slider?.description?.value, "Position in seconds. Track length 4 seconds.");
  await session.detach();
  await page.waitForFunction(() => document.querySelector(".transport input").offsetWidth > 44);
  const rail = await seek.boundingBox();
  await seek.click({ position: { x: rail.width * 0.75, y: rail.height / 2 } });
  assert.ok(Number(await seek.inputValue()) >= 2, "the painted rail accepts a pointer seek");
  await page.setViewportSize({ width: 320, height: 640 });
  await page.getByRole("button", { name: "Resume Studio master.wav" }).scrollIntoViewIfNeeded();
  await checkCanvas(page);
  await page.emulateMedia({ forcedColors: "active" });
  await page.waitForFunction(() => matchMedia("(forced-colors: active)").matches);
  assert.equal(await page.locator(".file-actions button.play").first().evaluate(n => getComputedStyle(n).color), "rgba(0, 0, 0, 0)", "AC owns high-contrast drawing too");
  await page.emulateMedia({ forcedColors: "none" });
  await checkCanvas(page);
  await audit(page, "320px, paused player");
  await checkTabOrder(page, [...nav, "Upload files", "Resume Studio master.wav", ...actions,
    "Seek in Studio master.wav", "Stop Studio master.wav", "Delete sack Studio masters", "Trash"]);
  const main = page.getByRole("main");
  assert.ok(await main.evaluate(n => n.scrollWidth <= n.clientWidth), "no horizontal scroll");
  const small = await main.locator("button:visible, .button:visible").evaluateAll(nodes =>
    nodes.filter(n => n.offsetWidth < 44 || n.offsetHeight < 44).map(n => n.textContent));
  assert.deepEqual(small, []);
  await page.getByRole("button", { name: "Stop Studio master.wav" }).click();
  assert.ok(await play.evaluate(n => n === document.activeElement), "Stop returns focus to Play");
  // Escape cancels the browser's confirmation without issuing a DELETE.
  page.once("dialog", dialog => dialog.dismiss());
  await page.getByRole("button", { name: "Remove Studio master.wav" }).click();
  assert.ok(await play.isVisible());
  const chooser = page.waitForEvent("filechooser");
  await upload.focus(); await page.keyboard.press("Enter");
  await (await chooser).setFiles({ name: "notes.txt", mimeType: "text/plain", buffer: Buffer.from("notes") });
  await page.getByRole("link", { name: "Download notes.txt" }).waitFor();
  await page.getByRole("status").filter({ hasText: "1 file uploaded." }).waitFor();
  owner = false;
  await page.reload({ waitUntil: "domcontentloaded" });
  await play.waitFor();
  assert.equal(await upload.count(), 0);
  await audit(page, "visitor");
  await checkTabOrder(page, [...nav, "Play Studio master.wav", "Download Studio master.wav", "Download notes.txt"]);
  await page.goto(base + "/sack~missing", { waitUntil: "domcontentloaded" });
  await page.getByRole("heading", { name: "Sack not found" }).waitFor();
  assert.match(await page.getByRole("alert").innerText(), /No such sack/);
  await audit(page, "missing sack");
  await checkTabOrder(page, ["Sack home"]);
  await page.keyboard.press("Shift+Tab");
  assert.ok(await page.getByRole("link", { name: "Return to AC prompt" }).evaluate(n => n === document.activeElement));
  await page.keyboard.press("Enter");
  await page.waitForURL(url => url.pathname === "/prompt");
  if (process.argv.includes("--performance")) {
    await page.setViewportSize({ width: 1920, height: 960 });
    await measureLargeSack(page);
  } else {
    await page.goto(base + "/sack~missing", { waitUntil: "domcontentloaded" });
    await page.locator("#sack[data-ac-painted]").waitFor();
  }
  // Tap the actual AC corner label with a scrolled, native-control piece mounted.
  const corner = await page.locator("canvas[data-ac-visit-canvas]").evaluate(canvas => {
    const rect = canvas.getBoundingClientRect(), scale = rect.width / canvas.width;
    return { x: rect.left + 11 * scale, y: rect.top + 10 * scale };
  });
  assert.ok(await page.evaluate(({x,y}) => !document.elementFromPoint(x, y)?.closest("#sack"), corner));
  await page.mouse.click(corner.x, corner.y);
  await page.waitForURL(url => url.pathname === "/" || url.pathname === "/prompt", { timeout: 12000 });
  await checkTrash(ctx, page, base);
} finally {
  await browser?.close();
  server?.kill();
}
