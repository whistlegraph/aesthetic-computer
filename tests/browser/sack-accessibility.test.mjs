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
  const root = page.locator("#sack");
  assert.equal(await root.evaluate(n => getComputedStyle(n).opacity), "0");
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
    if (url.searchParams.get("code") === "missing") return route.fulfill({ status: 404, json: { error: "No such sack." } });
    return route.fulfill({ json: url.searchParams.has("code") ? { sack } : owner ? mine : { ...mine, handle: "@visitor" } });
  });
  await ctx.route("**/test-audio.wav", r => r.fulfill({ body: wav, contentType: "audio/wav" }));
  await ctx.route("**/test-upload", r => r.fulfill({ status: 200, body: "" }));
  const page = await ctx.newPage();
  await page.goto(base + "/sack~ax1", { waitUntil: "domcontentloaded" });
  const upload = page.getByRole("button", { name: "Upload files" });
  await upload.waitFor({ timeout: 35000 });
  await checkCanvas(page);
  const headingHeight = await page.locator("h1").evaluate(n => n.offsetHeight);
  const zoomText = await page.addStyleTag({ content: ":root { font-size: 200% !important }" });
  await page.waitForFunction(before => document.querySelector("h1").offsetHeight >= 2 * before, headingHeight);
  await zoomText.evaluate(n => n.remove());
  await page.waitForFunction(before => document.querySelector("h1").offsetHeight === before, headingHeight);
  await audit(page, "owner");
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
  assert.equal(await page.locator("#sack").evaluate(n => getComputedStyle(n).opacity), "0", "AC owns high-contrast drawing too");
  await page.emulateMedia({ forcedColors: "none" });
  await checkCanvas(page);
  await audit(page, "320px, paused player");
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
  await page.goto(base + "/sack~missing", { waitUntil: "domcontentloaded" });
  await page.getByRole("heading", { name: "Sack not found" }).waitFor();
  assert.match(await page.getByRole("alert").innerText(), /No such sack/);
  await audit(page, "missing sack");
} finally {
  await browser?.close();
  server?.kill();
}
