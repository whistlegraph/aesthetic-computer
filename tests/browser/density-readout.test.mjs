import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { fileURLToPath } from "node:url";
import { chromium } from "playwright";
import { glyphs } from "../../system/public/aesthetic.computer/lib/chunky-font.mjs";

const file = path => fileURLToPath(new URL(path, import.meta.url));
const server = spawn(process.execPath, [
  file("./ac-static-server.mjs"), file("../../system/public/aesthetic.computer"), "0",
], { stdio: ["ignore", "pipe", "inherit"] });
let browser;
try {
  const [line] = await once(server.stdout, "data");
  const origin = String(line).match(/http:\/\/localhost:\d+/)[0];
  browser = await chromium.launch();
  const context = await browser.newContext({ serviceWorkers: "block", viewport: {width: 720, height: 480} });
  context.setDefaultTimeout(10000);
  await context.addInitScript(font => {
    window.acElectron = { platform: "linux", isElectron: true };
    const fillText = CanvasRenderingContext2D.prototype.fillText;
    CanvasRenderingContext2D.prototype.fillText = function (text, ...args) {
      if (this.canvas.dataset.type === "ui" && /^(Density |[\d.]+[×x])$/.test(text)) window.smoothDensity = true;
      return fillText.call(this, text, ...args);
    };
    window.hasReadout = (value) => {
      const canvas = document.querySelector('canvas[data-type="ui"]');
      const center = canvas.width / 2;
      const dpi = window.devicePixelRatio;
      const pixels = canvas.getContext("2d").getImageData(center - 100 * dpi, 0, 200 * dpi, 56 * dpi).data;
      let left = 200 * dpi, right = -1;
      for (let i = 3; i < pixels.length; i += 4) {
        if (pixels[i] < 128) continue;
        const x = (i >> 2) % (200 * dpi);
        left = Math.min(left, x);
        right = Math.max(right, x);
      }
      if (right - left < 64 * dpi || Math.abs(left + right - (200 * dpi - 1)) > 1) return false;
      if (value === undefined) return true;
      // Compare the pink value against the bitmap, including every pixel
      // in each enlarged cell. Smooth canvas text cannot pass this check.
      const unit = 2 * dpi;
      let x = left + (5 + Array.from("Density ").reduce((n, ch) => n + font[ch][4], 0)) * unit;
      for (const ch of value + "x") {
        const [w, h, dx, dy, step, rows] = font[ch];
        for (let j = 0; j < h * unit; j++) for (let i = 0; i < w * unit; i++) {
          const y = (16 - h - dy) * unit + j;
          const p = (y * 200 * dpi + x + dx * unit + i) * 4;
          const ink = rows[Math.floor(j / unit)] & (128 >> Math.floor(i / unit));
          const color = pixels[p] << 16 | pixels[p+1] << 8 | pixels[p+2];
          if (color !== (ink ? 0xffabe8 : 0x120e1b)) return false;
        }
        x += step * unit;
      }
      return !window.smoothDensity && !/Density [\d.]+[×x]/.test(document.body.innerText);
    };
  }, glyphs);
  const page = await context.newPage();
  const errors = [];
  page.on("pageerror", error => errors.push(error.message));
  async function visit(piece) {
    await page.goto(origin + "/" + piece, { waitUntil: "domcontentloaded" });
    await page.waitForFunction(() =>
      document.querySelector('canvas[data-type="ui"]')?.width > 0 && window._firstRenderReceived);
  }
  await page.route("**/rax/?embed=prompt", route => route.fulfill({
    contentType: "text/html", body: "<!doctype html><title>Rax</title>",
  }));
  await visit("prompt");
  assert.equal(await page.evaluate(() => acDensity()), 2);
  assert.equal(await page.evaluate(() => hasReadout()), false);
  for (const [key, value] of [["=", 3], ["-", 2], ["-", 1], ["0", 2]]) {
    await page.keyboard.press("Control+" + key);
    await page.waitForFunction(n => acDensity() === n && hasReadout(n), value);
  }
  if (process.env.AC_SHOT_DIR) await page.screenshot({
    path: process.env.AC_SHOT_DIR + "/density.png", clip: {x: 0, y: 0, width: 720, height: 110},
  });
  await page.waitForFunction(() => !hasReadout());
  // A queued zoom may arrive just after the prompt has returned. The game
  // already painted that step, so even the uncovered prompt must stay blank.
  await page.frameLocator('iframe[title="rax"]').locator("body").evaluate(() => {
    parent.postMessage({ type: "rax:sheet:density", step: 1 }, location.origin);
  });
  await page.waitForFunction(() => acDensity() === 3);
  await page.waitForTimeout(250);
  assert.equal(await page.evaluate(() => hasReadout()), false, "duplicate Rax zoom");
  // The hidden AC page still handles zoom while Rax owns the display.
  await page.evaluate(() => {
    const sheet = window.acRaxSheet;
    window.acRaxSheet = { ...sheet, up: true };
    window.acChangeDensity(-1);
  });
  await page.waitForFunction(() => acDensity() === 2);
  await page.waitForTimeout(250);
  assert.equal(await page.evaluate(() => hasReadout()), false);
  await page.evaluate(() => acChangeDensity(0));
  // A still picture shouldn't need pointer movement to clear the label.
  await page.route("**/disks/blank.mjs*", route => route.fulfill({
    contentType: "text/javascript", body: 'export function paint({wipe}) { wipe("blue"); console.log("still painted"); return false; }',
  }));
  const cdp = await context.newCDPSession(page);
  await cdp.send("Emulation.setDeviceMetricsOverride", {
    width: 320, height: 480, deviceScaleFactor: 2, mobile: false,
  });
  const still = page.waitForEvent("console", message => message.text().includes("still painted"));
  await visit("blank");
  await still;
  await page.keyboard.press("Control+-");
  await page.waitForFunction(() => hasReadout(1.5));
  await page.waitForFunction(() => !hasReadout());
  await page.evaluate(() => acChangeDensity(0));
  await page.waitForFunction(() => hasReadout(2));
  await page.waitForFunction(() => !hasReadout());
  await page.evaluate(() => acChangeDensity(0));
  await page.waitForFunction(() => hasReadout());
  await page.waitForFunction(() => !hasReadout());
  assert.deepEqual(errors, []);
  console.log("Linux app zoom and reset painted the top-center readout and cleared it.");
} finally {
  await browser?.close();
  server.kill();
}
