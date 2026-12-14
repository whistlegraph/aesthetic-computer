import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { fileURLToPath } from "node:url";
import { chromium } from "playwright";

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
  await context.addInitScript(() => {
    window.acElectron = { platform: "linux", isElectron: true };
    const fillText = CanvasRenderingContext2D.prototype.fillText;
    CanvasRenderingContext2D.prototype.fillText = function (text, ...args) {
      if (this.canvas.dataset.type === "ui" && String(text).endsWith("×")) window.lastDensity = text;
      return fillText.call(this, text, ...args);
    };
    window.hasReadout = () => {
      const canvas = document.querySelector('canvas[data-type="ui"]');
      const center = canvas.width / 2;
      const dpi = window.devicePixelRatio;
      const pixels = canvas.getContext("2d").getImageData(center - 100 * dpi, 0, 200 * dpi, 56 * dpi).data;
      let left = 200, right = -1;
      for (let i = 3; i < pixels.length; i += 4) {
        if (pixels[i] < 128) continue;
        const x = Math.floor(((i >> 2) % (200 * dpi)) / dpi);
        left = Math.min(left, x);
        right = Math.max(right, x);
      }
      return right - left > 64 && Math.abs(left + right - 199) <= 2;
    };
  });
  const page = await context.newPage();
  const errors = [];
  page.on("pageerror", error => errors.push(error.message));
  async function visit(piece) {
    await page.goto(origin + "/" + piece, { waitUntil: "domcontentloaded" });
    await page.waitForFunction(() =>
      document.querySelector('canvas[data-type="ui"]')?.width > 0 && window._firstRenderReceived);
  }
  await visit("prompt");
  assert.equal(await page.evaluate(() => acDensity()), 2);
  assert.equal(await page.evaluate(() => hasReadout()), false);
  for (const [key, value] of [["=", 3], ["-", 2], ["-", 1], ["0", 2]]) {
    await page.keyboard.press("Control+" + key);
    await page.waitForFunction(n => acDensity() === n && window.lastDensity === n + "×" && hasReadout(), value);
  }
  if (process.env.AC_SHOT_DIR) await page.screenshot({
    path: process.env.AC_SHOT_DIR + "/density.png", clip: {x: 0, y: 0, width: 720, height: 110},
  });
  await page.waitForFunction(() => !hasReadout());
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
  await page.waitForFunction(() => window.lastDensity === "1.5×" && hasReadout());
  await page.waitForFunction(() => !hasReadout());
  await page.evaluate(() => acChangeDensity(0));
  await page.waitForFunction(() => window.lastDensity === "2×" && hasReadout());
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
