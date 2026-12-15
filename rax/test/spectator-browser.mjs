import assert from "node:assert/strict";
import { once } from "node:events";
import { createRequire } from "node:module";
import { createRaxServer } from "../server.mjs";
import { originQuery } from "../spectator-state.mjs";
import { PROTOCOL, HOME_ROOM } from "../world.mjs";
const require = createRequire(import.meta.url);
const { chromium } = require("playwright-core");
const { PNG } = require("pngjs");
const app = createRaxServer({
  prefix: "/rax",
  guests: true,
  listHandles: async () => [],
});
let browser;
try {
  await app.ready;
  app.server.listen(0, "127.0.0.1");
  await once(app.server, "listening");
  const base = "http://127.0.0.1:" + app.server.address().port + "/rax/";
  const binary = await fetch(base + "wasm/project.wasm");
  assert.equal(binary.headers.get("content-type"), "application/wasm");
  assert.ok(WebAssembly.validate(await binary.arrayBuffer()));
  browser = await chromium.launch({
    channel: "chrome",
    headless: true,
    args: ["--enable-unsafe-webgpu"],
  });
  const page = await browser.newPage({ viewport: { width: 640, height: 360 } });
  const errors = [],
    writes = [];
  page.on("pageerror", (e) => errors.push(e.message));
  page.on("websocket", (ws) => {
    assert.equal(new URL(ws.url()).searchParams.toString(), originQuery);
    ws.on("framesent", (f) => writes.push(f));
  });
  const params = new URLSearchParams(originQuery);
  assert.equal(params.get("protocol"), PROTOCOL);
  assert.equal(params.get("room"), HOME_ROOM);
  await page.goto(base + "spectate");
  try {
    await page.waitForFunction(
      () =>
        document.querySelector("canvas").dataset.triangles > 100 &&
        document.querySelector("#status").textContent.includes("live"),
      null,
      { timeout: 20000 },
    );
  } catch (e) {
    throw Error(
      (await page.locator("#status").innerText()) +
        " " +
        errors.join(" ") +
        " " +
        e.message,
    );
  }
  const pixels = PNG.sync.read(
    await page.screenshot({ path: process.env.RAX_SPECTATOR_CAPTURE }),
  );
  const colors = new Set();
  for (let y = 65; y < pixels.height - 60; y += 3)
    for (let x = 0; x < pixels.width; x += 3)
      colors.add(pixels.data.readUInt32BE((y * pixels.width + x) * 4));
  assert.ok(colors.size > 8, "rooftop visible in framebuffer");
  const z = await page.locator("#z").innerText();
  await page.keyboard.down("w");
  await page.waitForFunction(
    (before) => document.querySelector("#z").textContent !== before,
    z,
  );
  await page.keyboard.up("w");
  for (const [width, height, packed] of [[240, 260, true], [240, 80, false], [820, 70, true]]) {
    await page.setViewportSize({ width, height });
    await page.waitForFunction(expected => {
      if (document.body.hasAttribute("data-packed") !== expected) return false;
      const [a, b] = [...document.querySelectorAll("header, footer")].map(el => el.getBoundingClientRect());
      return (a.right <= b.left || b.right <= a.left || a.bottom <= b.top || b.bottom <= a.top) &&
        [a,b].every(r => r.left >= 0 && r.right <= innerWidth &&
          (!expected || (r.top >= 0 && r.bottom <= innerHeight)));
    }, packed);
  }
  assert.deepEqual(errors, []);
  assert.deepEqual(writes, []);
  console.log(
    "WebGPU rooftop rendered",
    await page.locator("canvas").getAttribute("data-triangles"),
    "triangles,",
    colors.size,
    "sampled colors. Camera moved on the read-only socket.",
  );
} finally {
  await browser?.close();
  await app.close();
}
