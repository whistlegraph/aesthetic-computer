// Optional local A/B. Each scale gets a new, disposable browser context and
// a loopback Rax server. No real session, browser overrides or account used.
// node aesel/test/rax-sample-browser.mjs [seconds] [scale ...]
import assert from "node:assert/strict";
import { once } from "node:events";
import { existsSync } from "node:fs";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { chromium } from "playwright";
import { WebSocket } from "ws";
import { createRaxServer } from "../../rax/server.mjs";
import { createSurfaceControls } from "../src/surface-controls.mjs";

const seconds = Number(process.argv[2] || 2);
const scales = process.argv.length > 3 ? process.argv.slice(3).map(Number) : [1, 2];
assert.ok(Number.isInteger(seconds) && seconds >= 1 && seconds <= 10);
assert.ok(scales.every(scale => scale >= 0.5 && scale <= 3));
const dir = await mkdtemp(join(tmpdir(), "aesel-rax-sample-"));
const handle = "sample";
const session = { signedIn: true, handle, token: async () => handle };
let app, browser;
try {
  app = createRaxServer({
    guests: true, stateDir: dir, listHandles: async () => [handle], resolveHandleColors: async () => null,
    verifyIdentity: async token => token === handle ? { handle, sub: "sample-local" } : null,
    builderToken: "", askAudio: null, pairDeviceClientId: "", gibKey: "", devLog: "",
  });
  await app.ready;
  app.server.listen(0, "127.0.0.1");
  await once(app.server, "listening");
  const host = "127.0.0.1:" + app.server.address().port;
  class LocalSocket extends WebSocket {
    constructor() { super("ws://" + host + "/agent"); }
  }
  browser = await chromium.launch({ ...(existsSync("/Applications/Google Chrome.app") && {channel:"chrome"}), headless:true });
  for (const deviceScaleFactor of scales) {
    const context = await browser.newContext({ viewport: { width: 720, height: 450 }, deviceScaleFactor, serviceWorkers: "block" });
    const controls = createSurfaceControls({ session, WebSocketImpl: LocalSocket });
    try {
      await context.route("**/*", route => new URL(route.request().url()).host === host ? route.continue() : route.abort());
      const page = await context.newPage();
      const errors = [];
      page.on("pageerror", error => errors.push(error.message));
      await page.addInitScript(value => { window.acTOKEN = value; }, handle);
      await page.goto("http://" + host + "/");
      // The renderer can start on the guest connection before sign-in finishes.
      await page.waitForFunction(handle => {
        const current=window.rax?.state();
        return current?.connected && current.you?.handle===handle && document.querySelector("#game")?.raxStats?.backend;
      }, handle, {timeout:20000});
      const run = extra => controls.run("ac_surface", { surface: "rax", action: "sample", seconds, scene: "rax", ...extra });
      const stale = await run({revision:"0000000000000000000000000000000000000000",waitSeconds:2});
      assert.match(stale.error || "", /revision/, JSON.stringify(stale));
      const result = await run();
      assert.ok(result.frames > 0 && result.draws > 0, JSON.stringify(result));
      assert.equal(result.revision, stale.observed.revision);
      assert.equal(result.dpr, deviceScaleFactor);
      const again=await run({focused:result.focused});
      assert.equal(again.before?.drawFps,result.drawFps,JSON.stringify(again));
      assert.equal(again.before?.revision,result.revision);
      assert.equal(await page.evaluate(() => window.devicePixelRatio), deviceScaleFactor);
      assert.deepEqual(errors, []);
      console.log(JSON.stringify(result));
    } finally {
      controls.close();
      await context.close();
    }
  }
} finally {
  await browser?.close();
  await app?.close();
  await rm(dir, { recursive: true, force: true });
}
