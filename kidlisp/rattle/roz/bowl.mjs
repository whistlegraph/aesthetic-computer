// Local Rax browser fixture. Nothing is written to the game's source or state.
import { once } from "node:events";
import { mkdtemp, readFile, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { chromium } from "playwright";
import { createRaxServer } from "../../../rax/server.mjs";

export async function runBowl(bytes, launch, screenshot) {
  const files = new Map();
  const root = new URL("../../../", import.meta.url);
  for (const name of [
    "kidlisp/rattle/roz/bowl-page.mjs", "kidlisp/rattle/roz/tables.mjs",
    "kidlisp/graph/roz-assets.mjs",
  ]) files.set("/" + name, await readFile(new URL(name, root)));
  files.set("/system/public/aesthetic.computer/lib/graph.mjs", 'export * from "/ac/lib/graph.mjs";');
  const stateDir = await mkdtemp(join(tmpdir(), "roz-bowl-"));
  const app = createRaxServer({ stateDir, guests: false, listHandles: async () => [] });
  let browser;
  try {
    await app.ready;
    app.server.listen(0, "127.0.0.1");
    await once(app.server, "listening");
    const origin = "http://127.0.0.1:" + app.server.address().port;
    browser = await chromium.launch(launch);
    const results = {};
    for (const mode of ["verify", "cpu", "gpu"]) {
      const page = await browser.newPage({ viewport: { width: 1100, height: 700 } });
      const errors = [];
      page.on("pageerror", e => errors.push(e.message));
      page.on("console", m => {
        if (/validation error|error while parsing WGSL|shader.*failed/i.test(m.text())) errors.push(m.text().slice(0, 500));
      });
      await page.route("**/*", route => {
        const url = new URL(route.request().url());
        if (url.origin !== origin) return route.abort();
        const path = url.pathname;
        if (path === "/client.mjs") return route.fulfill({
          contentType: "application/javascript", body: 'import "/kidlisp/rattle/roz/bowl-page.mjs";',
        });
        if (path === "/fused.bin") return route.fulfill({ contentType: "application/octet-stream", body: bytes });
        if (files.has(path)) return route.fulfill({
          contentType: path.endsWith(".wgsl") ? "text/plain" : "application/javascript", body: files.get(path),
        });
        return route.continue();
      });
      await page.addInitScript(m => { window.mode = m; }, mode);
      await page.goto(origin + "/?grain=0&lens=0&fovea=0");
      try {
        await page.waitForFunction(() => window.bowlTest);
        await page.evaluate(() => window.bowlTest.bounce());
        if (mode === "verify" && screenshot) await page.screenshot({ path: screenshot });
        results[mode] = await page.evaluate(() => window.bowlTest.finish());
      } catch (error) {
        throw new Error(errors[0] || error.message, { cause: error });
      } finally {
        await page.close();
      }
      if (errors.length) throw new Error(errors[0]);
    }
    return results;
  } finally {
    await browser?.close();
    await app.close();
    await rm(stateDir, { recursive: true, force: true });
  }
}
