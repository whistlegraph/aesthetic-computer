// Load each piece people go to, in each browser they use, against production.
// Every load is marked as automation so it stays out of the audience counts.
import { chromium, webkit, firefox, devices } from "playwright";
import { PNG } from "pngjs";
import { mkdirSync, writeFileSync } from "node:fs";

const ORIGIN = process.env.ORIGIN || "https://aesthetic.computer";
const OUT = process.env.OUT || "/work/out";
const PIECES = (process.env.PIECES || "").split(",").filter(Boolean);
const ONLY = (process.env.PROFILES || "").split(",").filter(Boolean);
const WAIT = Number(process.env.WAIT || 30000);
mkdirSync(`${OUT}/shots`, { recursive: true });

const desktop = { viewport: { width: 1440, height: 900 }, deviceScaleFactor: 2 };
const PROFILES = [
  { name: "chrome-desktop", engine: chromium, options: desktop },
  { name: "android-phone", engine: chromium, options: devices["Galaxy S24"] || devices["Galaxy S9+"] },
  { name: "iphone-safari", engine: webkit, options: devices["iPhone 15"] || devices["iPhone 14"] },
  { name: "safari-desktop", engine: webkit, options: desktop },
  { name: "firefox-desktop", engine: firefox, options: { viewport: desktop.viewport } },
].filter((p) => !ONLY.length || ONLY.includes(p.name));

// How many different colours a screenshot holds, on a coarse grid.
function colours(buffer) {
  const png = PNG.sync.read(buffer);
  const seen = new Set();
  const stepX = Math.max(1, Math.floor(png.width / 64)), stepY = Math.max(1, Math.floor(png.height / 64));
  for (let y = 0; y < png.height; y += stepY)
    for (let x = 0; x < png.width; x += stepX) {
      const i = (png.width * y + x) << 2;
      seen.add((png.data[i] >> 3) + "," + (png.data[i + 1] >> 3) + "," + (png.data[i + 2] >> 3));
    }
  return seen.size;
}

async function visit(browser, profile, piece) {
  const context = await browser.newContext({ ...profile.options, serviceWorkers: "block" });
  await context.addInitScript(() => { window.acAutomation = true; });
  const page = await context.newPage();
  const r = { profile: profile.name, piece, phases: [], errors: [], pageErrors: [], bad: [], failed: [] };
  const started = Date.now();
  let done;
  const completed = new Promise((resolve) => (done = resolve));
  page.on("console", (m) => { if (m.type() === "error") r.errors.push(m.text().slice(0, 240)); });
  page.on("pageerror", (e) => r.pageErrors.push(String(e.message || e).slice(0, 240)));
  page.on("requestfailed", (q) => {
    const why = q.failure()?.errorText || "";
    if (!/abort|cancel/i.test(why)) r.failed.push(`${why} ${q.url().slice(0, 140)}`);
  });
  page.on("response", (s) => { if (s.status() >= 400) r.bad.push(`${s.status()} ${s.url().slice(0, 140)}`); });
  page.on("request", (q) => {
    if (!q.url().includes("/api/boot-log")) return;
    try {
      const body = JSON.parse(q.postData() || "{}");
      if (!r.phases.includes(body.phase)) r.phases.push(body.phase);
      if (body.phase === "error") r.bootError = JSON.stringify(body.data?.error || "").slice(0, 300);
      if (body.phase === "complete") { r.completeMs = Date.now() - started; done(); }
    } catch {}
  });
  try {
    const response = await page.goto(`${ORIGIN}/${piece}`, { waitUntil: "domcontentloaded", timeout: WAIT });
    r.status = response?.status();
    await Promise.race([completed, page.waitForTimeout(WAIT)]);
    r.completed = r.completeMs !== undefined;
    await page.waitForTimeout(r.completed ? 3500 : 1000);
    const shot = await page.screenshot({ type: "png" });
    r.colours = colours(shot);
    r.shot = `shots/${profile.name}__${piece.replace(/[^a-z0-9_@$-]/gi, "_")}.png`;
    writeFileSync(`${OUT}/${r.shot}`, shot);
    r.url = page.url().replace(ORIGIN, "");
    r.title = (await page.title()).slice(0, 80);
  } catch (error) {
    r.crash = String(error.message || error).split("\n")[0].slice(0, 240);
  }
  await context.close().catch(() => {});
  return r;
}

const results = [];
await Promise.all(PROFILES.map(async (profile) => {
  let browser = await profile.engine.launch();
  for (const piece of PIECES) {
    let r;
    try { r = await visit(browser, profile, piece); }
    catch (error) {
      r = { profile: profile.name, piece, crash: String(error.message || error).slice(0, 200) };
      await browser.close().catch(() => {});
      browser = await profile.engine.launch();
    }
    results.push(r);
    console.log(`${r.profile.padEnd(16)} ${piece.padEnd(18)} ${r.crash ? "CRASH " + r.crash : (r.completed ? `ok ${r.completeMs}ms` : "NO COMPLETE") + ` colours=${r.colours} pageErr=${r.pageErrors.length} conErr=${r.errors.length} bad=${r.bad.length}`}`);
    writeFileSync(`${OUT}/results.json`, JSON.stringify(results, null, 1));
  }
  await browser.close().catch(() => {});
}));
console.log("DONE", results.length);
