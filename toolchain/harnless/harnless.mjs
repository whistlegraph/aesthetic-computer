#!/usr/bin/env node
// harnless, 2026.12.06
// Boots every AC piece in production, one fresh headless Chrome context each,
// and writes down what happened: errors, whether it painted, where it ended up.
// Each piece runs once per mode (by default: piece factory on, then off), so a
// run reads as a comparison and a piece that fails both ways is not news.
//
// Run it on poorslice, not on a laptop that is in use (see the memory note
// "no local headless chrome, use poorslice"):
//   node harnless.mjs run  --list pieces.txt --out run.jsonl [--jobs 4] [--modes on,off] [--only a,b]  (see README.md)
//   node harnless.mjs run  --only ff,hw --revisit 3 --watch 'Sculpture No' --out revisit.jsonl
//     (one page, each piece entered 3× from the prompt; --watch keeps matching console lines per visit)
//   node harnless.mjs diff run.jsonl
// AC_ROOT names a checkout with puppeteer in node_modules (default: this repo).

import { createRequire } from "node:module";
import { readFileSync, appendFileSync, existsSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const ROOT = process.env.AC_ROOT || join(here, "../..");
const ORIGIN = process.env.HARNLESS_ORIGIN || "https://aesthetic.computer";
const CHROME = "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";

const [cmd, ...rest] = process.argv.slice(2);
const flag = (name, fallback) => {
  const i = rest.indexOf("--" + name);
  return i >= 0 ? rest[i + 1] : fallback;
};

// 🎚️ What each mode sets before the page's first script runs.
const MODES = {
  on: () => localStorage.removeItem("ac-piece-factory"),
  off: () => localStorage.setItem("ac-piece-factory", "off"),
};

// 👂 Installed in the page before boot: watch the disk worker's messages for
// the piece booting and painting.
function listen() {
  const h = (window.__harnless = { booted: null, paints: 0, firstPaint: null, start: performance.now() });
  const Base = window.Worker;
  window.Worker = class extends Base {
    constructor(...args) {
      super(...args);
      this.addEventListener("message", (e) => {
        const type = e.data?.type;
        if (type === "disk-loaded-and-booted") h.booted ??= performance.now() - h.start;
        else if (type === "piece-paint-ready") {
          h.paints += 1;
          h.firstPaint ??= performance.now() - h.start;
        }
      });
    }
  };
}

// Messages that say something went wrong, from the page or the disk worker.
const BAD = /error|failure|failed|uncaught|🏭|not a function|undefined|cannot|exception/i;
const NOISE = /favicon|net::ERR_ABORTED|Failed to load resource|ResizeObserver|third-party cookie|preload/i;

async function runOne(browser, piece, mode) {
  const context = await browser.createBrowserContext();
  const page = await context.newPage();
  const notes = [];
  const watched = (page.__watched = []); // Console lines that match --watch, taken per visit.
  const note = (kind, text) => {
    text = String(text).replace(/\s+/g, " ").slice(0, 300);
    if (!NOISE.test(text) && notes.length < 40) notes.push(kind + ": " + text);
  };
  page.on("pageerror", (e) => {
    const at = String(e?.stack || "").split("\n").find((l) => /^\s*at /.test(l))?.trim().replace(/https:\/\/[^/]+/, "");
    note("pageerror", (e.message || e) + (at ? " — " + at : ""));
  });
  // (An Error logged to the console reads "JSHandle@error" in `text()`: ask for its message.)
  const said = async (m) => {
    const parts = await Promise.all(
      m.args().map((a) => a.evaluate((v) => (v instanceof Error ? v.message : typeof v === "object" ? JSON.stringify(v) : String(v))).catch(() => null))
    );
    return parts.every((x) => x === null) ? m.text() : parts.filter((x) => x !== null).join(" ");
  };
  page.on("console", async (m) => {
    const t = m.text();
    if (WATCH && WATCH.test(t)) watched.push(t.replace(/%c/g, "").split(/\s+(?:background|color):|\n/)[0].trim().slice(0, 120));
    if (m.type() === "error" || (m.type() === "warn" && BAD.test(t)) || t.includes("🏭")) note(m.type(), t.includes("JSHandle@") ? await said(m) : t);
  });
  page.on("workercreated", (w) => {
    w.on?.("console", (m) => {
      const t = m.text();
      if (m.type() === "error" || BAD.test(t) && m.type() === "warn" || t.includes("🏭")) note("worker " + m.type(), t);
    });
  });
  await page.setViewport({ width: 800, height: 600 });
  await page.evaluateOnNewDocument(MODES[mode]);
  await page.evaluateOnNewDocument(listen);
  const row = { piece, mode, at: new Date().toISOString() };
  const t0 = Date.now();
  if (REVISIT > 0) {
    await revisit(page, piece, row);
    row.ms = Date.now() - t0;
    row.notes = notes;
    await context.close().catch(() => {});
    return row;
  }
  try {
    await page.goto(`${ORIGIN}/${piece}`, { waitUntil: "domcontentloaded", timeout: 30000 });
    // Up to 12 s for ten painted frames.
    await page
      .waitForFunction(() => window.__harnless?.paints >= 10, { timeout: 12000, polling: 200 })
      .catch(() => {});
    // Touch it once and press a key, so act and sim run with input.
    await page.mouse.click(400, 300).catch(() => {});
    await page.keyboard.press("KeyA").catch(() => {});
    await new Promise((r) => setTimeout(r, 1500));
    const h = await page.evaluate(() => window.__harnless).catch(() => null);
    Object.assign(row, {
      booted: h?.booted != null ? Math.round(h.booted) : null,
      firstPaint: h?.firstPaint != null ? Math.round(h.firstPaint) : null,
      paints: h?.paints ?? 0,
      path: new URL(page.url()).pathname,
    });
  } catch (error) {
    row.fatal = String(error.message || error).slice(0, 200);
  }
  row.ms = Date.now() - t0;
  row.notes = notes;
  await context.close().catch(() => {});
  return row;
}

// 🔁 Enter a piece from the prompt again and again in one page. Only a second
// visit in the same disk worker reuses what the first one loaded (the piece
// factory, the module cache), so a sweep of cold boots never tests that.
// Records each visit's path, so a piece that picks a random address
// (`ff` → `freaky-flowers~97`) shows whether it still picks a new one.
const REVISIT = Number(flag("revisit", 0));
// A pattern for console lines worth keeping per visit, e.g. a random pick the piece logs.
const WATCH = flag("watch") ? new RegExp(flag("watch")) : null;
async function revisit(page, piece, row) {
  const painted = () => page.evaluate(() => window.__harnless?.paints || 0).catch(() => 0);
  const settle = async (want) => {
    const from = await painted();
    await page
      .waitForFunction((n) => (window.__harnless?.paints || 0) >= n, { timeout: 10000, polling: 150 }, from + want)
      .catch(() => {});
  };
  row.visits = [];
  try {
    await page.goto(`${ORIGIN}/prompt`, { waitUntil: "domcontentloaded", timeout: 30000 });
    await page.waitForFunction(() => window.__harnless?.paints >= 10, { timeout: 15000, polling: 200 }).catch(() => {});
    for (let i = 0; i < REVISIT; i += 1) {
      // The prompt takes keys only once it has drawn a while after coming back: typing
      // sooner drops the first letters (`laklok` arrives as `aklok`).
      await settle(15);
      await new Promise((r) => setTimeout(r, 400));
      // Tap only when the prompt's text box lacks focus: a tap on a focused prompt eats the next key.
      if ((await page.evaluate(() => document.activeElement?.tagName).catch(() => null)) !== "TEXTAREA") {
        await page.mouse.click(60, 200).catch(() => {});
        await new Promise((r) => setTimeout(r, 600));
      }
      await page.keyboard.type(piece, { delay: 30 });
      await new Promise((r) => setTimeout(r, 150));
      await page.keyboard.press("Enter");
      await page.waitForFunction((p) => location.pathname !== "/prompt" && location.pathname !== "/", { timeout: 10000, polling: 100 }, piece).catch(() => {});
      const before = await painted();
      await settle(20);
      const visit = { path: new URL(page.url()).pathname, paints: (await painted()) - before };
      if (WATCH) visit.said = page.__watched.splice(0);
      row.visits.push(visit);
      await page.keyboard.press("Escape");
      await page.waitForFunction(() => location.pathname === "/prompt" || location.pathname === "/", { timeout: 8000, polling: 100 }).catch(() => {});
      if (!/^\/(prompt)?$/.test(new URL(page.url()).pathname)) {
        visit.stuck = true; // (Escape did not leave: go back to the prompt the long way.)
        await page.goto(`${ORIGIN}/prompt`, { waitUntil: "domcontentloaded", timeout: 30000 });
      }
      await settle(5);
    }
  } catch (error) {
    row.fatal = String(error.message || error).slice(0, 200);
  }
  row.path = row.visits.at(-1)?.path;
  row.paints = Math.min(...row.visits.map((v) => v.paints), Infinity);
  if (!isFinite(row.paints)) row.paints = 0;
}

async function run() {
  const require = createRequire(join(ROOT, "package.json"));
  const puppeteer = require("puppeteer");
  const listFile = flag("list");
  const out = flag("out", "harnless.jsonl");
  const jobs = Number(flag("jobs", 4));
  const modes = flag("modes", "on,off").split(",");
  let pieces = flag("only")?.split(",") ||
    (listFile ? readFileSync(listFile, "utf8").split(/\s+/).filter(Boolean) : []);
  if (!pieces.length) throw new Error("No pieces: give --list FILE or --only a,b");
  // Resume: skip what the output file already has.
  const done = new Set(
    existsSync(out)
      ? readFileSync(out, "utf8").trim().split("\n").filter(Boolean).map((l) => {
          const r = JSON.parse(l);
          return r.piece + " " + r.mode;
        })
      : []
  );
  const queue = pieces.flatMap((p) => modes.map((m) => [p, m])).filter(([p, m]) => !done.has(p + " " + m));
  console.log(`harnless: ${queue.length} runs (${pieces.length} pieces × ${modes.join("/")}), ${jobs} at a time → ${out}`);
  const launch = () =>
    puppeteer.launch({
      headless: "new",
      executablePath: existsSync(CHROME) ? CHROME : undefined,
      args: ["--mute-audio", "--autoplay-policy=no-user-gesture-required", "--use-fake-ui-for-media-stream",
        "--use-fake-device-for-media-stream", "--enable-unsafe-webgpu", "--ignore-gpu-blocklist"],
    });
  let browser = await launch(), count = 0;
  const started = Date.now();
  const worker = async () => {
    while (queue.length) {
      const [piece, mode] = queue.shift();
      let row;
      try {
        row = await runOne(browser, piece, mode);
      } catch (error) {
        row = { piece, mode, fatal: "harness: " + String(error.message || error).slice(0, 200), notes: [] };
        if (!browser.connected) browser = await launch(); // (A crashed browser is restarted, once per crash.)
      }
      appendFileSync(out, JSON.stringify(row) + "\n");
      count += 1;
      const flagged = row.fatal || row.notes.length || !row.paints;
      console.log(`${String(count).padStart(4)} ${mode.padEnd(3)} ${piece.padEnd(24)} ${String(row.paints ?? "-").padStart(3)}p ${row.firstPaint ?? "-"}ms ${row.path ?? ""}${flagged ? "  ⚠ " + (row.fatal || row.notes[0] || "no paint").slice(0, 90) : ""}`);
    }
  };
  await Promise.all(Array.from({ length: jobs }, worker));
  await browser.close();
  console.log(`harnless: done in ${Math.round((Date.now() - started) / 1000)} s`);
}

// 🔍 Compare modes piece by piece: what one mode shows that the other does not.
function diff() {
  const file = rest[0] || "harnless.jsonl";
  const rows = readFileSync(file, "utf8").trim().split("\n").map((l) => JSON.parse(l));
  const by = new Map();
  for (const r of rows) (by.get(r.piece) || by.set(r.piece, {}).get(r.piece))[r.mode] = r;
  const norm = (n) => n.replace(/blob:[^\s)]+/g, "blob").replace(/\d+/g, "#");
  const painted = (r) => r && !r.fatal && r.paints > 0;
  const worse = [], fellBack = [], both = [];
  for (const [piece, m] of by) {
    const { on, off } = m;
    if (!on || !off) continue;
    if (on.notes.some((n) => n.includes("🏭"))) fellBack.push(piece);
    const onlyOn = on.notes.map(norm).filter((n) => !off.notes.map(norm).includes(n) && !n.includes("🏭"));
    const lost = painted(off) && !painted(on);
    // A random number in the address (`/freaky-flowers~97`, `/nopaint:2704773607`) is the piece working.
    const shape = (p) => String(p).replace(/([~:])\d+/g, "$1#");
    const moved = shape(on.path) !== shape(off.path);
    if (lost || onlyOn.length || moved || (on.fatal && !off.fatal))
      worse.push({ piece, lost, moved: moved ? `${off.path} → ${on.path}` : undefined, paints: `${off.paints}→${on.paints}`, onlyOn: onlyOn.slice(0, 3), fatal: on.fatal });
    if (!painted(on) && !painted(off)) both.push(piece);
  }
  const pairs = [...by.values()].filter((m) => m.on && m.off).length;
  console.log(`${pairs} pieces run both ways · ${worse.length} look different with the factory on · ${fellBack.length} fell back to the old load · ${both.length} paint neither way\n`);
  for (const w of worse) console.log(JSON.stringify(w));
  if (fellBack.length) console.log("\nfell back:", fellBack.join(" "));
  if (both.length) console.log("\npaint neither way:", both.join(" "));
  // 🔁 Revisits: each visit should paint, and a random address should change between visits.
  const revisited = rows.filter((r) => r.visits?.length);
  if (revisited.length) {
    console.log("\nrevisits (mode piece: path×paints per visit):");
    for (const r of revisited) {
      const paths = r.visits.map((v) => v.path), random = paths.some((p) => /[~:]\d+/.test(p));
      const fresh = random ? new Set(paths).size === paths.length : true;
      const ok = r.visits.every((v) => v.paints > 0 && !v.stuck) && fresh;
      console.log(`${ok ? "  " : "⚠ "}${r.mode.padEnd(3)} ${r.piece}: ${r.visits.map((v) => `${v.path}×${v.paints}${v.stuck ? "(stuck)" : ""}${v.said?.length ? " [" + v.said.join(" | ") + "]" : ""}`).join("  ")}${random && !fresh ? "  ← random address repeated" : ""}`);
    }
  }
}

if (cmd === "run") await run();
else if (cmd === "diff") diff();
else console.log("harnless run --list FILE --out FILE [--jobs 4] [--modes on,off] [--only a,b]\nharnless diff FILE");
