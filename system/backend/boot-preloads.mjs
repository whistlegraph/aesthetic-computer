// Boot preloads — what the shell tells the browser to fetch before boot.mjs
// has even run.
//
// The modulepreload list used to be typed by hand and had drifted: it named
// lib/disk.mjs (169 KB gzipped, only ever imported dynamically by the
// no-worker fallback) and missed the ~30 modules bios imports two to five
// levels down, so a cold boot paid four sequential round trips for them.
// This walks the static import graph from the entry modules instead, once
// per process (a deploy restarts lith), so the list is exactly the graph.
//
// It also names the current worker bundle so the shell can start that
// download at parse time rather than after bios has evaluated and fetched
// the manifest itself.

import { promises as fs } from "fs";
import path from "path";
import { createHash } from "node:crypto";
import { fileURLToPath } from "url";
import { parse } from "../public/aesthetic.computer/lib/es-module-lexer.asm.mjs";

const ROOT = fileURLToPath(new URL("../public/aesthetic.computer/", import.meta.url));
const ENTRIES = ["boot.mjs", "bios.mjs", "lib/parse.mjs"];
// Dynamically imported by boot.mjs for the dev WebSocket loader only.
const SKIP = new Set(["module-loader.mjs"]);

let preloadPromise = null;

async function walk(entries) {
  const seen = new Set();
  const order = [];
  const queue = [...entries];
  while (queue.length) {
    const rel = queue.shift();
    // The browser keys modules by their full URL. A version belongs on the
    // preload, but not on the filename we read to discover its next imports.
    const file = rel.split(/[?#]/, 1)[0];
    if (seen.has(rel) || SKIP.has(file)) continue;
    seen.add(rel);
    let imports;
    try {
      const text = await fs.readFile(path.join(ROOT, file), "utf8");
      order.push(rel);
      [imports] = parse(text);
    } catch {
      continue; // A missing or unparseable file must not discard the rest.
    }
    // Include static re-exports, never examples in comments or import().
    for (const { d, n: spec } of imports) {
      if (d !== -1 || !spec?.startsWith(".")) continue;
      const next = path.posix.normalize(path.posix.join(path.posix.dirname(file), spec));
      if (!/^[\w@./-]+\.m?js(?:\?v=[\w.-]+)?$/.test(next) || next.startsWith("..")) continue;
      if (!seen.has(next)) queue.push(next);
    }
  }
  // The entries themselves are script tags or imported by name already;
  // preloading them is harmless but bios first keeps the biggest file at
  // the head of the queue.
  return order;
}

export function bootPreloads() {
  if (!preloadPromise) preloadPromise = walk(ENTRIES).catch(() => []);
  return preloadPromise;
}

// A worker has its own module map. Send the room's static dependencies to
// that worker, not to the page's modulepreload list. The piece itself still
// goes through the normal source loader and gets fresh state on each visit.
let roomImports;
export async function pieceImports(slug) {
  if (slug !== "laklok" && slug !== "laer-klokken") return [];
  roomImports ??= walk(["disks/laklok.mjs"]).then((paths) => paths.slice(1)).catch(() => []);
  return roomImports;
}

// The landing piece's own source, so the shell can start that fetch at
// parse time too. Built-in .mjs pieces only: a plain name that exists under
// disks/. User (@handle) and $code pieces keep the worker's own path.
const pieceUrlCache = new Map();
export async function builtinPieceUrl(slug) {
  if (typeof slug !== "string" || !/^[a-z0-9][a-z0-9_-]*$/i.test(slug)) return null;
  if (pieceUrlCache.has(slug)) return pieceUrlCache.get(slug);
  let url = null;
  try {
    const file = path.join(ROOT, "disks", `${slug}.mjs`);
    if (slug === "prompt") {
      const hash = createHash("sha256").update(await fs.readFile(file)).digest("hex").slice(0, 12);
      url = `/aesthetic.computer/disks/prompt.mjs?v=${hash}`;
    } else {
      await fs.access(file);
      url = `/aesthetic.computer/disks/${slug}.mjs`;
    }
  } catch {}
  pieceUrlCache.set(slug, url);
  return url;
}

let manifestCache = { at: 0, filename: null };
export async function workerBundleFilename() {
  const now = Date.now();
  if (now - manifestCache.at < 10_000) return manifestCache.filename;
  let filename = null;
  try {
    const raw = await fs.readFile(path.join(ROOT, "lib/disk-worker-manifest.json"), "utf8");
    const name = JSON.parse(raw)?.filename;
    if (/^disk\.worker\.[a-f0-9]{12}\.mjs$/.test(name || "")) filename = name;
  } catch {}
  manifestCache = { at: now, filename };
  return filename;
}
