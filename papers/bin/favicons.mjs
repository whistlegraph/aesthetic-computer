#!/usr/bin/env node
// favicons.mjs — fetch site favicons into the mill's shared badge shelf.
//
// A paper that names a web address shows that site's own mark beside it
// (see ac-paper-badges.sty and the "Site badges" section of papers/SCORE.md).
// This tool fetches the mark each site serves and stores it as a 256 x 256
// PNG at papers/favicons/<host>.png, so every paper draws the same file.
//
//   node papers/bin/favicons.mjs laklok.com rax.ac        # fetch these
//   node papers/bin/favicons.mjs --network                # every host in network.json
//   node papers/bin/favicons.mjs --network --force        # refetch what is already there
//   node papers/bin/favicons.mjs --list                   # what the shelf holds
//
// It sends a plain GET for the page and the icon and nothing else. Converting
// needs ImageMagick (`magick`) on the PATH; SVG marks also want `rsvg-convert`.

import { execFileSync } from "node:child_process";
import { existsSync, mkdirSync, mkdtempSync, readFileSync, readdirSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const HERE = dirname(fileURLToPath(import.meta.url));
const SHELF = join(HERE, "..", "favicons");
const NETWORK = join(HERE, "..", "..", "system", "public", "network.json");
const SIZE = 256;
const UA = "ac-papers-favicons/1";

const args = process.argv.slice(2);
const flag = (name) => args.includes(`--${name}`);
const hosts = args.filter((a) => !a.startsWith("--"));

if (flag("list")) {
  const have = existsSync(SHELF) ? readdirSync(SHELF).filter((f) => f.endsWith(".png")) : [];
  for (const f of have.sort()) console.log(f.replace(/\.png$/, ""));
  process.exit(0);
}

if (flag("network")) {
  const net = JSON.parse(readFileSync(NETWORK, "utf8"));
  for (const p of net.properties) hosts.push(new URL(p.url).host);
}

if (hosts.length === 0) {
  console.error("Name one or more hosts, or pass --network.");
  process.exit(1);
}

mkdirSync(SHELF, { recursive: true });

async function get(url) {
  const res = await fetch(url, { headers: { "user-agent": UA }, redirect: "follow", signal: AbortSignal.timeout(15000) });
  if (!res.ok) throw new Error(`${res.status} ${url}`);
  return res;
}

// Every <link rel="...icon..."> on the page, largest declared size first.
function iconLinks(html, base) {
  const found = [];
  for (const tag of html.match(/<link\b[^>]*>/gi) || []) {
    const rel = /rel\s*=\s*["']?([^"'>]+)/i.exec(tag)?.[1]?.toLowerCase() || "";
    if (!rel.includes("icon")) continue;
    const href = /href\s*=\s*["']([^"']+)["']/i.exec(tag)?.[1];
    if (!href || href.startsWith("data:")) continue;
    const size = Number(/sizes\s*=\s*["']?(\d+)/i.exec(tag)?.[1] || 0);
    const svg = /\.svg(\?|$)/i.test(href) || /image\/svg/i.test(tag);
    // An SVG scales to anything; an apple-touch-icon is usually 180.
    const weight = svg ? 1000 : size || (rel.includes("apple") ? 180 : 32);
    try { found.push({ url: new URL(href, base).href, weight }); } catch {}
  }
  return found.sort((a, b) => b.weight - a.weight);
}

function toPng(bytes, kind, out) {
  const dir = mkdtempSync(join(tmpdir(), "favicon-"));
  try {
    const src = join(dir, `in.${kind}`);
    writeFileSync(src, bytes);
    if (kind === "svg") {
      try {
        execFileSync("rsvg-convert", ["-w", String(SIZE), "-h", String(SIZE), "-o", out, src], { stdio: "pipe" });
        return;
      } catch {}
    }
    // An .ico holds several sizes; take the largest frame. Small pixel marks
    // are scaled without smoothing so they stay crisp in print.
    const frames = execFileSync("magick", ["identify", "-format", "%w %s\n", src], { encoding: "utf8" })
      .trim().split("\n").map((l) => l.split(" ").map(Number));
    const [width, index] = frames.sort((a, b) => b[0] - a[0])[0];
    const filter = width <= 64 ? "point" : "lanczos";
    execFileSync("magick", ["-background", "none", `${src}[${index}]`, "-filter", filter,
      "-resize", `${SIZE}x${SIZE}`, "-gravity", "center", "-extent", `${SIZE}x${SIZE}`, `PNG32:${out}`], { stdio: "pipe" });
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

function kindOf(url, type, bytes) {
  if (/svg/i.test(type) || /\.svg(\?|$)/i.test(url) || bytes.subarray(0, 256).toString().includes("<svg")) return "svg";
  if (bytes[0] === 0x89 && bytes[1] === 0x50) return "png";
  if (bytes[0] === 0xff && bytes[1] === 0xd8) return "jpg";
  if (bytes.subarray(0, 4).toString() === "RIFF") return "webp";
  if (bytes.subarray(0, 3).toString() === "GIF") return "gif";
  return "ico";
}

async function fetchOne(host) {
  const out = join(SHELF, `${host}.png`);
  if (existsSync(out) && !flag("force")) return { host, status: "kept" };
  const base = `https://${host}/`;
  let candidates = [];
  try {
    const page = await get(base);
    // A host that forwards to someone else's site (an app store, say) would
    // hand back that site's mark. Report it missing so a person supplies one.
    const landed = new URL(page.url).host.replace(/^www\./, "");
    if (landed !== host.replace(/^www\./, "")) return { host, status: "missing", from: `forwards to ${landed}` };
    candidates = iconLinks(await page.text(), page.url);
  } catch {}
  candidates.push({ url: new URL("/favicon.ico", base).href }, { url: new URL("/favicon.png", base).href });
  for (const c of candidates) {
    try {
      const res = await get(c.url);
      const bytes = Buffer.from(await res.arrayBuffer());
      if (bytes.length < 64) continue;
      const type = res.headers.get("content-type") || "";
      if (/text\/html/i.test(type)) continue;
      toPng(bytes, kindOf(c.url, type, bytes), out);
      return { host, status: "fetched", from: c.url };
    } catch {}
  }
  return { host, status: "missing" };
}

let missing = 0;
for (const host of [...new Set(hosts)]) {
  const r = await fetchOne(host);
  if (r.status === "missing") missing++;
  console.log(`${r.status.padEnd(8)} ${r.host}${r.from ? `  <- ${r.from}` : ""}`);
}
process.exit(missing ? 2 : 0);
