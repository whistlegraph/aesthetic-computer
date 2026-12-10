#!/usr/bin/env node
// masthead.mjs — Aesel's header and slogan, said once and broadcast.
//
// system/public/aesel/masthead.json is the source, served as
// https://aesel.app/masthead.json. The TUI reads that address when it opens,
// so a change made there reaches every terminal without a release. This script
// carries the same file into the page: its tab title, description, og tags, the
// <h1> and the slogan under it, and the link-preview card (og.jpg).
//
// node bin/masthead.mjs          stamp the page and draw the card
// node bin/masthead.mjs --check  exit 1 when the page disagrees with the file
//
// masthead.json:
//   title   the wordmark ("Ae5el")
//   sup     the small word after it ("tui")
//   spoken  what a screen reader says for the two ("Aesel TUI")
//   slogan  one sentence, with its own punctuation; a * in it is a footnote mark
//   asterisk  where the * leads (an https address; on aesel.app the page jumps there)
//   ink     { title, sup }: purple or pink, the two inks site and TUI share
//   spelled the sup and spoken spelled out: { sup: "terminal user interface",
//           spoken }. The page's h1 says them in place of sup and spoken; the
//           TUI and the installer keep the pink sup and write spelled.sup
//           after it in gray.
//
// On the page each 5 in the wordmark is drawn as a lowercase-height 5, the
// Pixel face's s with its top squared off, so "Ae5el" reads as one word.

import { readFileSync, writeFileSync, existsSync } from "node:fs";
import { spawnSync } from "node:child_process";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const repo = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const site = join(repo, "system/public/aesel");
const pageFile = join(site, "index.html");
const mastheadFile = join(site, "masthead.json");
export const INKS = ["purple", "pink"];

export function readMasthead(text) {
  const m = JSON.parse(text);
  for (const key of ["title", "sup", "spoken", "slogan"]) {
    if (typeof m[key] !== "string" || !m[key].trim()) throw new Error(`masthead.json needs a "${key}"`);
  }
  if (m.slogan.includes("*") && !/^https:\/\/\S+$/.test(m.asterisk || "")) throw new Error('masthead.json: a * in the slogan needs an "asterisk" address');
  for (const key of ["title", "sup"]) {
    if (!INKS.includes(m.ink?.[key])) throw new Error(`masthead.json ink.${key} must be ${INKS.join(" or ")}`);
  }
  for (const key of ["sup", "spoken"]) {
    if (m.spelled?.[key] !== undefined && (typeof m.spelled[key] !== "string" || !m.spelled[key].trim())) throw new Error(`masthead.json spelled.${key} must be words`);
  }
  return m;
}

// An address on aesel.app itself is written as its #part, so the page jumps rather than reloads.
const here = (url) => url.replace(/^https:\/\/aesel\.app\/(?=#)/, "");
const html = (s) => s.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;").replace(/"/g, "&quot;");

// The Pixel face's 5 stands as tall as its capitals. This one is its s (6 × 8
// of the face's 16-unit em, on the baseline) with the top squared off:
//   ######  #.....  #.....  #####.  .....#  .....#  #....#  .####.
// drawn in the text's own colour, 8 units wide like every glyph of the face.
// Keep the bowl on the baseline. The cap and stem share a two-row travel.
const FIVE = [
  '<svg class="s5" viewBox="0 0 8 8" aria-hidden="true">',
  '<path d="M1 3h4v1H1zM5 4h1v3H5zM0 6h1v1H0zM1 7h4v1H1z"/>',
  '<path class="s5-square" d="M0 3h1v1H0z"/>',
  '<path class="s5-stem" d="M0 1h1v2H0z"/>',
  '<g class="s5-cap"><path d="M1 0h4v1H1z"/>',
  '<path class="s5-square" d="M0 0h1v1H0zM5 0h1v1H5z"/>',
  '<path class="s5-round" opacity="0" d="M5 1h1v1H5z"/></g></svg>',
].join("");
const wordmark = (title) => html(title).replace(/5/g, FIVE);

// Each line the masthead owns, matched below the page's installer comment only.
export function lines(m) {
  return [
    // The tab reads as the page opens: "Ae5el tui — Make and host MIMEs easily, for free!"
    [/<title>[^<]*<\/title>/, `<title>${html(`${m.title} ${m.sup} — ${m.slogan}`)}</title>`],
    [/<meta property="og:title" content="[^"]*">/, `<meta property="og:title" content="${html(`${m.title} ${m.sup}`)}">`],
    [/<meta name="description" content="[^"]*">/, `<meta name="description" content="${html(m.slogan)}">`],
    [/<meta property="og:description" content="[^"]*">/, `<meta property="og:description" content="${html(m.slogan)}">`],
    [/<meta property="og:image:alt" content="[^"]*">/, `<meta property="og:image:alt" content="${html(`${m.spoken}: ${m.slogan}`)}">`],
    [/<h1 [^>]*>.*<\/h1>/, `<h1 aria-label="${html(m.spelled?.spoken || m.spoken)}" class="ink-${m.ink.title}">${wordmark(m.title)}<sup class="ink-${m.ink.sup}">${html(m.spelled?.sup || m.sup)}</sup></h1>`],
    [/<p class="slogan">.*<\/p>/, `<p class="slogan"><b>${html(m.slogan).replace("*", `<a class="asterisk" href="${html(here(m.asterisk || ""))}" title="What is free">*</a>`)}</b></p>`],
  ];
}

export function stamp(page, m) {
  const at = page.search(/<!doctype html>/i);
  if (at < 0) throw new Error("aesel.app's page has no <!doctype html>");
  let body = page.slice(at);
  for (const [pattern, line] of lines(m)) {
    if (!pattern.test(body)) throw new Error(`the page has no line matching ${pattern}`);
    body = body.replace(pattern, line);
  }
  return page.slice(0, at) + body;
}

// The link-preview card, 1200 × 630: the wordmark, the slogan and the install
// line on the left, the donkey at his easel on the right. Drawn on a Mac, with
// the page's own Pixel face, Georgia and Menlo.
const FONTS = {
  pixel: join(site, "pixel.woff"),
  serif: "/System/Library/Fonts/Supplemental/Georgia Bold.ttf",
  mono: "/System/Library/Fonts/Menlo.ttc",
};
const INK = { purple: "#79568b", pink: "#ac437f", text: "#221b2b", ribbon: "#e2cdea", paper: "#fdeada" };

export function drawCard(m, out = join(site, "og.jpg")) {
  const missing = Object.values(FONTS).filter((f) => !existsSync(f));
  if (missing.length) return `card skipped: no ${missing.join(", ")}`;
  const say = (s) => s.replace(/%/g, "%%").replace(/^@/, "\\@");
  // Unifont glyphs are half as wide as the point size, so the sup sits just past the title.
  const titleWidth = [...m.title].length * 80;
  const install = "curl -fsSL https://aesel.app | sh";
  const args = [
    "-size", "1200x630", `xc:${INK.paper}`,
    // The art, its left edge faded into the paper.
    "(", join(site, "mime/javascript.webp"), "-resize", "600x600",
    "(", "-size", "600x600", "xc:white", "(", "-size", "600x110", "gradient:white-black", "-rotate", "90", ")", "-composite", ")",
    "-alpha", "off", "-compose", "CopyOpacity", "-composite", ")",
    "-compose", "Over", "-geometry", "+600+15", "-composite",
    // The left column, stacked, then centred on the card's height.
    "(", "-background", "none",
    "(", "-size", `${titleWidth + 80}x172`, "xc:none", "+antialias", "-font", FONTS.pixel,
    "-fill", INK[m.ink.title], "-pointsize", "160", "-annotate", "+0+160", say(m.title),
    "-fill", INK[m.ink.sup], "-pointsize", "48", "-annotate", `+${titleWidth - 6}+56`, say(m.sup), "-antialias", ")",
    "-size", "1x22", "xc:none",
    "(", "-size", "530x", "-font", FONTS.serif, "-pointsize", "44", "-interline-spacing", "4", "-fill", INK.text, `caption:${say(m.slogan)}`, ")",
    "-size", "1x34", "xc:none",
    "(", "-size", "470x58", "xc:none", "-fill", INK.ribbon, "-stroke", INK.purple, "-strokewidth", "2",
    "-draw", "roundrectangle 1,1 468,56 8,8", "-stroke", "none",
    "-font", FONTS.mono, "-fill", INK.text, "-pointsize", "22", "-annotate", "+18+37", install, ")",
    "-gravity", "West", "-append", ")",
    "-gravity", "West", "-geometry", "+64+0", "-composite",
    "-quality", "88", out,
  ];
  const r = spawnSync("magick", args, { encoding: "utf8" });
  if (r.error) return `card skipped: ${r.error.message}`;
  if (r.status !== 0) throw new Error(`magick failed: ${r.stderr}`);
  return `card ${out.replace(repo + "/", "")}`;
}

if (import.meta.url === `file://${process.argv[1]}`) {
  const m = readMasthead(readFileSync(mastheadFile, "utf8"));
  const page = readFileSync(pageFile, "utf8");
  const next = stamp(page, m);
  if (process.argv.includes("--check")) {
    if (next !== page) {
      console.error("aesel.app's page disagrees with masthead.json: run node aesel/bin/masthead.mjs");
      process.exit(1);
    }
    console.log("aesel.app's page matches masthead.json");
  } else {
    if (next !== page) writeFileSync(pageFile, next);
    console.log(next === page ? "page already matches masthead.json" : "page stamped from masthead.json");
    console.log(drawCard(m));
  }
}
