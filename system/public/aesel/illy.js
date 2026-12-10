// illy.js — aesel.app's illustrations, finished in the browser.
//
// Each <img data-illy> is redrawn through Canvas 2D and given back as its own
// picture. It is set in a margin of its own paper, and that margin frays out
// into the page, so the drawing always shows whole and never stops at a
// rectangle. Its paper takes the page's colour.
//
// Every illy comes in two drawings: the day one on cream paper (name.webp)
// and a night one on dark paper (name-dark.webp), generated beside it. The
// night page shows the night drawing, and the two swap when the system moves
// between day and night. A picture with no night drawing yet shows its day
// one at night as it is.
//
// The slides beside Install change picture every few seconds: each new one is
// finished as it arrives. The <img> keeps its alt text and layout throughout.

const night = matchMedia("(prefers-color-scheme: dark)");
const LARGEST = 560; // px on a side: twice the largest the art is shown
const MARGIN = 0.085; // of paper added on each side, for the edge to fray into

// --- reading the page and the paper -----------------------------------------
const rgb = (css) => (css.match(/\d+(\.\d+)?/g) || []).slice(0, 3).map(Number);
const pageColour = () => rgb(getComputedStyle(document.body).backgroundColor);

// The paper is the median colour of a thin ring at the picture's edge.
function paperOf(px, w, h) {
  const ring = [[], [], []];
  const take = (x, y) => { const i = (y * w + x) * 4; for (let c = 0; c < 3; c++) ring[c].push(px[i + c]); };
  for (let d = 0; d < 4; d++) {
    for (let x = 0; x < w; x += 3) { take(x, d); take(x, h - 1 - d); }
    for (let y = 0; y < h; y += 3) { take(d, y); take(w - 1 - d, y); }
  }
  return ring.map((v) => v.sort((a, b) => a - b)[v.length >> 1]);
}

// --- the paper becomes the page -------------------------------------------
// A light paper is the drawing's white point, so every colour scales toward
// the page's; a dark paper is its black point, so every colour shifts up from
// the page's toward white. Either way the pencil keeps its weight.
function tint(px, paper, page) {
  const maps = paper.map((p, c) => {
    const q = page[c], map = new Uint8ClampedArray(256);
    for (let v = 0; v < 256; v++) map[v] = p >= 128 ? (v * q) / Math.max(1, p) : q + ((v - p) * (255 - q)) / Math.max(1, 255 - p);
    return map;
  });
  for (let i = 0; i < px.length; i += 4) for (let c = 0; c < 3; c++) px[i + c] = maps[c][px[i + c]];
}

// --- the frayed edge ---------------------------------------------------------
// Value noise at two scales moves the fade in and out along the edge: the
// coarse one makes the torn shape, the fine one the fibres.
const hash = (x, y, s) => {
  let t = Math.imul(x, 374761393) ^ Math.imul(y, 668265263) ^ Math.imul(s, 2147483647);
  t = Math.imul(t ^ (t >>> 13), 1274126177);
  return ((t ^ (t >>> 16)) >>> 0) / 4294967295;
};
function noise(x, y, s) {
  const xi = Math.floor(x), yi = Math.floor(y), u = x - xi, v = y - yi;
  const su = u * u * (3 - 2 * u), sv = v * v * (3 - 2 * v);
  const a = hash(xi, yi, s), b = hash(xi + 1, yi, s), c = hash(xi, yi + 1, s), d = hash(xi + 1, yi + 1, s);
  return a + (b - a) * su + (c - a) * sv + (a - b - c + d) * su * sv;
}
function fray(px, w, h, s) {
  const reach = Math.min(w, h) * 0.06; // inside the paper margin, which is a little wider
  for (let y = 0; y < h; y++) {
    for (let x = 0; x < w; x++) {
      const edge = Math.min(x, y, w - 1 - x, h - 1 - y);
      if (edge > reach) continue;
      const torn = noise(x / (reach * 1.1), y / (reach * 1.1), s) * 0.65 + noise(x / (reach * 0.18), y / (reach * 0.18), s + 1) * 0.35;
      const t = Math.min(1, Math.max(0, (edge - torn * reach * 0.8) / (reach * 0.35)));
      px[(y * w + x) * 4 + 3] *= t * t * (3 - 2 * t);
    }
  }
}
// Each picture frays its own way, but the same way every time it is drawn.
const seedOf = (text) => [...text].reduce((s, ch) => (Math.imul(s, 31) + ch.charCodeAt(0)) | 0, 7);

// --- finishing a picture -----------------------------------------------------
// A finished picture is kept per source and per day or night, so the slides
// are drawn once each and a theme change back is instant.
const finishedCache = new Map(); // "night|/mime/lua.webp" → Promise<blob URL or null>
const sourceOf = new Map(); // blob URL → the picture it was made from

// The night drawing sits beside the day one: /mime/lua.webp → /mime/lua-dark.webp.
const nightOf = (source) => source.replace(/(\.\w+)(\?.*)?$/, "-dark$1$2");

async function load(source) {
  const pic = new Image();
  pic.src = source;
  await pic.decode();
  return pic;
}

async function render(source, dark) {
  let pic, ours = true;
  try { pic = await load(dark ? nightOf(source) : source); } catch {
    if (!dark) return null;
    try { pic = await load(source); ours = false; } catch { return null; } // no night drawing yet: the day one, as it is
  }
  const scale = Math.min(1, LARGEST / Math.max(pic.naturalWidth, pic.naturalHeight));
  const iw = Math.round(pic.naturalWidth * scale), ih = Math.round(pic.naturalHeight * scale);
  // The picture is set in a margin of its own paper, and only the margin
  // frays, so the drawing always shows whole, even where it meets the edge.
  const pad = Math.round(Math.max(iw, ih) * MARGIN), w = iw + 2 * pad, h = ih + 2 * pad;
  const canvas = Object.assign(document.createElement("canvas"), { width: w, height: h });
  const ctx = canvas.getContext("2d", { willReadFrequently: true });
  ctx.drawImage(pic, pad, pad, iw, ih);
  let paper;
  try { paper = paperOf(ctx.getImageData(pad, pad, iw, ih).data, iw, ih); } catch { return null; } // a picture from elsewhere stays as it is
  ctx.globalCompositeOperation = "destination-over";
  ctx.fillStyle = `rgb(${paper.join(",")})`;
  ctx.fillRect(0, 0, w, h);
  ctx.globalCompositeOperation = "source-over";
  const frame = ctx.getImageData(0, 0, w, h), px = frame.data;
  if (ours) tint(px, paper, pageColour());
  fray(px, w, h, seedOf(source.replace(/^.*\//, "")));
  ctx.putImageData(frame, 0, 0);
  const blob = await new Promise((done) => canvas.toBlob(done, "image/png"));
  if (!blob) return null;
  const url = URL.createObjectURL(blob);
  sourceOf.set(url, source);
  return url;
}

// The finished picture for a source, in the current appearance. The slides
// ask for it before they swap, so a new slide never shows its raw paper.
export function finished(source) {
  const dark = night.matches, key = `${dark ? "night" : "day"}|${source}`;
  if (!finishedCache.has(key)) finishedCache.set(key, render(source, dark).catch(() => null));
  return finishedCache.get(key);
}
globalThis.aeselIlly = finished;

// What an img stands for: its own src, or the source of a finished picture.
const wanted = (img) => sourceOf.get(img.src) || img.src;

async function show(img, source) {
  const url = await finished(source);
  if (url && wanted(img) === source && img.src !== url) img.src = url;
  img.dataset.illyDone = ""; // shown either way, finished or not
}

function watch(img) {
  img.addEventListener("load", () => { if (!sourceOf.has(img.src)) show(img, img.src); });
  if (img.complete && img.naturalWidth) show(img, img.src);
  else img.addEventListener("error", () => { img.dataset.illyDone = ""; }, { once: true });
}

document.documentElement.classList.add("illy");
const all = () => document.querySelectorAll("img[data-illy]");
for (const img of all()) watch(img);
night.addEventListener("change", () => { for (const img of all()) show(img, wanted(img)); });

// The steps, for checking a picture by hand in the console.
export { paperOf, tint, fray };
