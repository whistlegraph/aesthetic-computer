// illy.js — aesel.app's illustrations, finished in the browser.
//
// Each <img data-illy> is redrawn through Canvas 2D and given back as its own
// picture. Its edge frays out into the page instead of stopping at a
// rectangle, and its cream paper takes the page's colour: by day the paper is
// tinted to the page's cream, and at night the paper around the drawing is
// knocked out, so the drawing stands on the dark page. Shapes the pencil
// closes in (a white body, a canvas on an easel) keep their paper, so a white
// thing stays white at night instead of vanishing.
//
// The slides beside Install change picture every few seconds: each new one is
// finished as it arrives. Everything is redone when the system moves between
// day and night. The <img> keeps its alt text and layout throughout.

const night = matchMedia("(prefers-color-scheme: dark)");
const LARGEST = 560; // px on a side: twice the largest the art is shown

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

// --- day: the paper becomes the page ----------------------------------------
function tint(px, paper, page) {
  const k = paper.map((p, c) => page[c] / Math.max(1, p));
  for (let i = 0; i < px.length; i += 4) for (let c = 0; c < 3; c++) px[i + c] = Math.min(255, px[i + c] * k[c]);
}

// --- night: the paper around the drawing goes ------------------------------
// The open paper is what a flood fill from the edge can reach through paper:
// pixels whose difference from the paper's colour, blurred over about a
// 140th of the picture, stays under NEAR. The blur averages the grain
// away and lets the fill pass a thin line (a cable, a horizon), while a
// drawn outline is heavy enough to hold it back. Any closed island smaller than
// SPECK of the picture is grain or a stray mark, not a shape, and is opened
// too. In the open, each pixel keeps only what differs from the paper
// (colour-to-alpha), so pencil fades in proportion to its weight; inside the
// closed shapes that are left (a white body, a canvas) nothing changes.
const NEAR = 20, SPECK = 0.0015, BLUR = 1 / 140;
function knockout(px, w, h, paper, { near = NEAR, blur = BLUR } = {}) {
  const n = w * h, r = Math.max(2, Math.round(Math.min(w, h) * blur));
  // How far each pixel is from the paper, then a box blur of that.
  let diff = new Float32Array(n), tmp = new Float32Array(n);
  for (let i = 0; i < n; i++) {
    const j = i * 4;
    diff[i] = Math.max(Math.abs(px[j] - paper[0]), Math.abs(px[j + 1] - paper[1]), Math.abs(px[j + 2] - paper[2]));
  }
  for (const [from, to, along, across, step] of [[diff, tmp, w, h, 1], [tmp, diff, h, w, w]]) {
    for (let a = 0; a < across; a++) {
      const base = step === 1 ? a * w : a;
      const at = (k) => from[base + Math.min(along - 1, Math.max(0, k)) * step];
      let sum = 0;
      for (let k = -r; k <= r; k++) sum += at(k);
      for (let k = 0; k < along; k++) { to[base + k * step] = sum / (2 * r + 1); sum += at(k + r + 1) - at(k - r); }
    }
  }
  const open = new Uint8Array(n), stack = new Int32Array(n);
  let top = 0;
  const seed = (i) => { if (!open[i] && diff[i] < near) { open[i] = 1; stack[top++] = i; } };
  for (let x = 0; x < w; x++) { seed(x); seed((h - 1) * w + x); }
  for (let y = 0; y < h; y++) { seed(y * w); seed(y * w + w - 1); }
  const spread = (visit) => {
    while (top) {
      const i = stack[--top], x = i % w;
      if (x > 0) visit(i - 1);
      if (x < w - 1) visit(i + 1);
      if (i >= w) visit(i - w);
      if (i < n - w) visit(i + w);
    }
  };
  spread(seed);
  // Small closed islands open up.
  const seen = new Uint8Array(n), island = new Int32Array(n), least = n * SPECK;
  for (let i = 0; i < n; i++) {
    if (open[i] || seen[i]) continue;
    let size = 0;
    seen[i] = 1; stack[top++] = i;
    spread((k) => { if (!open[k] && !seen[k]) { seen[k] = 1; stack[top++] = k; island[size++] = k; } });
    island[size++] = i;
    if (size < least) for (let k = 0; k < size; k++) open[island[k]] = 1;
  }
  for (let i = 0; i < n; i++) {
    if (!open[i]) continue;
    const j = i * 4;
    // Only what is darker than the paper is pencil: a speck lighter than a
    // yellowish paper is grain, and would otherwise come out bright white.
    let ink = 0;
    for (let c = 0; c < 3; c++) ink = Math.max(ink, (paper[c] - px[j + c]) / Math.max(1, paper[c]));
    const shown = Math.min(1, Math.max(0, (ink - 0.07) / 0.45)); // the paper's grain → nothing
    if (shown <= 0) { px[j + 3] = 0; continue; }
    for (let c = 0; c < 3; c++) px[j + c] = Math.min(255, Math.max(0, paper[c] + (px[j + c] - paper[c]) / ink));
    px[j + 3] = Math.round(px[j + 3] * shown);
  }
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
  const reach = Math.min(w, h) * 0.08;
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

async function render(source, dark) {
  const pic = new Image();
  pic.src = source;
  try { await pic.decode(); } catch { return null; }
  const scale = Math.min(1, LARGEST / Math.max(pic.naturalWidth, pic.naturalHeight));
  const w = Math.round(pic.naturalWidth * scale), h = Math.round(pic.naturalHeight * scale);
  const canvas = Object.assign(document.createElement("canvas"), { width: w, height: h });
  const ctx = canvas.getContext("2d", { willReadFrequently: true });
  ctx.drawImage(pic, 0, 0, w, h);
  let frame;
  try { frame = ctx.getImageData(0, 0, w, h); } catch { return null; } // a picture from elsewhere stays as it is
  const px = frame.data, paper = paperOf(px, w, h);
  if (dark) knockout(px, w, h, paper);
  else tint(px, paper, pageColour());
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
export { paperOf, tint, knockout, fray };
