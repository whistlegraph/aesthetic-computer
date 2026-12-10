// Aesel the guide: sheet-source.png (gpt-image-2, 4 × 4 cells of 256 px on
// chroma green) → the pixel sprite the prompt's curtain draws.
//
// The generated art has square pixels about 8 source pixels wide, but the
// grid drifts (7–9) from cell to cell, so a fixed-pitch sample doubles or
// drops columns. Each cell's cut lines are found instead: the positions,
// 6–10 apart, that sit on the most colour edges (dynamic programming over
// the cell's edge profile, x and y apart). Each block takes the most common
// colour of its middle, the colours are gathered into one small palette,
// and every frame is set on a 32 × 32 cell with its feet on one baseline
// and its body's middle on one line.
//
// Writes:
//   system/public/aesthetic.computer/lib/aesel-guide-sprite.mjs  (palette + frames)
//   aesel/art/aesel-guide/sheet.png                              (the frames, 8×, to look at)
//
// node aesel/art/aesel-guide/compile.mjs

import { readFileSync, writeFileSync } from "node:fs";
import { decode, encode } from "../../media/picture/png.mjs";

const here = (p) => new URL(p, import.meta.url);
const img = decode(readFileSync(here("./sheet-source.png")));
if (img.width !== 1024 || img.height !== 1024) throw new Error("Expected a 4 × 4 sheet at 1024 px");
const W = img.width, D = img.data;
const at = (x, y) => { const i = (y * W + x) * 4; return [D[i], D[i + 1], D[i + 2]]; };
const isGreen = ([r, g, b]) => g > 150 && g > r + 60 && g > b + 60;

const CELL = 256, OUT = 32, BASE = 29, MID = 16; // frame size, feet row, body line
const NAMES = [
  "run0", "run1", "run2", "run3",
  "idle", "blink", "talk", "point",
  "happy", "wonder", "shy", "sleepy",
  "tuck", "leap", "laugh", "wave",
];

// 📏 Cut lines along one axis of a cell: maximise the edge strength under
// the cuts, each gap 6–10 source pixels.
function cuts(E) {
  const N = E.length, MIN = 6, MAX = 10;
  const best = new Float64Array(N).fill(-Infinity), from = new Int32Array(N).fill(-1);
  for (let x = 0; x < MAX && x < N; x++) best[x] = E[x];
  for (let x = 0; x < N; x++) {
    if (best[x] === -Infinity) continue;
    for (let g = MIN; g <= MAX && x + g < N; g++) {
      const v = best[x] + E[x + g];
      if (v > best[x + g]) { best[x + g] = v; from[x + g] = x; }
    }
  }
  let end = N - 1;
  for (let x = N - MAX; x < N; x++) if (best[x] > best[end]) end = x;
  const out = [];
  for (let x = end; x >= 0; x = from[x]) out.unshift(x);
  return out;
}

// A cell's window reaches a little past the cell, since a tall pair of ears
// can cross into the row above; the largest body found in it is the frame.
const window = (n) => {
  const cx = (n % 4) * CELL, cy = (n >> 2) * CELL;
  const x0 = Math.max(0, cx - 8), y0 = Math.max(0, cy - 40);
  return { cy, x0, y0, w: Math.min(W, cx + CELL + 8) - x0, h: Math.min(W, cy + CELL + 8) - y0 };
};

// `strong`: count only clear steps between two colours, not every shade of grain.
function edgeProfile({ x0, y0, w, h }, axis, strong) {
  const E = new Float64Array(axis ? h : w);
  for (let y = 1; y < h; y++)
    for (let x = 1; x < w; x++) {
      const a = at(x0 + x, y0 + y), b = axis ? at(x0 + x, y0 + y - 1) : at(x0 + x - 1, y0 + y);
      if (isGreen(a) && isGreen(b)) continue;
      const step = Math.abs(a[0] - b[0]) + Math.abs(a[1] - b[1]) + Math.abs(a[2] - b[2]);
      E[axis ? y : x] += strong ? (step > 90 ? 1 : 0) : step;
    }
  return E;
}

// How far a grid of block colours is from the source it was read from.
function misfit(win, xs, ys, cells) {
  let err = 0;
  for (let j = 0; j < ys.length - 1; j++)
    for (let i = 0; i < xs.length - 1; i++) {
      const c = cells[j * (xs.length - 1) + i];
      for (let y = ys[j]; y < ys[j + 1]; y += 2)
        for (let x = xs[i]; x < xs[i + 1]; x += 2) {
          const s = at(win.x0 + x, win.y0 + y);
          if (!c) { if (!isGreen(s)) err += 255; continue; }
          err += isGreen(s) ? 255 : Math.abs(s[0] - c[0]) + Math.abs(s[1] - c[1]) + Math.abs(s[2] - c[2]);
        }
    }
  return err;
}

// The most common colour in the middle half of a block (quantised to 16
// levels to find it, then averaged over the pixels in that bin); null when
// green holds most of it.
function blockColour(x0, x1, y0, y1) {
  const mx = Math.max(1, Math.floor((x1 - x0) / 4)), my = Math.max(1, Math.floor((y1 - y0) / 4));
  const bins = new Map();
  let total = 0, greens = 0;
  for (let y = y0 + my; y < y1 - my; y++)
    for (let x = x0 + mx; x < x1 - mx; x++) {
      const c = at(x, y);
      total++;
      if (isGreen(c)) { greens++; continue; }
      const key = (c[0] >> 4) << 8 | (c[1] >> 4) << 4 | (c[2] >> 4);
      const bin = bins.get(key) || { n: 0, r: 0, g: 0, b: 0 };
      bin.n++; bin.r += c[0]; bin.g += c[1]; bin.b += c[2];
      bins.set(key, bin);
    }
  if (!total || greens * 2 >= total) return null;
  let top = null;
  for (const bin of bins.values()) if (!top || bin.n > top.n) top = bin;
  return [top.r / top.n, top.g / top.n, top.b / top.n];
}

// 1. Each cell → a small grid of colours.
const grids = [];
for (let n = 0; n < 16; n++) {
  const win = window(n);
  // Two readings of the grid, each axis by itself; the one that rebuilds the source best stands.
  let pick = null;
  for (const sx of [false, true]) for (const sy of [false, true]) {
    const xs = cuts(edgeProfile(win, 0, sx)), ys = cuts(edgeProfile(win, 1, sy));
    const cells = [];
    for (let j = 0; j < ys.length - 1; j++)
      for (let i = 0; i < xs.length - 1; i++) cells.push(blockColour(win.x0 + xs[i], win.x0 + xs[i + 1], win.y0 + ys[j], win.y0 + ys[j + 1]));
    const err = misfit(win, xs, ys, cells);
    if (!pick || err < pick.err) pick = { xs, ys, cells, err };
  }
  const { xs, ys, cells } = pick;
  const w = xs.length - 1, h = ys.length - 1;
  // Where each grid row's bottom edge sits, in source pixels below the cell's top.
  const floor = ys.slice(1).map((y) => win.y0 + y - win.cy);
  grids.push({ w, h, cells, floor, pitch: (ys[h] - ys[0]) / h });
}

// 2. One palette: colours within reach of each other are one colour.
const palette = [];
const dist = (a, b) => Math.hypot(a[0] - b[0], a[1] - b[1], a[2] - b[2]);
for (const { cells } of grids)
  for (const c of cells) {
    if (!c) continue;
    let near = palette.find((p) => dist(p.c, c) < 34);
    if (!near) palette.push((near = { c: [...c], n: 0, sum: [0, 0, 0] }));
    near.n++; near.sum[0] += c[0]; near.sum[1] += c[1]; near.sum[2] += c[2];
  }
for (const p of palette) p.c = p.sum.map((v) => Math.round(v / p.n));
// Rare stray colours (a block caught on a soft edge) fold into their nearest.
// Green left on a soft edge is background, never a colour of the donkey's.
const greenish = ([r, g, b]) => g > r + 18 && g > b + 18;
const kept = palette.filter((p) => p.n >= 6 && !greenish(p.c)).sort((a, b) => b.n - a.n);
const index = (c) => {
  let best = 0, d = Infinity;
  kept.forEach((p, i) => { const e = dist(p.c, c); if (e < d) { d = e; best = i; } });
  return best + 1; // 0 is clear
};

// 3. Frames: lone specks off, feet on BASE, body's middle on MID.
const ALPHABET = ".ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789";
if (kept.length >= ALPHABET.length) throw new Error(`Palette too large: ${kept.length}`);
const frames = [];
for (const [n, { w, h, cells }] of grids.entries()) {
  const idx = cells.map((c) => (c && !greenish(c) ? index(c) : 0));
  const solid = (i, j) => i >= 0 && j >= 0 && i < w && j < h && idx[j * w + i] > 0;
  // Bodies (8-connected); keep the largest and whatever touches its box.
  const body = new Int32Array(w * h).fill(-1), boxes = [];
  for (let s = 0; s < w * h; s++) {
    if (!idx[s] || body[s] >= 0) continue;
    const id = boxes.length, b = { n: 0, x0: w, x1: -1, y0: h, y1: -1 }, stack = [s];
    body[s] = id;
    while (stack.length) {
      const q = stack.pop(), i = q % w, j = (q - i) / w;
      b.n++; b.x0 = Math.min(b.x0, i); b.x1 = Math.max(b.x1, i); b.y0 = Math.min(b.y0, j); b.y1 = Math.max(b.y1, j);
      for (let a = -1; a <= 1; a++) for (let c = -1; c <= 1; c++) {
        const k = (j + c) * w + (i + a);
        if (solid(i + a, j + c) && body[k] < 0) { body[k] = id; stack.push(k); }
      }
    }
    boxes.push(b);
  }
  const main = boxes.reduce((m, b, i) => (b.n > boxes[m].n ? i : m), 0), M = boxes[main];
  const near = (b) => b.x1 >= M.x0 - 1 && b.x0 <= M.x1 + 1 && b.y1 >= M.y0 - 1 && b.y0 <= M.y1 + 1;
  for (let s = 0; s < w * h; s++) if (idx[s] && (boxes[body[s]].n < 2 || !near(boxes[body[s]]))) idx[s] = 0;
  let minX = w, maxX = -1, minY = h, maxY = -1, sumX = 0, count = 0;
  for (let j = 0; j < h; j++)
    for (let i = 0; i < w; i++)
      if (idx[j * w + i]) {
        minX = Math.min(minX, i); maxX = Math.max(maxX, i); minY = Math.min(minY, j); maxY = Math.max(maxY, j);
        sumX += i; count++;
      }
  if (maxX < 0) throw new Error(`Empty frame ${n}`);
  const leap = NAMES[n] === "tuck" || NAMES[n] === "leap";
  // A leap keeps some of its lift: its feet sit above the line by part of what they did in the cell.
  const idleFeet = (() => { const g = grids[4]; return g.floor[Math.min(g.h - 1, g.feet ?? g.h - 1)]; })();
  grids[n].feet = maxY;
  const lift = leap ? Math.max(0, Math.round(((grids[4].floor[grids[4].feet] ?? idleFeet) - grids[n].floor[maxY]) / grids[n].pitch * 0.6)) : 0;
  const dx = MID - Math.round(sumX / count), dy = BASE - maxY - lift;
  const rows = [];
  for (let y = 0; y < OUT; y++) {
    let row = "";
    for (let x = 0; x < OUT; x++) {
      const i = x - dx, j = y - dy;
      row += ALPHABET[i >= 0 && j >= 0 && i < w && j < h ? idx[j * w + i] : 0];
    }
    rows.push(row);
  }
  if (minX + dx < 0 || maxX + dx >= OUT || minY + dy < 0) throw new Error(`Frame ${n} (${NAMES[n]}) leaves its ${OUT} px cell`);
  frames.push({ name: NAMES[n], rows, grid: `${w}×${h}`, box: { x: minX + dx, y: minY + dy, w: maxX - minX + 1, h: maxY - minY + 1 } });
}

// 4. The module.
const hex = (c) => c.map((v) => v.toString(16).padStart(2, "0")).join("");
const js = `// Aesel the guide, as pixels: ${frames.length} frames of ${OUT} × ${OUT}, facing right,
// feet on row ${BASE}. Generated by aesel/art/aesel-guide/compile.mjs from
// aesel/art/aesel-guide/sheet-source.png; do not edit by hand.
// A frame is ${OUT} rows of ${OUT} letters: "." is clear, the rest index PALETTE from "A".

export const SIZE = ${OUT};
export const BASELINE = ${BASE};
export const ALPHABET = ${JSON.stringify(ALPHABET)};
export const PALETTE = ${JSON.stringify(kept.map((p) => hex(p.c)))};
export const FRAMES = {
${frames.map((f) => `  ${f.name}: [ // ${f.grid} from the sheet; body ${f.box.w} × ${f.box.h} at ${f.box.x}, ${f.box.y}\n${f.rows.map((r) => `    "${r}",`).join("\n")}\n  ],`).join("\n")}
};
`;
writeFileSync(here("../../../system/public/aesthetic.computer/lib/aesel-guide-sprite.mjs"), js);

// 5. A contact sheet to look at: the frames 8× on the page's cream.
const S = 8, sheet = Buffer.alloc(4 * OUT * S * 4 * OUT * S * 4);
const SW = 4 * OUT * S;
frames.forEach((f, n) => {
  for (let y = 0; y < OUT * S; y++)
    for (let x = 0; x < OUT * S; x++) {
      const ch = f.rows[Math.floor(y / S)][Math.floor(x / S)];
      const k = ALPHABET.indexOf(ch);
      const line = Math.floor(y / S) === BASE + 1 || Math.floor(x / S) === MID;
      const c = k > 0 ? kept[k - 1].c : line ? [236, 222, 196] : (n + (n >> 2)) % 2 ? [250, 243, 226] : [244, 236, 216];
      const o = (((n >> 2) * OUT * S + y) * SW + (n % 4) * OUT * S + x) * 4;
      sheet[o] = c[0]; sheet[o + 1] = c[1]; sheet[o + 2] = c[2]; sheet[o + 3] = 255;
    }
});
writeFileSync(here("./sheet.png"), encode({ width: SW, height: SW, data: sheet }));
console.log(`${frames.length} frames, palette of ${kept.length}:`, frames.map((f) => `${f.name} ${f.grid}`).join(", "));
