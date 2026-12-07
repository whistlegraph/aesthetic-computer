// mirrorprint, 2025
// A printer that feeds its page up and its reflection down.
// One sweep per beat at 120 BPM on the shared clock.

const BPM = 120;
const LH = 3; // rows fed per sweep
const BG = [22, 22, 28];
const PAPER_A = [242, 238, 226];
const PAPER_B = [226, 234, 240];
const INKS = [
  [28, 28, 34],
  [214, 52, 60],
  [40, 84, 200],
  [20, 140, 100],
  [230, 140, 20],
];

let pw = 64, ph = 100, s = 3; // paper width/height in paper px, scale
let A, B; // upper page, mirrored lower page
let band, bandRow, accent = 1;
let rows = []; // pending rows (arrays of palette indexes) for this sweep
let sweep, dir = 0, revealed = 0;
let resyncAt = 0;
let kick = 0;
let headX = 0.5;
let kindIndex = 0;

function layout(screen) {
  s = Math.max(1, Math.min(8, Math.floor(Math.min(screen.width * 0.8 / 56, screen.height / 90))));
  pw = Math.max(24, Math.min(110, Math.floor((screen.width * 0.8) / s)));
  ph = Math.ceil(screen.height / 2 / s) + 2;
}

function setup({ screen, painting }) {
  layout(screen);
  A = painting(pw, ph, ({ wipe }) => wipe(...PAPER_A));
  B = painting(pw, ph, ({ wipe }) => wipe(...PAPER_B));
  band = undefined;
  rows = [];
  revealed = pw;
}

function grid(h) {
  const g = [];
  for (let y = 0; y < h; y++) g.push(new Uint8Array(pw));
  return g;
}

const R = (n) => Math.floor(Math.random() * n);

function makeText() {
  const lines = 2 + R(3);
  const g = grid(lines * 7 + 2);
  for (let l = 0; l < lines; l++) {
    const y0 = 2 + l * 7;
    let x = 3;
    const end = l === lines - 1 ? 3 + Math.floor((pw - 6) * (0.3 + Math.random() * 0.5)) : pw - 3;
    while (x < end - 3) {
      const letters = 2 + R(6);
      for (let k = 0; k < letters && x < end - 3; k++) {
        for (let cy = 0; cy < 5; cy++)
          for (let cx = 0; cx < 3; cx++)
            if (Math.random() < 0.62 || (cy === 4 && cx === 1)) g[y0 + cy][x + cx] = 1;
        x += 4;
      }
      x += 3;
    }
  }
  return g;
}

function makeBarcode() {
  const g = grid(14);
  let x = 5, on = true;
  while (x < pw - 5) {
    const w = 1 + R(3);
    if (on) for (let i = 0; i < w && x + i < pw - 5; i++) for (let y = 1; y < 13; y++) g[y][x + i] = 1;
    x += w;
    on = Math.random() < 0.5 ? !on : on;
    if (!on && Math.random() < 0.5) on = true;
  }
  return g;
}

const BAYER = [0, 8, 2, 10, 12, 4, 14, 6, 3, 11, 1, 9, 15, 7, 13, 5];

function makeGradient() {
  const g = grid(8);
  const flip = Math.random() < 0.5;
  for (let y = 0; y < 8; y++)
    for (let x = 3; x < pw - 3; x++) {
      let v = (x - 3) / (pw - 6);
      if (flip) v = 1 - v;
      if (v * 16 > BAYER[(y % 4) * 4 + (x % 4)]) g[y][x] = accent;
    }
  return g;
}

function makeChart() {
  const g = grid(20);
  let x = 4, i = 0;
  while (x + 5 < pw - 3) {
    const h = 3 + R(15);
    for (let y = 19 - h; y < 19; y++) for (let k = 0; k < 5; k++) g[y][x + k] = i % 2 ? accent : 1;
    for (let k = 0; k < 5; k++) g[19][x + k] = 1;
    x += 7;
    i++;
  }
  return g;
}

function makeStamp() {
  const r = 8 + R(3);
  const g = grid(r * 2 + 5);
  const cx = Math.floor(r + 4 + Math.random() * Math.max(1, pw - r * 2 - 8));
  const cy = r + 2;
  for (let y = 0; y < g.length; y++)
    for (let x = 0; x < pw; x++) {
      const d = Math.hypot(x - cx, y - cy);
      if ((d < r && d > r - 2) || (d < r - 4 && Math.abs(x - cx) === Math.abs(y - cy) && d > 2) || d < 1.5) g[y][x] = accent;
    }
  return g;
}

function makeRule() {
  const g = grid(5);
  for (let x = 3; x < pw - 3; x++) g[2][x] = x % 4 < 3 ? 1 : 0;
  return g;
}

const MAKERS = [makeText, makeStamp, makeText, makeBarcode, makeGradient, makeText, makeChart, makeRule];

function nextBand() {
  band = MAKERS[kindIndex % MAKERS.length]();
  kindIndex++;
  bandRow = 0;
}

function nextRow() {
  if (!band || bandRow >= band.length) nextBand();
  return band[bandRow++];
}

function setPx(buf, x, y, c) {
  const i = (y * pw + x) * 4;
  buf.pixels[i] = c[0];
  buf.pixels[i + 1] = c[1];
  buf.pixels[i + 2] = c[2];
  buf.pixels[i + 3] = 255;
}

function fillRows(buf, y0, y1, c) {
  for (let y = y0; y < y1; y++) for (let x = 0; x < pw; x++) setPx(buf, x, y, c);
}

function revealTo(n) {
  n = Math.min(pw, n);
  for (; revealed < n; revealed++) {
    const col = dir ? pw - 1 - revealed : revealed;
    for (let k = 0; k < LH; k++) {
      const v = rows[k]?.[col];
      if (!v) continue;
      const c = INKS[v] || INKS[0];
      setPx(A, col, ph - LH + k, c);
      setPx(B, col, LH - 1 - k, c);
    }
  }
}

function feed() {
  const n = LH * pw * 4;
  A.pixels.copyWithin(0, n);
  fillRows(A, ph - LH, ph, PAPER_A);
  B.pixels.copyWithin(n, 0, (ph - LH) * pw * 4);
  fillRows(B, 0, LH, PAPER_B);
  rows = [];
  for (let k = 0; k < LH; k++) rows.push(nextRow());
  revealed = 0;
}

function zip(sound, d, loud = 1) {
  sound?.synth?.({
    type: "noise-white",
    tone: d ? 3200 : 1500,
    slide: d ? 1500 : 3200,
    duration: 0.4,
    attack: 0.02,
    decay: 0.1,
    volume: 0.09 * loud,
    pan: d ? 0.3 : -0.3,
  });
  sound?.synth?.({ type: "square", tone: 120, duration: 0.03, attack: 0, decay: 0.02, volume: 0.07 * loud });
}

function boot(api) {
  api.clock.resync();
  resyncAt = api.clock.time().getTime() + 30000;
  sweep = undefined;
  setup(api);
}

function reframed(api) {
  setup(api);
}

function sim({ clock, sound }) {
  if (!A) return;
  const now = clock.time().getTime();
  if (now >= resyncAt) {
    clock.resync();
    resyncAt = now + 30000;
  }
  const beat = now * BPM / 60000;
  const k = Math.floor(beat);
  const p = beat - k;
  if (sweep === undefined) sweep = k; // join on the next beat
  if (k > sweep) {
    revealTo(pw);
    sweep = k;
    dir = k % 2;
    feed();
    zip(sound, dir);
  }
  if (rows.length) revealTo(Math.ceil(p * pw));
  headX = dir ? 1 - p : p;
  if (kick > 0) kick *= 0.9;
}

function act({ event: e, sound }) {
  if (e.is("touch")) {
    accent = 1 + (accent % (INKS.length - 1));
    band = undefined; // start a new item on the next feed
    kick = 1;
    zip(sound, dir, 1.6);
  }
}

function paint({ wipe, ink, box, paste, screen }) {
  wipe(...BG);
  if (!A) return;
  const cx = Math.floor(screen.width / 2);
  const cy = Math.floor(screen.height / 2);
  const w = pw * s;
  const x0 = cx - Math.floor(w / 2);
  const bh = 6 * s;
  const top = cy - Math.floor(bh / 2);

  // upper page grows from the slot upward, the lower one is its reflection
  paste(A, x0, top - ph * s, s);
  paste(B, x0, top + bh, s);

  // printer body
  const m = 4 * s;
  ink(52, 52, 62).box(x0 - m, top, w + m * 2, bh);
  ink(34, 34, 42).box(x0 - m, top + bh - s, w + m * 2, s);
  ink(80, 80, 94).box(x0 - m, top, w + m * 2, s);
  // slot lips
  ink(12, 12, 16).box(x0, top + bh - Math.max(1, Math.floor(s / 2)), w, Math.max(1, Math.floor(s / 2)));
  ink(12, 12, 16).box(x0, top, w, Math.max(1, Math.floor(s / 2)));

  // head
  const hw = 4 * s;
  const hx = x0 + Math.floor(headX * (w - hw));
  const c = INKS[accent];
  ink(c[0], c[1], c[2]).box(hx, top + s, hw, bh - s * 2);
  ink(255, 255, 255, 90 + Math.floor(kick * 120)).box(hx, top + s, hw, Math.max(1, s));

  // status light
  ink(60 + Math.floor(kick * 195), 220, 120).box(x0 - m + s, top + 2 * s, s, s * 2);
}

export { boot, reframed, sim, act, paint };
