// spell-ink, 26.12.28
// The spelling games, drawn the way AC Toons are (lib/toon.mjs): an even ink
// line with round ends, flat colour inside it, and fat letters from the
// toons' own alphabet. It all goes on the `hd()` layer, at the screen's own
// resolution, laid out in the units a one-button stage counts in (onebut-art
// `stage`), so a tap is found the same way it is drawn.

import { glow } from "./games.mjs?v=910cc5a42406";
import { stage } from "./onebut-art.mjs?v=0c3806a49cd8";
import { measure, strokes, wrap } from "./toon-letters.mjs?v=035f63ff37f9";

const { abs, ceil, cos, exp, floor, max, min, sin, PI } = Math;
// The toons' palette.
export const INK = "#191835", MILK = "#fffef4", PAPER = "#fff6df", GOLD = "#ffdc31", ORANGE = "#ff953d", RED = "#ff4054";
export const PINK = "#ff90b0", HOT = "#ff3fa4", SKY = "#9be9ff", MINT = "#88dfbf", LILAC = "#b79bf0", LEAF = "#37b24d";
const faces = [PINK, SKY, GOLD, MINT, LILAC, ORANGE], party = [GOLD, HOT, SKY, MINT, ORANGE, LILAC];
const DESK = "#ffcb91", GRAIN = "#e9a566", MAW = "#5b1030";
const now = () => performance.now();
const hash = (n) => abs(sin(n * 127.1 + 3.7) * 43758.5453) % 1;

// 🖼️ The frame to draw on: the stage's measures, the layer's pen `g`, and
// the weight of the line. A preview has no layer, and gets a canvas the
// size of the screen that `frame` copies down to it.
let spare;
const kept = { quake: -1e9, gaze: null, glad: -1e9, fx: [] };
export function page($) {
  const st = stage($), { width: px, height: py } = $.screen;
  $.wipe?.(255, 246, 223);
  let g = $.hd?.()?.ctx;
  if (!g) {
    if (!spare || spare.canvas.width !== px || spare.canvas.height !== py) spare = new OffscreenCanvas(px, py).getContext("2d", { willReadFrequently: true });
    g = spare;
    g.setTransform(1, 0, 0, 1, 0, 0);
    st.flush = () => $.screen.pixels.set(g.getImageData(0, 0, px, py).data);
  }
  g.globalAlpha = 1;
  g.lineCap = g.lineJoin = "round";
  g.setLineDash([]);
  const shook = (now() - kept.quake) / 1000; // A wrong tap rattles the page.
  if (shook < 0.3) g.translate(sin(shook * 80) * 1.4 * st.s * (1 - shook / 0.3), 0);
  return Object.assign(st, { g, px, py, line: max(1.5, st.s * 0.85) });
}

const fill = (g, color) => ((g.fillStyle = color), g.fill());
const pen = (g, color, width) => ((g.strokeStyle = color), (g.lineWidth = width), g.stroke());
const ring = (g, x, y, rx, ry = rx, turn = 0) => (g.beginPath(), g.ellipse(x, y, max(0, rx), max(0, ry), turn, 0, 2 * PI));
const box = (g, x, y, w, h, r) => (g.beginPath(), g.roundRect(x, y, w, h, r));

// ✍️ Words in the toons' letters, their middle at `x, y` and `size` tall. A
// `fat` word is colour inside ink, a colour a letter (`colors`, or one for
// each letter by `tint(n)`); a plain one is the line alone. `jolt(n)` knocks
// letter `n` about: [dx, dy, turn].
export function write(g, text, x, y, size, { color = INK, colors, tint, fat = !!(colors || tint), weight = 0.16, jolt } = {}) {
  const list = strokes(String(text), x, y + size / 2, size, { align: "center", track: fat ? 1.14 : 1, jolt });
  for (const layer of fat ? [0, 1] : [1]) for (const { n, pts, round } of list) {
    g.beginPath();
    g.moveTo(pts[0][0], pts[0][1]);
    if (round) {
      for (let i = 1; i < pts.length - 1; i++) g.quadraticCurveTo(pts[i][0], pts[i][1], (pts[i][0] + pts[i + 1][0]) / 2, (pts[i][1] + pts[i + 1][1]) / 2);
      g.lineTo(pts.at(-1)[0], pts.at(-1)[1]);
    } else for (let i = 1; i < pts.length; i++) g.lineTo(pts[i][0], pts[i][1]);
    pen(g, !fat ? color : !layer ? INK : tint ? tint(n) : colors ? colors[n % colors.length] : color, fat ? size * (layer ? 0.2 : 0.36) : size * weight);
  }
}
const span = (text, size, fat = true) => measure(String(text), size) * (fat ? 1.14 : 1);
// The largest setting of `text` in `wide` by `high`: its size and rows.
function setting(text, wide, high, most) {
  for (let size = most; size > 5; size *= 0.92) {
    const rows = wrap(text, size, wide / 1.14);
    if (rows.every((row) => span(row, size) <= wide) && rows.length * size * 1.5 <= high) return { size, rows };
  }
  return { size: 5, rows: [text] };
}

// 📄 The page of a notebook, with what its owner drew in the corners, and the desk it lies on.
export function paper(st, b = 0) {
  const { g, px, py, s, floor: f, line } = st, low = f * s;
  g.fillStyle = PAPER;
  g.fillRect(-9 * s, -9 * s, px + 18 * s, py + 18 * s);
  g.globalAlpha = 0.75;
  g.beginPath();
  for (let y = 9 * s; y < low; y += 7 * s) g.moveTo(-9 * s, y), g.lineTo(px + 9 * s, y);
  pen(g, "#a9c9ee", max(1, s * 0.4));
  g.beginPath();
  g.moveTo(9.5 * s, -9 * s);
  g.lineTo(9.5 * s, low);
  pen(g, "#ff9aa8", max(1, s * 0.4));
  g.globalAlpha = 1;
  for (let y = 16 * s; y < low - 6 * s; y += 24 * s) ring(g, 4.5 * s, y, 1.7 * s), fill(g, "#eadcc2"), pen(g, INK, line * 0.5);
  // Pencilled in: a sun with a face, a spiral, a heart. They turn with the beat.
  g.globalAlpha = 0.2;
  const sx = px - 13 * s, sy = 21 * s;
  for (let i = 0; i < 10; i++) {
    const a = (i / 10) * 2 * PI + b * 0.12, far = 6.5 + (floor(b + i) % 2);
    g.beginPath(), g.moveTo(sx + cos(a) * 5 * s, sy + sin(a) * 5 * s), g.lineTo(sx + cos(a) * far * s, sy + sin(a) * far * s), pen(g, INK, line * 0.8);
  }
  ring(g, sx, sy, 3.8 * s), pen(g, INK, line * 0.8);
  for (const d of [-1, 1]) ring(g, sx + d * 1.3 * s, sy - 0.8 * s, 0.35 * s), pen(g, INK, line * 0.8);
  g.beginPath(), g.arc(sx, sy + 0.3 * s, 1.8 * s, 0.15 * PI, 0.85 * PI), pen(g, INK, line * 0.7);
  g.beginPath();
  for (let i = 0; i < 44; i++) {
    const a = i * 0.4 + b * 0.25, far = i * 0.13 * s;
    g.lineTo(16 * s + cos(a) * far, low - 9 * s + sin(a) * far);
  }
  pen(g, INK, line * 0.7);
  heart(g, 17 * s, 26 * s, 3 * s), pen(g, INK, line * 0.7);
  g.globalAlpha = 1;
  g.fillStyle = DESK;
  g.fillRect(-9 * s, low, px + 18 * s, py - low + 9 * s);
  g.fillStyle = "#ffe0b8";
  g.fillRect(-9 * s, low, px + 18 * s, 1.6 * s);
  for (let i = 0; i < 9; i++) {
    const x = hash(i) * px, y = low + (5 + hash(i + 30) * max(1, st.H - f - 10)) * s;
    g.beginPath(), g.moveTo(x, y), g.lineTo(x + (6 + (i % 3) * 4) * s, y), pen(g, GRAIN, s * 0.7);
  }
  g.beginPath(), g.moveTo(-9 * s, low), g.lineTo(px + 9 * s, low), pen(g, INK, line);
}
function heart(g, x, y, r) {
  g.beginPath();
  g.moveTo(x, y + r);
  g.bezierCurveTo(x - r * 1.9, y - r * 0.2, x - r * 0.8, y - r * 1.5, x, y - r * 0.45);
  g.bezierCurveTo(x + r * 0.8, y - r * 1.5, x + r * 1.9, y - r * 0.2, x, y + r);
  g.closePath();
}
// What is left to lose, in the top right corner.
export function hearts(st, left, of) {
  const { g, s, px, line } = st;
  for (let i = 0; i < of; i++) heart(g, px - (6 + i * 7.5) * s, 6 * s, 2.7 * s), fill(g, i < left ? RED : "rgba(25,24,53,0.1)"), pen(g, INK, line * 0.75);
}

// 🐛 Dot the bookworm, up out of the apple at `x, y`. Dot watches the last
// place that was tapped, and hops for a letter that was right.
export function dot(st, x, y, { look = "open", wave = 0 } = {}) {
  const { g, s: u, line } = st, t = now(), hop = max(0, 1 - (t - kept.glad) / 350);
  const X = x * u, Y = (y - 4 * sin(hop * PI) - (look === "joy" ? 3 * abs(sin(wave * PI)) : 0)) * u;
  ring(g, x * u, y * u + 0.6 * u, 10 * u, 1.5 * u), fill(g, "rgba(25,24,53,0.16)");
  g.beginPath();
  g.moveTo(X, Y - 15.5 * u);
  g.bezierCurveTo(X + 13 * u, Y - 21 * u, X + 14 * u, Y, X + 3 * u, Y);
  g.quadraticCurveTo(X, Y - 1.6 * u, X - 3 * u, Y);
  g.bezierCurveTo(X - 14 * u, Y, X - 13 * u, Y - 21 * u, X, Y - 15.5 * u);
  g.closePath(), fill(g, RED), pen(g, INK, line);
  ring(g, X - 5.5 * u, Y - 11 * u, 2.2 * u, 3.2 * u, 0.5), fill(g, "rgba(255,255,255,0.55)");
  g.beginPath(), g.moveTo(X - 1 * u, Y - 15.5 * u), g.quadraticCurveTo(X - 1.5 * u, Y - 18 * u, X - 3.5 * u, Y - 19.5 * u), pen(g, INK, line * 1.2);
  g.beginPath(), g.moveTo(X - 3.5 * u, Y - 19 * u), g.quadraticCurveTo(X - 9 * u, Y - 24 * u, X - 11.5 * u, Y - 19 * u);
  g.quadraticCurveTo(X - 7 * u, Y - 16 * u, X - 3.5 * u, Y - 19 * u), g.closePath(), fill(g, LEAF), pen(g, INK, line);
  // The worm: a tube of green inside the line, up out of a hole.
  ring(g, X + 3 * u, Y - 14.5 * u, 3.6 * u, 1.5 * u), fill(g, MAW);
  const bob = sin(wave * PI) * (look === "joy" ? 2 : 1) * u, lean = sin(wave * PI / 2) * 1.3 * u - (look === "dizzy" ? 2 * u : 0);
  const hx = X + 3.5 * u + lean, hy = Y - 26 * u - bob + (look === "dizzy" ? 3 * u : 0);
  for (const [color, width] of [[INK, 5.6 * u + 2 * line], ["#6fd27e", 5.6 * u]]) {
    g.beginPath(), g.moveTo(X + 3 * u, Y - 14.5 * u), g.quadraticCurveTo(X + 2 * u, Y - 20 * u, hx, hy), pen(g, color, width);
  }
  ring(g, hx, hy, 6.4 * u), fill(g, "#6fd27e"), pen(g, INK, line);
  ring(g, hx - 2.4 * u, hy - 3.4 * u, 1.6 * u, 0.9 * u, -0.5), fill(g, "rgba(255,255,255,0.5)");
  // Round glasses, and behind them eyes that go where the finger went.
  const aim = kept.gaze && t - kept.gaze.at < 1600 ? kept.gaze : { x: hx - 30 * u, y: hy + 6 * u };
  const far = Math.hypot(aim.x - hx, aim.y - hy) || 1, gx = ((aim.x - hx) / far) * 0.9 * u, gy = ((aim.y - hy) / far) * 0.9 * u;
  g.beginPath(), g.moveTo(hx - 0.8 * u, hy - 0.8 * u), g.lineTo(hx + 0.8 * u, hy - 0.8 * u), pen(g, INK, line * 0.8);
  for (const d of [-1, 1]) {
    const ex = hx + d * 3 * u, ey = hy - 0.6 * u;
    ring(g, ex, ey, 2.5 * u), fill(g, MILK), pen(g, INK, line * 0.8);
    if (look === "joy") g.beginPath(), g.arc(ex, ey + 0.6 * u, 1.3 * u, 1.15 * PI, 1.85 * PI), pen(g, INK, line * 0.8);
    else if (look === "dizzy") {
      g.beginPath();
      for (const [ax, ay, bx, by] of [[-1, -1, 1, 1], [1, -1, -1, 1]]) g.moveTo(ex + ax * u, ey + ay * u), g.lineTo(ex + bx * u, ey + by * u);
      pen(g, INK, line * 0.7);
    } else ring(g, ex + gx, ey + gy, (floor(wave * 2) % 9 === 8 ? 0.3 : 1) * u), fill(g, INK);
  }
  for (const d of [-1, 1]) ring(g, hx + d * 4.6 * u, hy + 2.4 * u, 1.1 * u, 0.7 * u), fill(g, "rgba(255,144,176,0.8)");
  if (look === "joy") g.beginPath(), g.arc(hx, hy + 2.6 * u, 2 * u, 0, PI), g.closePath(), fill(g, MAW), pen(g, INK, line * 0.7);
  else if (look === "dizzy") ring(g, hx, hy + 3.6 * u, 1.1 * u, 0.9 * u), fill(g, MAW), pen(g, INK, line * 0.7);
  else g.beginPath(), g.arc(hx, hy + 2.4 * u, 1.7 * u, 0.15 * PI, 0.85 * PI), pen(g, INK, line * 0.8);
}

// The page, the desk, and Dot at the right of it, glad or sorry with the round.
export function scene(st, r) {
  paper(st, r.beat);
  dot(st, st.W - 13, st.floor, { look: r.result === "win" ? "joy" : r.result === "lose" ? "dizzy" : "open", wave: r.beat });
}

// 🧱 A letter block on `b` ({ x, y, w, h } in units). `tint` picks its
// colour, or `face` gives it; `slot` draws the dashed place a block goes.
// `turn` leans it, `pop` is the beats since it was tapped (it springs),
// `lift` raises it and `fade` thins it.
export function block(st, ch, b, { tint = 0, face, slot = false, lift = 0, glow: lit = false, turn = 0, pop = -1, fade = 1 } = {}) {
  const { g, s, line } = st, w = b.w * s, h = b.h * s, r = min(w, h) * 0.22;
  const spring = pop >= 0 ? 1 + 0.3 * exp(-pop * 4.5) * cos(pop * 13) : 1;
  g.save();
  g.translate((b.x + b.w / 2) * s, (b.y + b.h / 2 - lift) * s);
  g.rotate(turn);
  g.scale(spring, 2 - spring);
  g.globalAlpha = fade;
  if (slot) {
    box(g, -w / 2, -h / 2, w, h, r), fill(g, lit ? "rgba(255,220,49,0.5)" : "rgba(25,24,53,0.05)");
    g.setLineDash([1.8 * s, 2 * s]);
    pen(g, "rgba(25,24,53,0.45)", line * 0.8);
    g.setLineDash([]);
    if (ch) write(g, ch, 0, 0, h * 0.46, { color: "rgba(25,24,53,0.32)", weight: 0.17 });
  } else {
    const color = face || faces[tint % faces.length];
    box(g, -w / 2, -h / 2 + 1.5 * s, w, h, r), fill(g, INK), pen(g, INK, line); // It stands on its own shadow.
    box(g, -w / 2, -h / 2, w, h, r), fill(g, color), pen(g, INK, line);
    box(g, -w * 0.34, -h * 0.4, w * 0.68, h * 0.13, h * 0.065), fill(g, "rgba(255,255,255,0.5)");
    if (lit) box(g, -w / 2, -h / 2, w, h, r), fill(g, "rgba(255,255,255,0.45)");
    if (ch) write(g, ch, 0, h * 0.04, h * 0.48, { colors: [MILK] });
  }
  g.restore();
}

// A card with a word on it, `w` by `h` units, its top left at `x, y`.
// `mark` puts a tick (true) or a cross (false) on its end.
export function card(st, text, x, y, w, h, { paper: color = MILK, faint = false, mark, pop = -1, turn = 0 } = {}) {
  const { g, s, line } = st, W = w * s, H = h * s, spring = pop >= 0 ? 1 + 0.12 * exp(-pop * 4.5) * cos(pop * 13) : 1;
  g.save();
  g.translate((x + w / 2) * s, (y + h / 2) * s);
  g.rotate(turn);
  g.scale(spring, 2 - spring);
  box(g, -W / 2, -H / 2 + 1.3 * s, W, H, H * 0.3), fill(g, INK), pen(g, INK, line);
  box(g, -W / 2, -H / 2, W, H, H * 0.3), fill(g, color), pen(g, INK, line);
  const size = min(H * 0.5, (W * 0.8) / measure(String(text), 1));
  g.globalAlpha = faint ? 0.35 : 1;
  write(g, text, 0, 0, size, { weight: 0.18 });
  g.globalAlpha = 1;
  if (mark !== undefined) {
    const mx = W / 2 - H * 0.1, r = H * 0.42;
    ring(g, mx, -H * 0.3, r), fill(g, mark ? LEAF : RED), pen(g, INK, line);
    g.beginPath();
    if (mark) g.moveTo(mx - r * 0.45, -H * 0.3), g.lineTo(mx - r * 0.1, -H * 0.3 + r * 0.38), g.lineTo(mx + r * 0.5, -H * 0.3 - r * 0.36);
    else for (const d of [-1, 1]) g.moveTo(mx - r * 0.38, -H * 0.3 - d * r * 0.38), g.lineTo(mx + r * 0.38, -H * 0.3 + d * r * 0.38);
    pen(g, MILK, line * 1.1);
  }
  g.restore();
}

// 💥 A tap is seen. `at` is the tap (lib/onebut-spell `tap`), `on` the block
// or card it landed on, if any, and `kind` how it went: "good", "bad", or
// "none" for a finger on the bare page. A good one throws a ring, rays and
// confetti, and its letter floats up; a bad one is crossed out and shakes
// the page.
export function pow(st, at, on, kind = "none", ch = "") {
  if (at.x === undefined && !on) return;
  const { s } = st, x = at.x ?? (on.x + on.w / 2) * s, y = at.y ?? (on.y + on.h / 2) * s, t = now();
  kept.fx.push({ x, y, kind, ch, at: t, seed: t % 97 });
  if (kept.fx.length > 12) kept.fx.shift();
  kept.gaze = { x, y, at: t };
  if (kind === "bad") kept.quake = t;
  if (kind === "good") kept.glad = t;
}
function sparks(st) {
  const { g, s, line } = st, t = now();
  kept.fx = kept.fx.filter((one) => t - one.at < 700);
  for (const { x, y, kind, ch, at, seed } of kept.fx) {
    const age = (t - at) / 1000, k = min(1, age / 0.45), out = 1 - (1 - k) ** 3;
    if (kind === "none") {
      g.globalAlpha = 0.5 * (1 - k);
      ring(g, x, y, (2 + 9 * out) * s), pen(g, INK, line * 0.8);
      g.globalAlpha = 1;
      continue;
    }
    if (kind === "bad") {
      const shake = sin(age * 70) * s * 1.2 * (1 - k), size = (5 + 3 * out) * s;
      g.globalAlpha = min(1, 2.2 * (1 - age / 0.7));
      for (const [color, width] of [[INK, line * 3], [RED, line * 1.6]]) {
        g.beginPath();
        for (const d of [-1, 1]) g.moveTo(x + shake - size, y - d * size), g.lineTo(x + shake + size, y + d * size);
        pen(g, color, width);
      }
      g.globalAlpha = 1;
      continue;
    }
    g.globalAlpha = 1 - k;
    ring(g, x, y, (5 + 19 * out) * s), pen(g, INK, line * 2.4 * (1 - k) + 0.5);
    ring(g, x, y, (3 + 15 * out) * s), pen(g, party[floor(seed) % party.length], line * 2 * (1 - k) + 0.5);
    g.globalAlpha = 1;
    for (let i = 0; i < 8; i++) { // Rays.
      const a = (i / 8) * 2 * PI + seed, from = (9 + 14 * out) * s, to = from + 6 * s * (1 - k);
      if (k < 1) g.beginPath(), g.moveTo(x + cos(a) * from, y + sin(a) * from), g.lineTo(x + cos(a) * to, y + sin(a) * to), pen(g, INK, line);
    }
    g.globalAlpha = min(1, 2.5 * (1 - age / 0.7));
    for (let i = 0; i < 7; i++) { // Confetti, thrown up and falling.
      const a = -PI / 2 + (hash(seed + i) - 0.5) * 2.6, speed = (26 + hash(seed + i * 7) * 34) * s;
      const cx = x + cos(a) * speed * age, cy = y + sin(a) * speed * age + 70 * s * age * age, turn = age * 9 * (i % 2 ? 1 : -1);
      g.save(), g.translate(cx, cy), g.rotate(turn);
      if (i % 2) box(g, -1.3 * s, -0.8 * s, 2.6 * s, 1.6 * s, 0.4 * s);
      else star(g, 1.9 * s);
      fill(g, party[(i + floor(seed)) % party.length]), pen(g, INK, line * 0.6), g.restore();
    }
    if (ch && age < 0.4) write(g, ch, x, y - (11 + 7 * out) * s, 6 * s, { colors: [party[floor(seed) % party.length]] }); // Its letter, for a moment, over the finger.
    g.globalAlpha = 1;
  }
}
function star(g, r) {
  g.beginPath();
  for (let i = 0; i < 10; i++) g.lineTo(cos((i / 10) * 2 * PI - PI / 2) * (i % 2 ? r * 0.45 : r), sin((i / 10) * 2 * PI - PI / 2) * (i % 2 ? r * 0.45 : r));
  g.closePath();
}

// Rectangles on the layer as a piece's `ink` would put them: for the win
// and loss flash every AC game wears (lib/games.mjs `glow`).
const inkOn = (g) => (...color) => {
  const [r, gr = r, b = r, a = 255] = color.flat(), boxes = { box: (x, y, w, h) => (g.fillRect(x, y, w, h), boxes) };
  g.fillStyle = `rgba(${r},${gr},${b},${a / 255})`;
  return boxes;
};

// 🎬 Over the scene: the taps, the flash, a pip for each beat left, and the
// words. On the desk is what to do, which the ad-lib voice calls out; while
// the announcer sings, its words are there in its place, each syllable
// hopping and turning gold as it is heard (`r.said`). The sky is kept for
// the word a result is told in.
export function frame(st, r, word) {
  const { g, s, px, py, H, floor: f, line } = st, b = r.beat, pop = b - floor(b) < 0.25;
  sparks(st);
  g.setTransform(g.getTransform().a, 0, 0, g.getTransform().d, 0, 0); // The words do not shake with the page.
  glow({ ink: inkOn(g), screen: { width: px, height: py } });
  const left = max(0, ceil(r.beats - max(0, b)));
  if (!r.result) for (let i = 0; i < left; i++) {
    const last = i === left - 1;
    ring(g, px / 2 - (left - 1) * 2 * s + i * 4 * s, (H - 3.5 - (last && pop ? 1 : 0)) * s, 1.3 * s), fill(g, left < 4 ? HOT : MILK), pen(g, INK, line * 0.6);
  }
  const wide = px - 8 * s, top = max(22, py * 0.1), room = max((f - 56) * s - top, py * 0.13);
  if (r.result) {
    const won = r.result === "win", text = won ? "YAY!" : "AWW", since = b - r.at, size = min(room, (wide * 0.7) / measure(text, 1) / 1.14);
    // A win's letters dance; a loss's sag, each a little further than the last.
    const jolt = (n) => (won ? [0, -size * 0.14 * (1 + sin(since * 2 * PI - n * 0.9)), sin(since * 2 * PI - n) * 0.12] : [0, min(size * 0.3, since * size * 0.12 * (1 + (n % 2))), (n - 1) * 0.07 * min(1, since)]);
    write(g, text, px / 2, top + size * 0.75, size, won ? { colors: party, jolt } : { colors: [SKY], jolt });
  }
  // 🎙️ New words on the screen are called out, once (`adlib`, in onebut).
  if (!word) r.called = null;
  else if (!r.result && word !== r.called && r.adlib?.(String(word)) !== false) r.called = word;
  const clock = r.clock.time().getTime(), sung = r.said?.sung, singing = !r.result && sung && clock < r.said.till + 250;
  const shown = singing ? sung.map(([syllable]) => syllable).join("") : r.result || !word ? "" : String(word);
  if (shown) {
    // On the desk: under the blocks, where they are laid on it.
    const deep = H - f >= 58, from = (deep ? f + 27 : f + 3) * s, till = (H - 7) * s;
    const fit = setting(shown, wide, till - from, 11 * s), words = shown.split(" ").length, heard = (clock - (r.said?.at || 0)) / 1000;
    const part = singing ? sung.flatMap(([syllable, at]) => [...syllable].map(() => heard - at)) : null; // For each letter, how long ago its syllable began.
    let before = 0, letters = 0;
    fit.rows.forEach((row, i) => {
      const first = before, start = letters, spaces = [...row].reduce((list, c, n) => (c === " " ? [...list, n] : list), []);
      const which = (n) => first + spaces.filter((at) => at < n).length; // The word a letter is in.
      write(g, row, px / 2, till - (fit.rows.length - i - 0.5) * fit.size * 1.5, fit.size, singing ? {
        tint: (n) => (part[start + n] < 0 ? MILK : part[start + n] < 0.28 ? GOLD : PINK),
        jolt: (n) => [0, part[start + n] >= 0 && part[start + n] < 0.16 ? -fit.size * 0.3 * (1 - part[start + n] / 0.16) : 0, 0],
      } : {
        colors: [r.beat < 0 ? GOLD : MILK],
        jolt: (n) => [0, pop && (r.beat < 0 || floor(r.beat) % words === which(n)) ? -fit.size * 0.18 : 0, 0], // Before the game opens the words hop together; in it, one a beat, in turn.
      });
      before += row.split(" ").length;
      letters += row.length + 1;
    });
  }
  if (r.alone && r.result) write(g, "again in a moment", px / 2, py - 5 * s, 3 * s, { weight: 0.14 });
  st.flush?.();
}
