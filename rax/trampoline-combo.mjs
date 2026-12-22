import { model, smallGlyphs, textGlyphs } from './paint.mjs';
import { callHeat } from './trick-calls.mjs';

// Both sides share the big number as their answer. Look for a factor in
// the 1–12 times tables, then fall back to a sum or an exact division.
export function bounceEquations(n) {
  const heat = callHeat(n);
  if (heat < 2) return null;
  let factor = Math.min(12, Math.floor(Math.sqrt(n)));
  while (factor > 1 && n % factor) factor--;
  const left = factor > 1 ? factor + '×' + n / factor
    : n > 7 && n % 4 === 3 ? (2 * n) + '÷2'
    : Math.floor(n / 2) + '+' + Math.ceil(n / 2);
  if (heat === 2) return [left, (n + 3) + '−3'];
  const cube = Math.round(Math.cbrt(n));
  if (cube ** 3 === n) return [left, cube + '³'];
  // Alternate which side of a square we land on as the streak climbs.
  const root = n % 2 ? Math.floor(Math.sqrt(n)) : Math.ceil(Math.sqrt(n));
  const rest = n - root ** 2;
  const offset = rest ? (rest > 0 ? '+' : '−') + Math.abs(rest) : '';
  return [left, root + '²' + offset];
}

// Seven columns, nine rows. A two-pixel stroke leaves room for the light
// travelling up the face, even when the number squashes against the mat.
const digits = [
  [62,127,99,99,99,99,99,127,62],
  [12,28,60,12,12,12,12,62,62],
  [62,127,99,3,14,56,96,127,127],
  [126,127,3,3,30,3,3,127,126],
  [6,14,30,54,102,127,127,6,6],
  [127,127,96,126,127,3,3,127,126],
  [30,62,96,126,127,99,99,127,62],
  [127,127,3,6,12,24,24,24,24],
  [62,127,99,99,62,99,99,127,62],
  [62,127,99,99,127,63,3,62,60],
];
const outline = 0x140e30, pink = 0xff60b5, mint = 0x64ffe0, gold = 0xffea68;
const sparkColors = [gold, mint, pink, 0xffffff];
const ramps = [
  [0xedffff, 0x79ffef, 0x3eeed1, 0x24c4fb, 0x3471dc],
  [0xfffbd9, 0xffef62, 0xffc346, 0xff8243, 0xe93d66],
  [0xfff1fc, 0xffa8eb, 0xff67cb, 0xfc4197, 0xa62bdd],
  [0xffffc5, 0xffed54, 0xff9841, 0xff5283, 0xda37d6],
];

// HUD coordinates are measured from the upper left, in whole game pixels.
const pixels = (rect, W, H) => (x, y, w, h, color, depth = 0) =>
  rect(W / 2 - x - w, H / 2 - y - h, depth * .000001, w, h, color);

function equation(box, line, x, cy, s, compact) {
  const top = cy - Math.floor(7 * s / 2);
  for (const ch of line) {
    const ink = ch === '=' ? gold : ch === '²' || ch === '³' ? 0xc8a0ff : /[0-9]/.test(ch) ? mint : pink;
    const stroke = (col, row, width, height) => {
      const left = x + col * s, y = top + row * s;
      box(left - 1, y - 1, width * s + 2, height * s + 3, outline, 2);
      box(left, y, width * s, height * s, ink);
    };
    if (ch === '²' || ch === '³') {
      for (const row of [-2, 0, 2]) stroke(0, row, 3, 1);
      stroke(2, -1, 1, 1);
      stroke(ch === '²' ? 0 : 2, 1, 1, 1);
    } else {
      const key = ch === '×' ? 'x' : ch === '−' || ch === '÷' ? '-' : ch;
      const faces = compact ? smallGlyphs[key].rects : textGlyphs[key];
      const shift = Number(compact) - Number(ch === '×');
      for (const f of faces) stroke(f.left, shift - f.y - f.h, f.right - f.left, f.h);
      if (ch === '÷') {
        const mid = compact ? 1 : 2;
        stroke(mid, 1, 1, 1);
        stroke(mid, 5, 1, 1);
      }
    }
    x += (compact ? 4 : 7) * s;
  }
}

// Keep the spark shower inside the space between the count and its expressions.
// Its age comes entirely from the flight, including after reconciliation.
function sparks(box, cx, cy, half, pad, h, heat, age) {
  const size = Math.max(1, Math.round(h / 24));
  const reach = Math.max(0, pad - 2 * size - 1);
  for (const side of [-1, 1]) {
    for (let i = 0; i < 2 + heat * 2; i++) {
      const t = (age - i * .035) / (.54 + (i % 3) * .14);
      if (t < 0 || t >= 1) continue;
      const x = cx + side * (half + Math.round(reach * (1 - (1 - t) ** 2)));
      const y = cy + Math.round(h * (.32 - ((i * 5 + side + 8) % 9) * .08 - .82 * t + .96 * t * t));
      const ink = sparkColors[i % sparkColors.length], r = Math.round(size * (1 - t));
      if (i % 3 === 0 && r) {
        box(x - 2 * r, y, 4 * r + 1, 1, ink);
        box(x, y - 2 * r, 1, 4 * r + 1, ink);
        box(x, y, 1, 1, 0xffffff);
      } else {
        box(x - r, y - r, 1 + r * 2, 1 + r * 2, ink);
      }
    }
  }
}

// A plan lasts one count. Only the centre mesh changes during a bounce.
export function bounceCounter(n, W, H, safeX) {
  const value = String(n), heat = callHeat(n), ramp = ramps[heat];
  const room = Math.floor(W / 2) - safeX;
  const columns = value.length * 8;
  const size = Math.min(H, W * 1.35, 540);
  const h = Math.max(10, Math.min(Math.round(size * (.06 + .01 * Math.min(n, 8))),
    Math.floor(room * .82 * 9 / columns)));
  const cell = h / 9, pad = Math.ceil(Math.min(h * .55, room * .12));
  const cx = Math.round(W / 2), radius = Math.ceil(h * .7) + 1;
  const cy = Math.min(Math.round(H * .43), Math.floor(H / 2) - radius - 6);
  const math = bounceEquations(n);
  const gap = Math.ceil(columns * cell / 2) + pad + 4;
  const sides = [];
  if (math) {
    const left = math[0] + '=', right = '=' + math[1];
    // Prefer font_1, then MatrixChunky8 at the same height, before shrinking.
    const length = Math.max(left.length, right.length), available = room - gap - 1;
    const scale = Math.min(Math.round(h / 16), Math.floor(available / (length * 4 - 1)));
    if (scale > 0) {
      const compact = (length * 7 - 2) * scale > available;
      const width = (compact ? left.length * 4 - 1 : left.length * 7 - 2) * scale;
      const side = (line, x) => model(({ rect }) => equation(pixels(rect, W, H), line, x, cy, scale, compact));
      sides.push(side(left, cx - gap - width), side(right, cx + gap));
    }
  }
  const prefix = sides.length ? 0 : 5;
  const half = Math.ceil((columns + prefix) * cell / 2);
  const bounds = { x: cx - half - pad, y: cy - radius, w: 2 * (half + pad), h: radius * 2 };

  function draw(rect, beat, still) {
    const box = pixels(rect, W, H);
    const rise = !still && beat.phase === 'rise';
    const pop = rise ? Math.max(0, 1 - beat.progress * 3) ** 2 : 0;
    const press = !still && beat.phase === 'compress' ? beat.progress ** 2 : 0;
    const height = Math.max(9, Math.round(h * (1 + .14 * pop - .18 * press)));
    const top = cy + Math.floor(h / 2) - height;
    const edge = Math.max(1, Math.round(cell * .52)), drop = Math.round(cell * .75);
    const split = Math.round(pop * cell);
    if (rise && pad > 3) sparks(box, cx, cy, half, pad, h, heat, beat.progress);
    function stripe(x, y, w, tall, ink, shade) {
      if (split) {
        box(x - edge - split, y, w, tall, mint, 5);
        box(x + edge + split, y, w, tall, pink, 5);
      }
      box(x - edge, y - edge, w + edge * 2, tall + edge * 2 + drop, outline, 4);
      box(x, y + drop, w, tall, shade, 3);
      box(x, y, w, tall, ink, 1);
    }
    const col = i => cx - half + Math.round(i * cell);
    const row = i => top + Math.round(i * height / 9);
    if (prefix) {
      // The three axis colours of the Rax X meet in the multiplier.
      for (let r = 0; r < 5; r++) {
        const arm = (c, ink) => stripe(col(.5 + c * .8), row(r + 2),
          Math.ceil(cell), row(r + 3) - row(r + 2), ink, 0x902897);
        arm(r, r === 2 ? 0x61ff87 : 0xff5576);
        if (r !== 2) arm(4 - r, 0x58a8ff);
      }
    }
    // A narrow diagonal reflection travels over the actual strokes.
    const sweep = rise ? beat.progress / .72 : !still && beat.phase === 'fall' ? 1 - beat.progress : -1;
    for (let i = 0; i < value.length; i++) {
      const glyph = digits[value[i]];
      const colors = heat === 3 && i < value.length - 1 ? ramps[0] : ramp;
      for (let r = 0; r < 9; r++) {
        const start = prefix + 8 * i + (8 - r) / 8;
        const band = Math.floor((r + 1) / 2), y = row(r), tall = row(r + 1) - y;
        const shine = col(prefix - 2 + (columns + 8) * sweep - r * .65);
        for (let c = 0; c < 7;) {
          if (!(glyph[r] & (64 >> c))) { c++; continue; }
          const x = col(start + c++);
          while (c < 7 && (glyph[r] & (64 >> c))) c++;
          const end = col(start + c);
          stripe(x, y, end - x, tall, colors[band], 0x562494);
          if (band && end - x >= edge * 3) box(x, y, edge, tall, colors[band - 1]);
          const glint = Math.max(x, shine), last = Math.min(end, shine + (rise ? 3 : 1) * edge);
          if (last > glint) box(glint, y, last - glint, tall, rise ? 0xffffff : colors[0]);
        }
      }
    }
  }
  return { n, W, H, safeX, bounds, sides, draw };
}
