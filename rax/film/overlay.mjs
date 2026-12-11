// 🎬 What a film lays over the world: the fade to black, a title card, a
// caption along the bottom. One drawing for the camera page (stage.mjs, on
// its 2D canvas) and for a bake (film-frame.mjs, into the frame's pixels),
// so a baked take carries the same words in the same place. It draws with a
// single `rect(x, y, w, h, [r, g, b], alpha)`.
//
// `state`: { fade: 0…1, card: { title, sub, alpha } | null, caption: text | null }
// (stage.mjs keeps it per frame and the recorder saves it with the frame).
import { glyphRows } from '../handle-font.mjs';
import { raxMark } from '../rax-mark.mjs';

const INK = [11, 13, 18], PAPER = [244, 241, 234], PINK = [255, 50, 150];

// AC's font_1: 6 columns, 10 rows, one square per pixel.
function write(rect, string, cx, top, unit, color, alpha = 1) {
  let left = Math.round(cx - ((string.length * 6 - 1) * unit) / 2);
  for (const raw of string) {
    const rows = glyphRows[raw.toLowerCase()] || glyphRows[raw] || glyphRows['?'] || [];
    rows.forEach((bits, row) => {
      for (let col = 0; col < 6; col++) if (bits & (1 << col)) rect(left + col * unit, top + row * unit, unit, unit, color, alpha);
    });
    left += 6 * unit;
  }
}
export function shadowed(rect, s, cx, top, unit, color, alpha = 1) {
  const d = Math.max(1, Math.round(unit / 3));
  write(rect, s, cx + d, top + d, unit, INK, alpha);
  write(rect, s, cx, top, unit, color, alpha);
}

// Words onto lines of at most `fit` characters (a longer word keeps a line to itself).
function wrap(text, fit) {
  const lines = [];
  for (const word of text.split(' ')) {
    const last = lines.at(-1);
    if (last !== undefined && (last + ' ' + word).length <= fit) lines[lines.length - 1] = last + ' ' + word;
    else lines.push(word);
  }
  return lines;
}

// The unit follows the frame's shorter side, so a portrait film (a Short,
// 1080x1920) letters at the same size across its width as a landscape one
// does across its height; a caption too wide for the frame wraps upward.
// 🎯 AC's crosshair as rax draws it (wrist.mjs CURSOR_ARMS and CURSOR_DOT, precise.svg on a pixel grid): four cyan strokes and a white hotspot, outlined.
const CROSS_ARMS = [[-1, -5, 3, 2], [0, -6, 1, 4], [-1, 4, 3, 2], [0, 3, 1, 4], [-5, -1, 2, 3], [-6, 0, 4, 1], [4, -1, 2, 3], [3, 0, 4, 1]];
const CROSS_DOT = [[0, -1, 1, 1], [-1, 0, 3, 1], [0, 1, 1, 1]];
function crosshair(rect, cx, cy, k) {
  for (const [x, y, w, h] of [...CROSS_ARMS, ...CROSS_DOT]) rect(cx + (x - 1) * k, cy + (y - 1) * k, (w + 2) * k, (h + 2) * k, [0x10, 0x13, 0x1c], 1);
  for (const [x, y, w, h] of CROSS_ARMS) rect(cx + x * k, cy + y * k, w * k, h * k, [0, 255, 255], 1);
  for (const [x, y, w, h] of CROSS_DOT) rect(cx + x * k, cy + y * k, w * k, h * k, [255, 255, 255], 1);
}

// 🟥🟩🟦 The rax mark as the game draws it (rax-mark.mjs), typed on at the end of a film (2026-12-10, @jeffrey: "can the rax logo be branded and animated at end … with our cool
// branded type code from in game"): the r in its pink runs, then the confetti a, each row slipping as the mark's own glitch has it (a new throw every 70 ms while it types,
// then the house throw, slipping again for a beat now and then); the X drawn as its axes are, red X down from the top left, blue Z up from the bottom left, the green Y bar
// swept across; ".ac" last. Each pixel lands white and takes its colour, over its one-pixel drop shadow. `t` is seconds into the card, so a bake draws the same frame.
const hex = (c) => [parseInt(c.slice(1, 3), 16), parseInt(c.slice(3, 5), 16), parseInt(c.slice(5, 7), 16)];
function paintMark(rect, W, H, u, t, alpha, sub) {
  const typing = t < 1.5, slip = !typing && t % 0.9 < 0.08;
  const m = raxMark({ suffix: '.ac', seed: typing || slip ? 5 + (Math.floor(t / 0.07) % 89) : 5, glitch: typing || slip ? 0.45 : 0.3 });
  const k = Math.max(1, Math.min(u * 6, Math.floor((W * 0.86) / m.w))), d = Math.max(1, Math.round(k / 3));
  const left = Math.round((W - m.w * k) / 2), top = Math.round(H / 2 - m.h * k * 0.75);
  const from = {};
  for (const p of m.pixels) { const r = p.role === 'x' || p.role === 'y' || p.role === 'z' ? 'X' : p.role; from[r] = Math.min(from[r] ?? Infinity, p.x); }
  const at = (p) => {
    if (p.role === 'r') return 0.05 + p.y * 0.018;
    if (p.role === 'a') return 0.3 + p.y * 0.018;
    if (p.role === 'x') return 0.55 + p.y * 0.03;
    if (p.role === 'z') return 0.55 + (9 - p.y) * 0.03;
    if (p.role === 'y') return 0.9 + (p.x - from.X) * 0.035;
    return 1.15 + (p.x - from.dot) * 0.012;
  };
  rect(0, 0, W, H, INK, 0.45 * alpha);
  const shown = m.pixels.filter((p) => t >= at(p));
  for (const p of shown) rect(left + p.x * k + d, top + p.y * k + d, k, k, INK, alpha);
  for (const p of shown) rect(left + p.x * k, top + p.y * k, k, k, t - at(p) < 0.05 ? PAPER : hex(p.color), alpha);
  if (sub && t > 1.4) shadowed(rect, sub, W / 2, top + (m.h + 6) * k, u * 2, PAPER, alpha * Math.min(1, (t - 1.4) / 0.3));
}

export function paintOverlay(rect, W, H, { fade = 0, card = null, caption = null, captionAt = null, cross = false, flash = 0 } = {}) {
  const u = Math.max(1, Math.round(Math.min(W, H) / 360));
  // 👁️ The fall screen: a body's own crosshair in the middle, and the white of a hit.
  if (cross) crosshair(rect, Math.round(W / 2), Math.round(H / 2), 2 * u);
  if (flash > 0) rect(0, 0, W, H, [255, 255, 255], flash);
  if (fade > 0) rect(0, 0, W, H, [0, 0, 0], fade);
  if (card?.mark && card.alpha > 0) paintMark(rect, W, H, u, card.t || 0, card.alpha, card.sub);
  else if (card && card.alpha > 0) {
    const size = Math.min(u * 8, Math.floor((W * 0.8) / (card.title.length * 6)));
    shadowed(rect, card.title, W / 2, H / 2 - size * 8, size, PINK, card.alpha);
    if (card.sub) shadowed(rect, card.sub, W / 2, H / 2 + size * 5, u * 2, PAPER, card.alpha);
  }
  if (caption) {
    const size = u * 2, fit = Math.max(8, Math.floor(((W * 0.92) / size - 4) / 6));
    const lines = wrap(caption, fit), step = 12 * size, block = (lines.length - 1) * step + 10 * size;
    // 💬 Where: `captionAt` [x, top] is under the speaker's face (stage.mjs), kept inside the picture and above the bottom fifth (a Short's own title and buttons);
    // without one, the middle of a portrait picture, or the foot of a landscape one, as subtitles were.
    const widest = Math.max(...lines.map((line) => (line.length * 6 + 4) * size)), margin = 6 * u;
    const first = captionAt ? Math.max(margin * 3, Math.min(H * 0.78 - block, captionAt[1]))
      : H > W ? Math.round(H * 0.6 - block / 2) : H - 30 * u - (lines.length - 1) * step;
    const cx = captionAt ? Math.max(margin + widest / 2, Math.min(W - margin - widest / 2, captionAt[0])) : W / 2;
    lines.forEach((line, i) => {
      const top = Math.round(first + i * step), width = (line.length * 6 + 4) * size;
      rect(Math.round(cx - width / 2), top - 4 * u, width, (14 * size) / 2 + 6 * u, INK, 0.72);
      write(rect, line, cx, top, size, PAPER);
    });
  }
}

// A `rect` that paints into RGBA pixels (a bake's frame), blending by alpha.
export function pixelRect(pixels, W, H) {
  return (x, y, w, h, [r, g, b], alpha = 1) => {
    const x0 = Math.max(0, Math.round(x)), y0 = Math.max(0, Math.round(y));
    const x1 = Math.min(W, Math.round(x + w)), y1 = Math.min(H, Math.round(y + h)), keep = 1 - alpha;
    for (let row = y0; row < y1; row++) for (let col = x0, at = (row * W + x0) * 4; col < x1; col++, at += 4) {
      pixels[at] = pixels[at] * keep + r * alpha;
      pixels[at + 1] = pixels[at + 1] * keep + g * alpha;
      pixels[at + 2] = pixels[at + 2] * keep + b * alpha;
    }
  };
}
