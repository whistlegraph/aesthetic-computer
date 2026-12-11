// 🎬 What a film lays over the world: the fade to black, a title card, a
// caption along the bottom. One drawing for the camera page (stage.mjs, on
// its 2D canvas) and for a bake (film-frame.mjs, into the frame's pixels),
// so a baked take carries the same words in the same place. It draws with a
// single `rect(x, y, w, h, [r, g, b], alpha)`.
//
// `state`: { fade: 0…1, card: { title, sub, alpha } | null, caption: text | null }
// (stage.mjs keeps it per frame and the recorder saves it with the frame).
import { glyphRows } from '../handle-font.mjs';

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
export function paintOverlay(rect, W, H, { fade = 0, card = null, caption = null } = {}) {
  const u = Math.max(1, Math.round(Math.min(W, H) / 360));
  if (fade > 0) rect(0, 0, W, H, [0, 0, 0], fade);
  if (card && card.alpha > 0) {
    const size = Math.min(u * 8, Math.floor((W * 0.8) / (card.title.length * 6)));
    shadowed(rect, card.title, W / 2, H / 2 - size * 8, size, PINK, card.alpha);
    if (card.sub) shadowed(rect, card.sub, W / 2, H / 2 + size * 5, u * 2, PAPER, card.alpha);
  }
  if (caption) {
    const size = u * 2, fit = Math.max(8, Math.floor(((W * 0.92) / size - 4) / 6));
    const lines = wrap(caption, fit), step = 12 * size;
    lines.forEach((line, i) => {
      const top = H - 30 * u - (lines.length - 1 - i) * step, width = (line.length * 6 + 4) * size;
      rect(Math.round((W - width) / 2), top - 4 * u, width, (14 * size) / 2 + 6 * u, INK, 0.72);
      write(rect, line, W / 2, top, size, PAPER);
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
