// render.mjs — a whistlegraph performance drawn into RGBA frames.
//
// A renderer is a look: what the ground is, what the pen lays down, and how
// the ink settles once its syllable has passed. Every renderer draws the same
// performance (format.mjs perform), so swapping one for another changes the
// world and never the score. Two to start:
//
//   paper  the drawing performed: dark wet ink that bakes to navy
//   sky    the butterfly reel: each stroke written in hot pink on its
//          syllable, cooling to white smoke that swells, the syllable under it
//
// The pen obeys the note: it darts at the attack and crawls through the decay,
// and finishes at 85% of its syllable, so a mark's speed shows its envelope.
// Pure arithmetic over typed arrays, with no imports beyond the format and
// the font, so it runs in node (Aesel's films and core) and in a browser.
import { bounds, resample } from "./format.mjs";
import { GLYPHS, GLYPH_WIDTH, GLYPH_HEIGHT } from "./font.mjs";

export const RENDERERS = {
  paper: {
    label: "paper",
    ground: () => [250, 248, 242],
    hot: [30, 26, 38], cool: [34, 48, 124], cooling: 0.9, // wet, then baked
    width: [5, 3], swell: 0, fade: 0, // fat at the attack, thin at the decay
    caption: null,
  },
  sky: {
    label: "sky",
    ground: (u) => [24 + 120 * u * u, 78 + 118 * u * u, 150 + 85 * u],
    hot: [255, 70, 180], cool: [242, 245, 250], cooling: 1.1, // hot pink, then smoke
    width: [7, 7], swell: 7, fade: 0.12,
    caption: { fill: [255, 137, 201], edge: [67, 22, 63] },
  },
};
export const DEFAULT_RENDERER = "sky";
export const rendererIds = () => Object.keys(RENDERERS);
export function rendererFor(id) {
  const look = RENDERERS[id || DEFAULT_RENDERER];
  if (!look) throw new Error(`No renderer "${id}". Renderers: ${rendererIds().join(", ")}.`);
  return look;
}

const FINISH = 0.85;
const mix = (a, b, u) => a + (b - a) * u;

/**
 * Lay a performance out on a width × height screen: every stroke as pen
 * positions 1.5 px apart, each with the second the pen reaches it. The
 * drawing's bounds (alternates included) are fitted to the screen, above the
 * caption line on a tall screen.
 */
export function stage(wg, performance, { width, height }) {
  const box = bounds(wg), tall = height > width * 1.2;
  const room = { w: width * 0.84, h: height * (tall ? 0.62 : 0.8) };
  const scale = Math.min(room.w / box.w, room.h / box.h);
  const left = (width - box.w * scale) / 2, top = (tall ? height * 0.14 : height * 0.1) + (room.h - box.h * scale) / 2;
  const unit = Math.min(width, height * 0.5625) / 1080; // sizes are written for a 1080-wide reel
  const spacing = Math.max(0.5, Math.min(1.5, 3 * unit)); // closer than the thinnest ink, so a line never dots
  const strokes = performance.strokes.map((stroke) => {
    const path = resample(stroke.points.map(([x, y]) => [left + (x - box.x0) * scale, top + (y - box.y0) * scale]), spacing);
    const gestures = stroke.gestures?.length ? stroke.gestures : [{ at0: 0, at1: 1, from: stroke.from, to: stroke.to }];
    const dots = path.map(([x, y], k) => {
      const u = path.length > 1 ? k / (path.length - 1) : 1;
      const g = gestures.find((gesture) => u <= gesture.at1) || gestures[gestures.length - 1];
      const w = Math.min(1, Math.max(0, (u - g.at0) / (g.at1 - g.at0 || 1)));
      // Each gesture is its own attack (a turn of 30° or more starts one): the
      // pen covers 1 - (1 - s)² of it by s, fast at the attack.
      return { x, y, u, born: g.from + (1 - Math.sqrt(1 - w)) * (g.to - g.from) * FINISH };
    });
    return { ...stroke, dots };
  });
  return { width, height, unit, tall, strokes, syllables: performance.syllables, seconds: performance.seconds, alpha: new Float32Array(width * height), tint: new Uint8Array(width * height * 3), grounds: new Map() };
}

// Lay a soft disc into the ink layers. Ink keeps the stronger coverage where
// strokes meet; `over` paints on top instead (the pen, a caption's fill).
function stamp(staged, x, y, radius, strength, color, over = false) {
  const { width, height, alpha, tint } = staged;
  const r = radius + 1;
  const x0 = Math.max(0, Math.floor(x - r)), x1 = Math.min(width - 1, Math.ceil(x + r));
  const y0 = Math.max(0, Math.floor(y - r)), y1 = Math.min(height - 1, Math.ceil(y + r));
  for (let py = y0; py <= y1; py++) {
    const dy = py - y;
    for (let px = x0; px <= x1; px++) {
      const cover = Math.min(1, Math.max(0, radius + 0.5 - Math.hypot(px - x, dy))) * strength;
      const i = py * width + px;
      if (over && cover > 0) {
        const c = i * 3;
        tint[c] = mix(tint[c], color[0], cover); tint[c + 1] = mix(tint[c + 1], color[1], cover); tint[c + 2] = mix(tint[c + 2], color[2], cover);
        if (cover > alpha[i]) alpha[i] = cover;
      } else if (cover > alpha[i]) { alpha[i] = cover; tint[i * 3] = color[0]; tint[i * 3 + 1] = color[1]; tint[i * 3 + 2] = color[2]; }
    }
  }
}

function caption(staged, text, look) {
  const { width, height } = staged;
  const k = Math.max(2, Math.round(width / 135));
  const chars = [...String(text).replace(/[’‘]/g, "'")];
  const left = width / 2 - (chars.length * GLYPH_WIDTH * k) / 2, top = height * 0.84 - (GLYPH_HEIGHT / 2) * k;
  for (const [radius, color, over] of [[k * 1.05, look.caption.edge, false], [k * 0.6, look.caption.fill, true]]) {
    chars.forEach((char, c) => {
      const lines = GLYPHS[char] || [];
      for (let l = 0; l < lines.length; l += 4) {
        const [x1, y1, x2, y2] = lines.slice(l, l + 4);
        const steps = Math.max(1, Math.ceil(Math.hypot(x2 - x1, y2 - y1) * 2));
        for (let s = 0; s <= steps; s++) {
          stamp(staged, left + (c * GLYPH_WIDTH + mix(x1, x2, s / steps) + 0.5) * k, top + (mix(y1, y2, s / steps) + 0.5) * k, radius, 1, color, over);
        }
      }
    });
  }
}

function ground(staged, id, look) {
  let rgba = staged.grounds.get(id);
  if (rgba) return rgba;
  const { width, height } = staged;
  rgba = new Uint8Array(width * height * 4);
  for (let y = 0; y < height; y++) {
    const [r, g, b] = look.ground(y / height).map(Math.round);
    for (let x = 0, i = y * width * 4; x < width; x++, i += 4) { rgba[i] = r; rgba[i + 1] = g; rgba[i + 2] = b; rgba[i + 3] = 255; }
  }
  staged.grounds.set(id, rgba);
  return rgba;
}

/** The frame at second t, as RGBA bytes, in the renderer named. */
export function paint(staged, t, renderer = DEFAULT_RENDERER) {
  const look = rendererFor(renderer);
  const { width, height, unit, alpha, tint } = staged;
  const rgba = Uint8Array.from(ground(staged, renderer, look));
  alpha.fill(0);
  let pen = null;
  for (const stroke of staged.strokes) {
    if (stroke.from > t) break;
    for (const dot of stroke.dots) {
      if (dot.born > t) break;
      const age = t - dot.born, cooled = Math.min(1, age / look.cooling);
      const radius = Math.max(0.9, unit * (mix(look.width[0], look.width[1], dot.u) + look.swell * (1 - Math.exp(-age * 0.5))));
      const color = [mix(look.hot[0], look.cool[0], cooled), mix(look.hot[1], look.cool[1], cooled), mix(look.hot[2], look.cool[2], cooled)];
      stamp(staged, dot.x, dot.y, radius, 1 - look.fade * Math.min(1, age / 6), color);
      pen = dot;
    }
    const last = stroke.dots[stroke.dots.length - 1];
    if (pen && t < last.born) stamp(staged, pen.x, pen.y, unit * (look.width[0] + 3), 1, look.hot, true); // the pen, while it draws
  }
  if (look.caption) {
    const now = staged.syllables.find((syllable) => t >= syllable.from && t < syllable.to);
    if (now?.text) caption(staged, now.text, look);
  }
  for (let i = 0; i < alpha.length; i++) {
    const a = alpha[i];
    if (!a) continue;
    const o = i * 4, c = i * 3;
    rgba[o] = mix(rgba[o], tint[c], a); rgba[o + 1] = mix(rgba[o + 1], tint[c + 1], a); rgba[o + 2] = mix(rgba[o + 2], tint[c + 2], a);
  }
  return rgba;
}
