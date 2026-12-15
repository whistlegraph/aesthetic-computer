import { glyphs as chunky } from './chunky-font.mjs';
import { smallWidth, textInkBox } from './paint.mjs';
import { padHint } from './controller.mjs';
// Coloured runs of pixel text: syntax colours for Aesel's code, controller
// face buttons as coloured badges, and verbs in the dev strip.

export const THEME = {
  text: 0xf2f2f2,
  dim: 0x8a8f9e,
  number: 0xffb86c,
  string: 0x8be28b,
  head: 0x7cc4ff,
  key: 0xd7a6ff,
  verb: 0xffe066,
};

// Xbox layout; the standard Gamepad mapping puts A at the bottom.
export const BUTTONS = {
  A: { fill: 0x3fb950, ink: 0xffffff },
  B: { fill: 0xe5534b, ink: 0xffffff },
  X: { fill: 0x4a90e2, ink: 0xffffff },
  Y: { fill: 0xf5c518, ink: 0x181818 },
  LB: { fill: 0x5a5f70, ink: 0xffffff },
  RB: { fill: 0x5a5f70, ink: 0xffffff },
  RT: { fill: 0x5a5f70, ink: 0xffffff },
  LT: { fill: 0x5a5f70, ink: 0xffffff },
  L3: { fill: 0x5a5f70, ink: 0xffffff },
  R3: { fill: 0x5a5f70, ink: 0xffffff }, // (the debug chord's other half, 2026-11-30)
  LS: { fill: 0x5a5f70, ink: 0xffffff },
  RS: { fill: 0x5a5f70, ink: 0xffffff },
  START: { fill: 0x5a5f70, ink: 0xffffff },
  BACK: { fill: 0x5a5f70, ink: 0xffffff },
};
// 🎮 A pad with no sticks is spoken of in its own buttons (controller.mjs). The 8BitDo M30 has its own names (C and Z on the face, L and R on the edge) and its own colours: green A, yellow B, blue C, grey X Y Z, a red START.
const GREY = { fill: 0x5a5f70, ink: 0xffffff };
const RED = { fill: 0xe5534b, ink: 0xffffff };
const STICKLESS = {
  m30: { ...BUTTONS, A: { fill: 0x3fb950, ink: 0xffffff }, B: { fill: 0xf5c518, ink: 0x181818 }, C: { fill: 0x4a90e2, ink: 0xffffff }, X: GREY, Y: GREY, Z: GREY, L: RED, R: RED, START: RED },
  dpad: { ...BUTTONS, L: GREY, R: GREY },
};
STICKLESS.m30bt = STICKLESS.m30;
let layout = 'standard', analog = null;
export function setPadLayout(name, sample = null) {
  layout = STICKLESS[name] ? name : 'standard';
  analog = layout === 'standard' ? sample : null;
}
export const padLayoutShown = () => layout;
const inks = (badge) => (STICKLESS[layout] || BUTTONS)[badge] || GREY;
// A badge lights white while its button is held.
const LIT = { fill: 0xffffff, ink: 0x181818 };
// 🎮 The d-pad is drawn, not spelled: a small cross with the arm that is meant lit ([D>] right, [D<] left, [D^] up, [Dv] down, [DH] left and right, [DV] up and down, [D+] any). Seven units square.
const DPAD = /^D[<>^v+HV]$/;
const DPAD_ARMS = { up: [2, 0, 3, 2], down: [2, 5, 3, 2], left: [0, 2, 2, 3], right: [5, 2, 2, 3] }; // [x, y from the top, w, h]
const DPAD_LIT = { '>': ['right'], '<': ['left'], '^': ['up'], v: ['down'], H: ['left', 'right'], V: ['up', 'down'], '+': ['up', 'down', 'left', 'right'] };
function drawDpad(rect, name, left, top, unit, z, step, shadow, held) {
  const lit = DPAD_LIT[name[1]], body = 0x5a5f70, on = held ? 0xffffff : 0xffe066;
  const part = (x, y, w, h, color, dz) => rect(left + x * unit, top - (y + h) * unit, z + dz, w * unit, h * unit, color);
  if (shadow !== null) for (const [x, y, w, h] of [...Object.values(DPAD_ARMS), [2, 2, 3, 3]]) part(x + 1, y + 1, w, h, shadow, 2 * step);
  part(2, 2, 3, 3, body, step);
  for (const [arm, [x, y, w, h]] of Object.entries(DPAD_ARMS)) part(x, y, w, h, lit.includes(arm) ? on : body, step);
  part(3, 3, 1, 1, 0x2c3040, 0);
}
const stickSpace = (name) => name === 'LS' || name === 'RS' ? 8 : 0;
// Quantize below one HUD pixel, so stationary caps can reuse their mesh.
export function badgeTravel(name) {
  const value = analog?.[name];
  if (value == null) return undefined;
  if (stickSpace(name)) return value.map(axis => Math.round(axis * 24) / 8);
  return Math.round(value * 64) / 64;
}
const badgeWidth = (b) => DPAD.test(b) ? 7 : b.length * 6 + 4 + stickSpace(b);

// Both label fonts use the same pixel travel and pressure scale. The well sits beside the
// letters; the trigger ink stays white over both the empty background and the blue fill.
function drawBadgeFace(rect, span, left, bottom, width, height, unit, z, step) {
  const name = span.badge, trigger = name === 'LT' || name === 'RT';
  const { fill, ink } = span.lit && !trigger ? LIT : inks(name);
  rect(left, bottom, z + step, width, height, fill);
  if (name === 'START' && span.progress > 0)
    rect(left, bottom, z + step / 2, Math.round(width * span.progress), height, 0x087e77);
  if (stickSpace(name)) {
    const [x, y] = badgeTravel(name) || [0, 0];
    const cx = left + 4 * unit, cy = bottom + Math.floor(height / unit / 2) * unit;
    rect(cx - 3 * unit, cy - 3 * unit, z, 7 * unit, 7 * unit, 0x222b3c);
    // Share the dot between neighbouring pixels as it crosses the grid.
    const ix = Math.floor(x), iy = Math.floor(y);
    for (let px = ix; px <= ix + 1; px++) for (let py = iy; py <= iy + 1; py++) {
      const weight = (1 - Math.abs(x - px)) * (1 - Math.abs(y - py));
      if (weight <= 0) continue;
      const color = x || y ? (Math.round(34 + 111 * weight) << 16) |
        (Math.round(43 + 202 * weight) << 8) | Math.round(60 + 195 * weight) : 0xb4c9de;
      rect(cx + px * unit, cy - py * unit, z - step, unit, unit, color);
    }
  } else if (trigger) {
    const pressure = badgeTravel(name) || 0;
    if (pressure) rect(left, bottom, z + step / 2, width * pressure, height, 0x15699a);
  }
  return ink;
}

const TOKEN =
  /("(?:[^"\\]|\\.)*"?)|(-?\d+(?:\.\d+)?)|([()[\]{}])|([A-Za-z_][\w-]*)(?=\s*")?|(\s+)|([^\s])/g;

export function codeSpans(line, base = THEME.text) {
  const spans = [];
  let previous = '';
  for (const m of line.matchAll(TOKEN)) {
    const [all, str, num, bracket, word] = m;
    let color = base;
    if (str) color = /:\s*$/.test(line.slice(m.index + all.length, m.index + all.length + 2)) ? THEME.key : THEME.string;
    else if (num) color = THEME.number;
    else if (bracket) color = THEME.dim;
    else if (word) color = previous === '(' ? THEME.head : base;
    else if (all === ':' || all === ',' || all === ';') color = THEME.dim;
    if (all.trim()) previous = all;
    spans.push({ text: all, color });
  }
  return merge(spans);
}

// Live source: timers flash as their period comes round (1s, 2s..., 0.5s!),
// and random choices (?) shimmer, the way AC's editor animates KidLisp.
export function animateSpans(spans, now) {
  const out = [];
  for (const s of spans) {
    if (s.badge || !s.text) {
      out.push(s);
      continue;
    }
    for (const m of s.text.matchAll(/(\d*\.?\d+s(?:\.\.\.|!)?)|(\?)|([^?\d]+|\d+(?!\.?\d*s))/g)) {
      const [all, timer, chance] = m;
      if (timer) {
        const period = parseFloat(timer) || 1;
        const phase = ((now / 1000) % period) / period;
        out.push({ text: all, color: phase < 0.12 ? 0xffffff : phase < 0.3 ? 0xffd28a : s.color });
      } else if (chance) {
        const hues = [0xff6b6b, 0xffe066, 0x8be28b, 0x7cc4ff, 0xd7a6ff];
        out.push({ text: all, color: hues[Math.floor(now / 120) % hues.length] });
      } else out.push({ text: all, color: s.color });
    }
  }
  return out;
}

// "[A] CHOOSE / [X] BUILD" → text runs and button badges; "{enter} build"
// → an outlined key cap (2026-11-03), so every control reads as a key.
// (`own`: the line is already in the pad's own buttons, as the M30's legend is.)
export function hintSpans(line, color = THEME.text, own = false) {
  const spans = [];
  let at = 0;
  if (layout !== 'standard' && !own) line = padHint(line, layout);
  for (const m of line.matchAll(/\[(LB|LT|RB|RT|L3|R3|LS|RS|START|BACK|D[<>^v+HV]|[ABCXYZLR])\]|\{([^}]+)\}/g)) {
    if (m.index > at) spans.push({ text: line.slice(at, m.index), color });
    if (m[1]) spans.push({ badge: m[1] });
    else spans.push({ cap: m[2] });
    at = m.index + m[0].length;
  }
  if (at < line.length) spans.push({ text: line.slice(at), color });
  return spans;
}
// A key cap: the key's name in a thin outline, lit while it is held.
// (Sized to the name's own ink, as the small caps are: outline, one clear pixel, the ink, one clear pixel, outline. It was the six-column cells plus four, which put the name half a pixel off the middle, its top row against the outline and its foot row in it: 2026-12-05, @jeffrey: "b is on edge of its border … correct margin on all sides".)
const capWidth = (k) => { const ink = textInkBox(k); return ink.right - ink.left + 5; };

// A running step's verb is yellow with ticking dots; a finished one is green.
export function devSpans({ kind, text, done, age = 0 }, color = THEME.text, live = false) {
  const when = live && age >= 5 ? ` ${age < 60 ? Math.floor(age) + 's' : Math.floor(age / 60) + 'm'}` : '';
  if (kind !== 'do') return [{ text, color }, { text: when, color: THEME.dim }].filter((s) => s.text);
  const [verb, ...rest] = text.split(' ');
  const dots = live && !done ? ' ' + '.'.repeat(1 + (Math.floor(age * 3) % 3)) : '';
  return [
    { text: verb.toLowerCase(), color: done ? 0x3fb950 : THEME.verb },
    { text: rest.length ? ' ' + rest.join(' ') : '', color },
    { text: dots, color: THEME.verb },
    { text: done ? when : '', color: THEME.dim },
  ].filter((s) => s.text);
}

const merge = (spans) =>
  spans.reduce((out, s) => {
    const last = out[out.length - 1];
    if (last && last.color === s.color && !last.badge && !s.badge) last.text += s.text;
    else out.push({ ...s });
    return out;
  }, []);

export const spanWidth = (spans, unit) =>
  spans.reduce((w, s) => w + (s.badge ? badgeWidth(s.badge) + 1 : s.cap ? capWidth(s.cap) + 1 : s.block ? (s.wire !== undefined || s.bubble !== undefined ? 11 : 7) : s.art ? s.art.rows[0].length + 2 : s.text.length * 6) * unit, 0);

// Compact (MatrixChunky8) widths: caps and badges are the name plus a
// two-pixel frame each side.
// MatrixChunky8 has no arrows: the arrow keys get five-pixel drawings.
const SMALL_ARROWS = {
  '←': ['..#..', '.#...', '#####', '.#...', '..#..'],
  '→': ['..#..', '...#.', '#####', '...#.', '..#..'],
  '↑': ['..#..', '.###.', '#.#.#', '..#..', '..#..'],
  '↓': ['..#..', '..#..', '#.#.#', '.###.', '..#..'],
};
const smallBoxWidth = (k) => (DPAD.test(k) ? 7 : (SMALL_ARROWS[k] ? 5 : smallWidth(k)) + 4);
// The rows a label's ink actually covers, counted down from small()'s y
// (row k is the band from y - k to y - k + 1): tall letters start at 0,
// x-height at 2; the baseline ends at 6, descenders at 7. A cap's outline sits
// one clear row outside these, so every label has the same 1px gap
// (2026-11-08).
function inkRows(name) {
  if (SMALL_ARROWS[name]) return [2, 6];
  let top = Infinity, bottom = -Infinity;
  for (const ch of String(name)) {
    const g = chunky[ch] || chunky['?'];
    const [, h, , yoff] = g;
    if (ch === ' ') continue;
    top = Math.min(top, 8 - yoff - h);
    bottom = Math.max(bottom, 8 - yoff - 1);
  }
  return Number.isFinite(top) ? [top, bottom] : [2, 6];
}
export const smallSpanWidth = (spans, unit) =>
  spans.reduce(
    (w, s) =>
      w + (s.badge ? smallBoxWidth(s.badge) + stickSpace(s.badge) + 1 : s.cap ? smallBoxWidth(s.cap) + 1 : s.art ? s.art.rows[0].length + 2 : s.text ? smallWidth(s.text) + 1 : 0) * unit,
    0,
  );

export const plain = (spans) =>
  spans.map((s) => (s.badge ? `[${s.badge}]` : s.cap ? s.cap : s.block || s.art ? '' : s.text)).join('');

// Clip runs to a column budget; a badge counts as two columns.
export function clipSpans(spans, columns) {
  const out = [];
  let left = columns;
  for (const s of spans) {
    const cost = s.badge ? s.badge.length + 1 : s.cap ? s.cap.length + 1 : s.block ? 1 : s.art ? 3 : s.text.length;
    if (cost <= left) {
      out.push(s);
      left -= cost;
    } else {
      if (!s.badge && !s.cap && !s.block && !s.art && left > 0) out.push({ ...s, text: s.text.slice(0, left) });
      break;
    }
  }
  return out;
}

// Draw centred at cx (screen-right), top row at y. rect must be the
// overlay-flipped rect so faces and glyphs share one x axis.
export function drawSpans({ rect, text, small }, spans, cx, y, unit, { z = 0, shadow = 0x181818, step = 0.000001, tiny = false, inlineCaps = false } = {}) {
  // tiny: MatrixChunky8 (proportional) instead of font_1.
  if (tiny && small) {
    let left = cx - smallSpanWidth(spans, unit) / 2;
    for (const s of spans) {
      // A drawing in letters (pad-art.mjs): each letter a pixel in its own ink, on the text's eight rows.
      if (s.art) {
        s.art.rows.forEach((row, r) => [...row].forEach((ch, c) => {
          const color = s.art.ink[ch];
          if (color === undefined) return;
          if (shadow !== null) rect(left + (c + 1) * unit, y - (r + 1) * unit, z + 2 * step, unit, unit, shadow);
          rect(left + c * unit, y - r * unit, z + step, unit, unit, color);
        }));
        left += (s.art.rows[0].length + 2) * unit;
        continue;
      }
      if (s.badge && DPAD.test(s.badge)) { drawDpad(rect, s.badge, left, y, unit, z, step, shadow, s.lit); left += 8 * unit; continue; }
      if (s.badge || s.cap) {
        const name = s.badge || s.cap;
        const stick = stickSpace(s.badge);
        const bw = (smallBoxWidth(name) + stick) * unit;
        // Sized to the label's own ink: outline, one clear pixel, the ink,
        // one clear pixel, outline — the same on every side.
        const [top, low] = inkRows(name);
        const bottom = y - (low + 2) * unit, bh = (low - top + 5) * unit;
        const textX = left + (2 + stick) * unit + (smallWidth(name) * unit) / 2; // ink starts two in.
        if (s.badge) {
          if (shadow !== null) rect(left + unit, bottom - unit, z + 2 * step, bw, bh, shadow);
          const ink = drawBadgeFace(rect, s, left, bottom, bw, bh, unit, z, step);
          small(name, textX, y, z, unit, ink);
        } else {
          // A coloured cap (the legend's action colour) outlines in its colour;
          // held, any cap lights white.
          const line = s.lit ? 0xffffff : s.color ?? THEME.dim;
          if (shadow !== null) rect(left + unit, bottom - unit, z + 3 * step, bw, bh, shadow);
          rect(left, bottom, z + 2 * step, bw, bh, line);
          rect(left + unit, bottom + unit, z + step, bw - 2 * unit, bh - 2 * unit, 0x15171e);
          const ink = s.lit ? 0xffffff : s.color ?? THEME.text;
          const arrow = SMALL_ARROWS[name];
          if (arrow)
            arrow.forEach((row, r) =>
              [...row].forEach((ch, c) => ch === '#' && rect(left + (2 + c) * unit, y - (2 + r) * unit, z, unit, unit, ink)),
            );
          else small(name, textX, y, z, unit, ink);
        }
        left += bw + unit;
        continue;
      }
      if (!s.text) continue;
      const w = (smallWidth(s.text) + 1) * unit;
      const centre = left + (w - unit) / 2;
      // Between two controls: a small square dot at mid height, not a slash.
      if (s.text.trim() === '/') {
        if (shadow !== null) rect(centre, y - 6 * unit, z + 2 * step, 2 * unit, 2 * unit, shadow);
        rect(centre - unit, y - 5 * unit, z, 2 * unit, 2 * unit, THEME.dim);
        left += w;
        continue;
      }
      if (shadow !== null && s.text.trim()) small(s.text, centre + unit, y - unit, z + 2 * step, unit, shadow);
      small(s.text, centre, y, z, unit, s.color);
      left += w;
    }
    return;
  }
  // A caption follows its key with a three-pixel gap on the shared grid.
  const captionGap = (index) => inlineCaps && spans[index - 1]?.cap && spans[index].text?.startsWith(' ') ? 4 * unit : 0;
  // Inline keycaps leave two clear pixels between glyph ink and outline.
  const extraPad = inlineCaps ? unit : 0;
  const extraWidth = spans.reduce((width, span) => width + (span.cap ? 2 * extraPad : 0), 0);
  let left = cx - (spanWidth(spans, unit) + extraWidth - spans.reduce((sum, _, i) => sum + captionGap(i), 0)) / 2;
  if (inlineCaps) {
    left = Math.round(left / unit) * unit;
    y = Math.round(y / unit) * unit;
  }
  for (const [i, s] of spans.entries()) {
    left -= captionGap(i);
    if (s.art) { left += (s.art.rows[0].length + 2) * unit; continue; } // (drawn only in the small rows)
    if (s.badge && DPAD.test(s.badge)) { drawDpad(rect, s.badge, left, y + unit, unit, z, step, shadow, s.lit); left += 8 * unit; continue; }
    if (s.badge) {
      const bw = badgeWidth(s.badge) * unit;
      if (shadow !== null) rect(left + unit, y - 8 * unit, z + 2 * step, bw, 9 * unit, shadow);
      const ink = drawBadgeFace(rect, s, left, y - 7 * unit, bw, 9 * unit, unit, z, step);
      text(s.badge, left + (bw + stickSpace(s.badge) * unit) / 2, y - unit, z, unit, ink, true);
      left += bw + unit;
      continue;
    }
    if (s.block && s.wire !== undefined) {
      // The build prompt's cursor: a wireframe cube turning in the block's
      // cell (wider than a letter, so it reads at one pixel a unit), green
      // while a builder listens, red when none does (2026-11-08).
      const cx = left + 5 * unit, cy = y - 2 * unit, k = 3 * unit;
      const a = s.turn, b = 0.55 + 0.2 * Math.sin(a * 0.7);
      const ca = Math.cos(a), sa = Math.sin(a), cb = Math.cos(b), sb = Math.sin(b);
      const P = [];
      for (const vx of [-1, 1]) for (const vy of [-1, 1]) for (const vz of [-1, 1]) {
        const x1 = vx * ca + vz * sa, z1 = -vx * sa + vz * ca;
        const y1 = vy * cb - z1 * sb, z2 = vy * sb + z1 * cb;
        const p = 1 / (1 - z2 * 0.18);
        P.push([cx + x1 * k * p, cy + y1 * k * p]);
      }
      const edges = [[0, 1], [2, 3], [4, 5], [6, 7], [0, 2], [1, 3], [4, 6], [5, 7], [0, 4], [1, 5], [2, 6], [3, 7]];
      const dot = (px, py, color, zz) =>
        rect(Math.round(px / unit) * unit, Math.round(py / unit) * unit, zz, unit, unit, color);
      for (const [i, j] of edges) {
        const [[x0, y0], [x1, y1]] = [P[i], P[j]];
        const n = Math.max(1, Math.ceil(Math.max(Math.abs(x1 - x0), Math.abs(y1 - y0)) / unit));
        for (let t = 0; t <= n; t++) {
          const px = x0 + ((x1 - x0) * t) / n, py = y0 + ((y1 - y0) * t) / n;
          if (shadow !== null) dot(px + unit, py - unit, shadow, z + 2 * step);
          dot(px, py, s.wire, z + step);
        }
      }
      left += 11 * unit;
      continue;
    }
    if (s.block && s.bubble !== undefined) {
      // Chat's cursor: a message bubble in the cube's cell, its three dots
      // lighting in turn while the line waits (2026-11-15).
      const art = ['.#######.', '#.......#', '#.......#', '#.......#', '.#######.', '..##.....', '..#......'];
      const dot = (c, r, color, zz) => rect(left + (1 + c) * unit, y + (1 - r) * unit, zz, unit, unit, color);
      art.forEach((row, r) => [...row].forEach((ch, c) => {
        if (ch !== '#') return;
        if (shadow !== null) dot(c + 1, r + 1, shadow, z + 2 * step);
        dot(c, r, s.bubble, z + step);
      }));
      [2, 4, 6].forEach((c, i) => dot(c, 2, i === s.beat ? 0xffffff : s.bubble, z));
      left += 11 * unit;
      continue;
    }
    if (s.block) {
      // The prompt's pink cursor block: output is being spat out here.
      if (shadow !== null) rect(left + unit, y - 8 * unit, z + 2 * step, 6 * unit, 10 * unit, shadow);
      rect(left, y - 7 * unit, z + step, 6 * unit, 10 * unit, 0xff3296);
      left += 7 * unit;
      continue;
    }
    if (s.cap) {
      // An outline a unit thick on a dark ground; the name in the middle.
      // (font_1's row r of a name drawn at y - unit lies from y - r to y - r + 1, in units.)
      const ink = textInkBox(s.cap), bw = capWidth(s.cap) * unit + 2 * extraPad, bh = (ink.bottom - ink.top + 5) * unit + 2 * extraPad;
      const capY = inlineCaps ? y : y - unit;
      const bottom = capY - (ink.bottom + 1) * unit - extraPad;
      const line = s.lit ? THEME.verb : THEME.dim;
      if (shadow !== null) rect(left + unit, bottom - unit, z + 3 * step, bw, bh, shadow);
      rect(left, bottom, z + 2 * step, bw, bh, line);
      rect(left + unit, bottom + unit, z + step, bw - 2 * unit, bh - 2 * unit, 0x15171e);
      text(s.cap, left + extraPad + (2 - ink.left) * unit + ((s.cap.length * 6 - 1) * unit) / 2, capY, z, unit, s.lit ? THEME.verb : THEME.text, true);
      left += bw + unit;
      continue;
    }
    const w = s.text.length * 6 * unit;
    const centre = left + (w - unit) / 2;
    if (shadow !== null && s.text.trim())
      text(s.text, centre + unit, y - unit, z + 2 * step, unit, shadow);
    text(s.text, centre, y, z, unit, s.color);
    left += w;
  }
}

// The ring's words and the prompt they build: colours by role, and colour
// words in their own colour.
const WORDS = {
  red: 0xff6b6b,
  blue: 0x6bb6ff,
  striped: 0xffe066,
  big: THEME.number,
  bigger: THEME.number,
  tiny: THEME.number,
  smaller: THEME.number,
  tall: THEME.number,
  taller: THEME.number,
  spinning: THEME.key,
  spin: THEME.key,
  bouncing: THEME.key,
  bounce: THEME.key,
  walking: THEME.key,
  flying: THEME.key,
  fluffy: THEME.number,
  humming: 0x8be28b,
  hum: 0x8be28b,
  low: 0x8be28b,
  high: 0x8be28b,
  deep: 0x8be28b,
  bright: 0x8be28b,
  ringing: 0x8be28b,
  buzzing: 0x8be28b,
  pulsing: 0x8be28b,
  chiming: 0x8be28b,
  sing: 0x8be28b,
  singing: 0x8be28b,
  make: THEME.dim,
  paint: THEME.dim,
  add: THEME.dim,
  it: THEME.dim,
  a: THEME.dim,
  an: THEME.dim,
};
export function phraseSpans(line, base = THEME.head) {
  return merge(
    [...String(line).matchAll(/([A-Za-z]+)|([^A-Za-z]+)/g)].map(([all, word]) => ({
      text: all,
      color: word ? (WORDS[word.toLowerCase()] ?? base) : THEME.dim,
    })),
  );
}
