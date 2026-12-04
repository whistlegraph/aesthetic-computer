// 🟥🟩🟦 The rax mark: "raX" in the Pixel face's own glyphs (aesel/pixel.woff),
// read pixel by pixel. The X is an axis gizmo: its "\" is the X axis (red), its
// "/" the Z axis (blue), alternating where they cross, and a green bar across
// its middle is Y. The r is AC pink in runs (memory, read in rows), the a is
// jungle confetti (random access), and a row of either may slip a pixel
// (fragmentation), never into a neighbour. ".ac" after it is pink and purple.
// (2026-12-03, @jeffrey: "color / brand the RAX where the x is blue red green
// like an xyz lines" … "ac pink jungle glitch with a drop shadow" … "the .ac
// can be pink and purple".)
//
// raxMark() gives the pixels (for the game's HUD, view.mjs); raxMarkSVG() a
// crisp <svg> whose every colour is a CSS variable, defaults as fallbacks:
//   --raxmark-ink paints the whole mark one colour (mono, for AC embeds);
//   --raxmark-r, --raxmark-a, --raxmark-dot a whole letter (or ".ac");
//   --raxmark-x, --raxmark-y, --raxmark-z an axis; --raxmark-r-b0 … one palette slot;
//   --raxmark-shadow the drop shadow (transparent for none).

import { glyphs as chunky } from './chunky-font.mjs';

// Each glyph is a cell 6 wide on a 10-row body; lowercase sits on its baseline.
const GLYPHS = {
  R: ['#####.', '#....#', '#....#', '#....#', '#####.', '#..#..', '#...#.', '#...#.', '#....#', '#....#'],
  A: ['..##..', '.#..#.', '.#..#.', '#....#', '#....#', '######', '#....#', '#....#', '#....#', '#....#'],
  X: ['#....#', '#....#', '.#..#.', '.#..#.', '..##..', '..##..', '.#..#.', '.#..#.', '#....#', '#....#'],
  r: ['#.###.', '##...#', '#....#', '#.....', '#.....', '#.....', '#.....', '#.....'],
  a: ['.####.', '#....#', '.....#', '.#####', '#....#', '#....#', '#...##', '.###.#'],
  x: ['#....#', '#....#', '.#..#.', '..##..', '..##..', '.#..#.', '#....#', '#....#'],
  c: ['.####.', '#....#', '#.....', '#.....', '#.....', '#.....', '#....#', '.####.'],
  '.': ['##', '##'],
};
const BODY = 10;

const AXES = { x: '#e5322d', y: '#2fbf3a', z: '#3a5bff' };
// (The tiny mark's letters neon: each colour lifted until its strongest channel is full. 2026-12-03, @jeffrey: "the raX label can be more bright still".)
const bright = (hex) => {
  const lift = [1, 3, 5].map((i) => parseInt(hex.slice(i, i + 2), 16)), k = 255 / Math.max(1, ...lift);
  const c = lift.map((v) => Math.min(255, v * k)), low = Math.min(...c), push = low > 40 ? (255 - 40) / Math.max(1, 255 - low) : 1; // (… "more neon colors to make it high contrast": and as saturated as its hue allows, its weakest channel pushed down to 40)
  return '#' + c.map((v) => Math.max(0, Math.round(255 - (255 - v) * push)).toString(16).padStart(2, '0')).join('');
};
const NEON = { x: '#ff2e4d', y: '#39ff6a', z: '#3d8bff' }; // (the tiny mark's axes)
// "runs" reads a letter row by row in runs of one colour with an accent now and
// then; "scatter" is a colour per pixel.
const PALETTES = {
  r: { mode: 'runs', base: ['#e7bedf', '#d9a6cf', '#f3d9ee'], accent: ['#ff5ff0'], accentChance: 0.1 },
  a: { mode: 'scatter', base: ['#ff2bd6', '#39ff14', '#00e5ff', '#ffe600', '#1fa83a', '#ff6a00', '#a45bff'] },
  dot: { mode: 'scatter', base: ['#ff5ff0', '#e7bedf', '#b967ff', '#8a4fff', '#d9a6cf'] },
};

function random(seed) {
  let s = seed >>> 0 || 1;
  return () => (s = (s * 1103515245 + 12345) & 0x7fffffff) / 0x7fffffff;
}

// Slots ("b0", "c1") rather than colours, so the SVG can name each one.
function paletteSlots(cells, palette, rnd) {
  const base = () => 'b' + Math.floor(rnd() * palette.base.length);
  if (palette.mode === 'scatter') return cells.map(() => base());
  const order = cells.map((_, i) => i).sort((i, j) => cells[i][1] - cells[j][1] || cells[i][0] - cells[j][0]);
  const slots = new Array(cells.length);
  let run = 0, held;
  for (const i of order) {
    if (rnd() < palette.accentChance) { slots[i] = 'c' + Math.floor(rnd() * palette.accent.length); continue; }
    if (run <= 0) { held = base(); run = 2 + Math.floor(rnd() * 3); }
    run--;
    slots[i] = held;
  }
  return slots;
}

const colorOf = (role, slot) => {
  if (!slot) return AXES[role];
  const palette = PALETTES[role];
  return (slot[0] === 'b' ? palette.base : palette.accent)[+slot.slice(1)];
};

// → { w, h, pixels: [{ x, y, role, slot, color }] }, y counted down from the top.
// role is r, a, x, y, z or dot.
export function raxMark({ word = 'raX', suffix = '', seed = 5, glitch = 0.3, gap = 2, shadow = true } = {}) {
  const rnd = random(seed);
  const letters = []; // { role, pixels: [{x, y, role, slot}] }
  let pen = 0;
  const place = (ch, role) => {
    const rows = GLYPHS[ch], top = ch === '.' ? BODY - 2 : BODY - rows.length;
    const cells = [];
    rows.forEach((row, y) => [...row].forEach((v, x) => { if (v === '#') cells.push([pen + x, top + y]); }));
    const width = rows[0].length;
    let pixels;
    if (role === 'X') {
      const mid = rows.length / 2 - 1;
      pixels = cells.map(([x, y]) => {
        const c = x - pen, r = y - top;
        const axis = r === mid ? (c === 2 ? 'x' : 'z') : r === mid + 1 ? (c === 3 ? 'x' : 'z') : (r < mid) === (c < 3) ? 'x' : 'z';
        return { x, y, role: axis };
      });
      for (let c = 0; c < width; c++) pixels.push({ x: pen + c, y: top + mid + 1, role: 'y' });
    } else {
      const slots = paletteSlots(cells, PALETTES[role], rnd);
      pixels = cells.map(([x, y], k) => ({ x, y, role, slot: slots[k] }));
    }
    letters.push({ role, glitchable: role === 'r' || role === 'a', pixels });
    pen += width + (ch === '.' ? 1 : gap);
  };
  place(word[0], 'r');
  place(word[1], 'a');
  place(word[2], 'X');
  for (const ch of suffix) place(ch, 'dot');

  // A glitched row slips a pixel, unless it (or its shadow) would come within a
  // clear column of a neighbour, or out past the left edge.
  const reach = shadow ? 1 : 0;
  const span = (pixels, y) => {
    let lo = Infinity, hi = -Infinity;
    for (const p of pixels) if (p.y === y) { lo = Math.min(lo, p.x); hi = Math.max(hi, p.x + reach); }
    return lo === Infinity ? null : [lo, hi];
  };
  letters.forEach((letter, i) => {
    if (!letter.glitchable) return;
    for (let y = 0; y < BODY; y++) {
      if (!(glitch && rnd() < glitch)) continue;
      const d = rnd() < 0.5 ? -1 : 1;
      const moved = letter.pixels.map(p => (p.y === y ? { ...p, x: p.x + d } : p));
      const m = span(moved, y);
      if (!m || m[0] < 0) continue;
      const clear = letters.every((other, j) => {
        if (j === i) return true;
        const o = span(other.pixels, y);
        return !o || m[1] < o[0] - 1 || m[0] > o[1] + 1;
      });
      if (clear) letter.pixels = moved;
    }
  });

  const pixels = letters.flatMap(l => l.pixels).map(p => ({ ...p, color: colorOf(p.role, p.slot) }));
  return { w: pen - (suffix ? 1 : gap) + reach, h: BODY + reach, pixels };
}

// 🔬 The tiny mark, in MatrixChunky8 (the HUD's small face, chunky-font.mjs):
// "rax.ac" at seven rows. Its X is three wide, so a bar across would make it an
// H: there the green Y is the one pixel where "\" (red) crosses "/" (blue).
// The letters stand a pixel apart, as the face sets them, so no row slips.
// (2026-12-03, @jeffrey: "a tiny version thats matrixchunky8 based for the qr
// label on top right".)
export function raxMarkTiny({ text = 'raX', suffix = '', seed = 5 } = {}) {
  const rnd = random(seed), ascent = 8, pixels = [];
  let pen = 0, top = ascent;
  [...text, ...suffix].forEach((ch, i) => {
    const [width, height, , yoff, advance, rows] = chunky[ch];
    const role = i < text.length ? ['r', 'a', 'X'][i] : 'dot', y0 = ascent - yoff - height;
    const cells = [];
    rows.forEach((bits, r) => { for (let c = 0; c < width; c++) if (bits & (0x80 >> c)) cells.push([pen + c, y0 + r]); });
    if (role === 'X') {
      const mid = Math.floor(height / 2);
      for (const [x, y] of cells) {
        const c = x - pen, r = y - y0;
        pixels.push({ x, y, role: r === mid ? 'y' : (r < mid) === (c < width / 2) ? 'x' : 'z' });
      }
    } else {
      const slots = paletteSlots(cells, PALETTES[role], rnd);
      cells.forEach(([x, y], k) => pixels.push({ x, y, role, slot: slots[k] }));
    }
    top = Math.min(top, y0);
    pen += advance;
  });
  for (const p of pixels) p.y -= top;
  // (At this size the axes are neon, so a three-pixel X still reads as red, green and blue: 2026-12-03, @jeffrey: "maybe x need to be more neon at that tiny scale".)
  return { w: pen - 1, h: ascent - 1 - top, pixels: pixels.map(p => ({ ...p, color: p.slot ? bright(colorOf(p.role, p.slot)) : NEON[p.role] })) };
}

// The CSS for raxMarkSVG's classes: each colour a variable, its default the fallback.
export function raxMarkCSS(shadow = '#000') {
  const fill = (name, group, value) => `fill:var(--raxmark-${name},var(--raxmark-${group},var(--raxmark-ink,${value})))`;
  const rules = [];
  for (const [role, palette] of Object.entries(PALETTES)) {
    palette.base.forEach((c, i) => rules.push(`.rax-${role}b${i}{${fill(`${role}-b${i}`, role, c)}}`));
    (palette.accent || []).forEach((c, i) => rules.push(`.rax-${role}c${i}{${fill(`${role}-c${i}`, role, c)}}`));
  }
  for (const [axis, c] of Object.entries(AXES)) rules.push(`.rax-${axis}{${fill(axis, axis, c)}}`);
  rules.push(`.rax-s{fill:var(--raxmark-shadow,${shadow})}`);
  return rules.join('');
}

// A crisp <svg> of the mark, `unit` CSS pixels to a mark pixel; or with `em`,
// sized in ems so a mark pixel is a pixel of the Pixel face at the font size
// around it (sixteen to the em), its foot on the baseline.
export function raxMarkSVG({ unit = 4, em = false, label = 'rax', shadow = '#000', ...options } = {}) {
  const mark = raxMark({ ...options, shadow: !!shadow });
  const size = em
    ? `width:${mark.w / 16}em;height:${mark.h / 16}em;vertical-align:-${(mark.h - 10) / 16}em`
    : `width:${mark.w * unit}px;height:${mark.h * unit}px`;
  const rect = (x, y, cls) => `<rect class="${cls}" x="${x}" y="${y}" width="1" height="1"/>`;
  const shade = shadow ? mark.pixels.map(p => rect(p.x + 1, p.y + 1, 'rax-s')).join('') : '';
  const face = mark.pixels.map(p => rect(p.x, p.y, 'rax-' + p.role + (p.slot || ''))).join('');
  return `<svg class="rax-mark" viewBox="0 0 ${mark.w} ${mark.h}" width="${mark.w * unit}" height="${mark.h * unit}" ` +
    `style="${size}" shape-rendering="crispEdges" role="img" aria-label="${label}">` +
    `<style>${raxMarkCSS(shadow || 'transparent')}</style>${shade}${face}</svg>`;
}
