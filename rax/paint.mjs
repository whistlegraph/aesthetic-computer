import { glyphRows as sharedGlyphRows } from './handle-font.mjs';
import { ASK_MARK } from './ask-word.mjs';
// The shared AC font plus the arrow keys, for the controls legend. Rows are
// ten tall and bit 1 is the left column. (handle-font.mjs is served as the
// shared font file itself, so the additions live here.)
const glyphRows = {
  ...sharedGlyphRows,
  '←': [0, 4, 2, 31, 2, 4, 0, 0, 0, 0],
  '→': [0, 4, 8, 31, 8, 4, 0, 0, 0, 0],
  '↑': [0, 4, 14, 21, 4, 4, 4, 4, 0, 0],
  '↓': [0, 4, 4, 4, 4, 21, 14, 4, 0, 0],
};
// Last painted column of a left-aligned font_1 run, including interior advances.
export function textInkWidth(label, keepCase = false) {
  const letters = [...label];
  for (let i = letters.length - 1; i >= 0; i--) {
    const raw = letters[i], letter = keepCase ? raw : raw.toLowerCase();
    const bits = (glyphRows[letter] || glyphRows[raw] || glyphRows['?']).reduce((a,b)=>a|b,0);
    if (bits) return i * 6 + 32 - Math.clz32(bits);
  }
  return 0;
}
// 🔡 A font_1 run set by its ink: each letter's own painted columns with one clear column after, a space three wide.
// The six-column cell leaves a narrow letter (i, l, t, +) in a wide gap, and a run of words reads unevenly spaced
// (2026-12-05, @jeffrey: "the drone + others type is not regularly kerned either"). Returns each letter with the
// column its cell starts at, and the run's whole width in columns.
export function textSet(label, keepCase = false) {
  const letters = []; let pen = 0;
  for (const raw of label) {
    const ch = keepCase ? raw : raw.toLowerCase();
    const bits = (glyphRows[ch] || glyphRows[raw] || glyphRows['?']).reduce((a, b) => a | b, 0);
    if (!bits) { pen += 3; continue; }
    const first = 31 - Math.clz32(bits & -bits), last = 31 - Math.clz32(bits);
    letters.push({ ch: raw, cell: pen - first });
    pen += last - first + 2;
  }
  return { letters, width: Math.max(0, pen - 1) };
}
// 📦 The columns and rows a font_1 label's ink covers in its six-column cells, case kept (a key cap's name): for a box drawn round it with the same clear pixel on every side (highlight.mjs).
export function textInkBox(label) {
  let left = Infinity, right = -Infinity, top = Infinity, bottom = -Infinity;
  [...String(label)].forEach((ch, i) => (glyphRows[ch] || glyphRows['?']).forEach((bits, row) => {
    if (!bits) return;
    top = Math.min(top, row); bottom = Math.max(bottom, row);
    left = Math.min(left, i * 6 + 31 - Math.clz32(bits & -bits)); right = Math.max(right, i * 6 + 31 - Math.clz32(bits));
  }));
  return Number.isFinite(left) ? { left, right, top, bottom } : { left: 0, right: 4, top: 1, bottom: 7 };
}
// font_1 draws row zero one pixel above its origin. Center a sprite on the
// actual ink, including descenders, keeping every edge on a whole pixel.
export function textIconTop(label, keepCase, height) {
  let first = 10, last = -1;
  for (const ch of label) {
    const rows = glyphRows[keepCase ? ch : ch.toLowerCase()] || glyphRows['?'];
    for (let i = 0; i < rows.length; i++) if (rows[i]) {
      first = Math.min(first,i);
      last = Math.max(last,i);
    }
  }
  return last < 0 ? 0 : Math.round((1-first-last+height)/2);
}
import { glyphs as chunky } from './chunky-font.mjs';
import { crossings } from './solids.mjs';

// 🧱 The construction audit, off unless someone turns it on (the view does
// for `localStorage["rax:solids"] = "on"`). With it on, every model's boxes
// are checked for solids that share volume: `report` hears each crossing,
// and a pair that would flicker is wrapped in magenta where it stands.
export const audit = { on: false, report: null };
const AUDIT_INK = 0xff00ff;
// 🌑 The boxes each model was built from, for whoever casts their shadows
// (shadow.mjs): kept beside the model, and let go with it.
const BOXES = new WeakMap();
export const boxesOf = (made) => BOXES.get(made) || null;
import { SKIN_FLOATS, setSkin, OCEAN_SURFACE } from './skin.mjs';
export { skinOf } from './skin.mjs';

// Build pixel rectangles once for both typefaces. Identical horizontal runs
// in adjacent rows share a face, keeping the same raster at any integer scale.
function glyphFaces(rows, width, xoff, top, mask) {
  const rects = [];
  let previous = new Map();
  rows.forEach((bits, row) => {
    const current = new Map();
    for (let col = 0; col < width;) {
      if (!(bits & mask(col))) { col++; continue; }
      const start = col++;
      while (col < width && (bits & mask(col))) col++;
      const key = start * (width + 1) + col;
      let face = previous.get(key);
      if (face) {
        face.y = top - row;
        face.h++;
      } else {
        face = { left: xoff + start, right: xoff + col, y: top - row, h: 1 };
        rects.push(face);
      }
      current.set(key, face);
    }
    previous = current;
  });
  return rects;
}
export const smallGlyphs = Object.fromEntries(Object.entries(chunky).map(([ch, glyph]) => {
  const [width, height, xoff, yoff, advance, rows] = glyph;
  return [ch, { advance, rects: glyphFaces(rows, width, xoff, yoff + height - 8, col => 0x80 >> col) }];
}));
// 🗣️ The mark of an Aesel ask, Rax's own speech bubble (2026-12-14: an ask is not a ticket, ask-word.mjs).
// Shared by the ask strip and the chat receipt; drawn wherever the text has ASK_MARK.
export { ASK_MARK };
export const askFaces = glyphFaces([
  0b01111111110,
  0b11111111111,
  0b11011011011,
  0b11111111111,
  0b01111111110,
  0b00111000000,
  0b00100000000,
], 11, 0, 0, col => 1 << (10 - col));
smallGlyphs[ASK_MARK] = { advance: 12, rects: askFaces };
export const textGlyphs = Object.fromEntries(Object.entries(glyphRows).map(([ch, rows]) =>
  [ch, glyphFaces(rows, 6, 0, 0, col => 1 << col)]));

export const smallWidth = (value) => {
  let width = -1;
  for (const ch of String(value)) width += (smallGlyphs[ch] || smallGlyphs['?']).advance;
  return width;
};

export const INK = 0x181818,
  PAPER = 0xffffff;
export const rgb = (color) => [
  ((color >> 16) & 255) / 255,
  ((color >> 8) & 255) / 255,
  (color & 255) / 255,
];
// The @ is index zero, even when the handle follows a prefix.
export function handleInk(colors, index) {
  if (!colors?.length) return index === 0 ? 0xff69b4 : 0xc498ff;
  const saved = colors?.[index];
  return saved ? (saved.r << 16) | (saved.g << 8) | saved.b : PAPER;
}
export const tint = (color, light) =>
  (Math.round(((color >> 16) & 255) * light) << 16) |
  (Math.round(((color >> 8) & 255) * light) << 8) |
  Math.round((color & 255) * light);

// Models contain only solid triangles. Text uses Oskiewar's exact block glyphs.
const modelScratch = [], skinScratch = []; let modelDepth = 0;
// 🧊 A model made again every frame and used only inside that frame can pass `keep` (an object the caller holds): it is copied into the buffer kept there instead of a new one. New buffers of this size, a megabyte a frame between the wash, the clock and the frame chart, made V8 stop a frame for a whole collection every few seconds (2026-12-20, the Linux app: "external memory pressure", 24 to 60 ms each).
const kept = (keep, name, from, n) => {
  let room = keep[name];
  if (!room || room.length < n) room = keep[name] = new Float32Array(Math.max(n, Math.ceil((room?.length || 0) * 1.5)));
  room.set(from.subarray(0, n));
  return room.subarray(0, n);
};
export function model(build, decorateRects, keep) {
  // Written straight into a growing float buffer: overlays rebuild every
  // frame, and per-vertex arrays and spreads made them a garbage storm that
  // stuttered the room while a build streamed (2026-11-08).
  // 🧺 The buffer it grows in is kept and used again (one for each depth of a model made inside a model): a new one for every model was sixteen kilobytes at the least and three times a big mesh's own size, some forty times a frame, which was most of the 25 MB a second a page gave the collector (2026-12-05, sixteen windows on one machine). Only the mesh itself, cut to its size at the end, is new.
  const level = modelDepth++;
  let data = modelScratch[level] || (modelScratch[level] = new Float32Array(4096)),
    n = 0;
  const room = (k) => {
    if (n + k <= data.length) return;
    const grown = new Float32Array(Math.max(data.length * 2, n + k));
    grown.set(data);
    data = modelScratch[level] = grown;
  };
  // Animated reflections can generate new colours indefinitely. Unpack
  // them into the output without retaining a table of every colour seen.
  const vertex = (x, y, z, color) => {
    data[n++] = x;
    data[n++] = y;
    data[n++] = z;
    data[n++] = ((color >> 16) & 255) / 255;
    data[n++] = ((color >> 8) & 255) / 255;
    data[n++] = (color & 255) / 255;
  };
  const field = (p, ink) => {
    data[n++] = p[0];
    data[n++] = p[1];
    data[n++] = p[2];
    data[n++] = ink[0];
    data[n++] = ink[1];
    data[n++] = ink[2];
  };
  // 🌈 A colour, or one for each corner ([a, b, c]; a quad's [a, b, c, d]): the
  // screen blends between corners, so a gradient costs what a flat face does.
  // 🖼️ `skin` ({ texture: key, uv: [[u, v] a corner] }) lays a texture over
  // it, multiplied by the colour (white shows the texture as it is).
  // The arena can leave a large vertex buffer behind. Grow texture scratch
  // independently and clear only the gaps between textured triangles.
  let skin = skinScratch[level], skinEnd = 0;
  const skinRoom = (at, size) => {
    const end = at + size;
    if (!skin || end > skin.length) {
      const grown = new Float32Array(Math.max(skin ? skin.length * 2 : 256, end));
      if (skinEnd) grown.set(skin.subarray(0, skinEnd));
      skin = skinScratch[level] = grown;
    }
    if (at > skinEnd) skin.fill(-1, skinEnd, at);
    skinEnd = end;
  };
  const tri = (a, b, c, color, wear = null) => {
    const each = Array.isArray(color);
    room(18);
    // The sea carries continuous slope and foam attributes in its colour slots.
    const ocean = wear?.texture === OCEAN_SURFACE;
    if (wear && (wear.texture >= 0 || ocean)) {
      const at = (n / 18) * SKIN_FLOATS, uv = wear.uv || [[0, 0], [1, 0], [1, 1]];
      skinRoom(at, SKIN_FLOATS);
      skin[at] = wear.texture;
      for (let k = 0; k < 3; k++) { skin[at + 1 + k * 2] = uv[k][0]; skin[at + 2 + k * 2] = uv[k][1]; }
    }
    if (ocean) {
      field(a, color[0]); field(b, color[1]); field(c, color[2]);
    } else {
      vertex(a[0], a[1], a[2], each ? color[0] : color);
      vertex(b[0], b[1], b[2], each ? color[1] : color);
      vertex(c[0], c[1], c[2], each ? color[2] : color);
    }
  };
  // (A quad's corners a, b, c, d take the texture's top-left, top-right,
  // bottom-right and bottom-left unless `uv` says otherwise.)
  const quad = (a, b, c, d, color, wear = null) => {
    const each = Array.isArray(color);
    if (!wear) {
      room(36);
      vertex(a[0], a[1], a[2], each ? color[0] : color);
      vertex(b[0], b[1], b[2], each ? color[1] : color);
      vertex(c[0], c[1], c[2], each ? color[2] : color);
      vertex(a[0], a[1], a[2], each ? color[0] : color);
      vertex(c[0], c[1], c[2], each ? color[2] : color);
      vertex(d[0], d[1], d[2], each ? color[3] : color);
      return;
    }
    const uv = wear.uv || [[0, 0], [1, 0], [1, 1], [0, 1]];
    tri(a, b, c, each ? [color[0], color[1], color[2]] : color, { texture: wear.texture, uv: [uv[0], uv[1], uv[2]] });
    tri(a, c, d, each ? [color[0], color[2], color[3]] : color, { texture: wear.texture, uv: [uv[0], uv[2], uv[3]] });
  };
  // The pool builder streams adjacent rows. Consume all four points before
  // it reuses the row, without temporary colour, texture and UV arrays.
  const waterFace = (a, b, c, at) => {
    skin[at] = OCEAN_SURFACE;
    skin[at+1] = a.uv[0]; skin[at+2] = a.uv[1];
    skin[at+3] = b.uv[0]; skin[at+4] = b.uv[1];
    skin[at+5] = c.uv[0]; skin[at+6] = c.uv[1];
    field(a.p, a.field);
    field(b.p, b.field);
    field(c.p, c.field);
  };
  const waterQuad = (a, b, c, d) => {
    const at = (n / 18) * SKIN_FLOATS;
    room(36);
    skinRoom(at, 2 * SKIN_FLOATS);
    waterFace(a, b, c, at);
    waterFace(a, c, d, at + SKIN_FLOATS);
  };
  const flatRect = (x, y, z, w, h, ink) => {
    const X = x + w,
      Y = y + h;
    room(36);
    vertex(x, y, z, ink);
    vertex(X, y, z, ink);
    vertex(X, Y, z, ink);
    vertex(x, y, z, ink);
    vertex(X, Y, z, ink);
    vertex(x, Y, z, ink);
  };
  const rect = decorateRects ? decorateRects(flatRect) : flatRect;
  let solids = audit.on ? [] : null;
  const built = [];
  const box = (x, y, z, w, h, d, color, side = color, top = PAPER, topSkin) => {
    solids?.push({ x, y, z, w, h, d, color });
    if (solids !== false) built.push({ x, y, z, w, h, d });
    // Broad ambient light keeps color on shadow faces; tops retain their material.
    if (side === INK && color !== INK) side = tint(color, 0.72);
    if (top === PAPER) top = color;
    const a = x - w / 2,
      b = x + w / 2,
      c = y - h / 2,
      e = y + h / 2,
      f = z - d / 2,
      g = z + d / 2;
    quad([a, c, f], [b, c, f], [b, e, f], [a, e, f], color);
    quad([b, c, g], [a, c, g], [a, e, g], [b, e, g], tint(color, 0.94));
    quad([a, c, g], [a, c, f], [a, e, f], [a, e, g], side);
    quad([b, c, f], [b, c, g], [b, e, g], [b, e, f], side);
    quad([a, e, f], [b, e, f], [b, e, g], [a, e, g], top, topSkin);
    quad([a, c, g], [b, c, g], [b, c, f], [a, c, f], side);
  };
  // AC's font_1, lowercase as written: 6 columns, 10 rows, bit 0 leftmost.
  const letterAt = (faces, left, y, z, unit, color) => {
    for (const face of faces)
      rect(-left - face.right * unit, y + face.y * unit, z, (face.right - face.left) * unit, face.h * unit, color);
  };
  const text = (value, x, y, z, unit, color, keepCase = false) => {
    const string = String(value)
      .replaceAll('·', '-')
      .replaceAll('—', '-');
    let left = x - ((string.length * 6 - 1) * unit) / 2;
    for (const raw of string) {
      const letter = keepCase ? raw : raw.toLowerCase();
      letterAt(textGlyphs[letter] || textGlyphs[raw] || textGlyphs['?'], left, y + unit, z, unit, color);
      left += 6 * unit;
    }
  };
  const handleText = (value, x, y, z, unit, colors) => {
    const string = String(value);
    let left = x - ((string.length * 6 - 1) * unit) / 2;
    [...string].forEach((letter, index) => {
      const color = handleInk(colors, index);
      letterAt(textGlyphs[letter] || textGlyphs['?'], left, y, z, unit, color);
      left += 6 * unit;
    });
  };
  // MatrixChunky8 for small text: proportional, 8px tall, centred at x like text().
  const small = (value, x, y, z, unit, color, clipLeft = -Infinity, clipRight = Infinity, bottom = -Infinity, top = Infinity) => {
    const string = String(value);
    let left = x - (smallWidth(string) * unit) / 2;
    for (const ch of string) {
      const { advance, rects } = smallGlyphs[ch] || smallGlyphs['?'];
      for (const face of rects) {
        const x0 = Math.max(clipLeft, left + face.left * unit);
        const x1 = Math.min(clipRight, left + face.right * unit);
        const y0 = Math.max(bottom, y + face.y * unit);
        const y1 = Math.min(top, y + (face.y + face.h) * unit);
        if (x1 > x0 && y1 > y0) rect(-x1, y0, z, x1 - x0, y1 - y0, color);
      }
      left += advance * unit;
    }
  };
  // 🌑 A box a model casts as its shadow without drawing it: for a shape made of triangles (a body's soft parts in view.mjs), which has no boxes of its own to cast.
  const hull = (x, y, z, w, h, d) => { if (solids !== false) built.push({ x, y, z, w, h, d }); };
  // A batched HUD can measure a single label after clipping and dithering.
  try {
  build({ tri, quad, waterQuad, rect, box, text, handleText, small, hull,
    inkOffset: () => n, inkSince: start => data.subarray(start, n) });
  if (solids && solids.length > 1) {
    const found = crossings(solids);
    if (found.length) audit.report?.(found);
    const marked = new Set(found.filter((c) => c.flickers).flatMap((c) => [c.a, c.b]));
    solids = false; // the marks are not themselves audited, and cast nothing
    for (const s of marked) box(s.x, s.y, s.z, s.w + 0.01, s.h + 0.01, s.d + 0.01, AUDIT_INK, AUDIT_INK, AUDIT_INK);
  }
  const made = keep ? kept(keep, 'data', data, n) : data.slice(0, n);
  if (built.length) BOXES.set(made, built);
  if (skinEnd) {
    skinRoom((n / 18) * SKIN_FLOATS, 0); // Include trailing rectangles and text.
    setSkin(made, keep ? kept(keep, 'skin', skin, skinEnd) : skin.slice(0, skinEnd));
  }
  return made;
  } finally { modelDepth--; }
}
