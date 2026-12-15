import { KidLisp } from "./kidlisp.mjs";
import { placeMarker } from "./hud-pack.mjs";

// The winter prompt guide is a rotorcraft with the curtain caret for a cabin.
// Each KidLisp face is baked once. The rotors, skids and letters share the pixel grid.

// 🙂 Faces, 8 × 6, light on the block's dark glass.
const FACE_W = 8, FACE_H = 6;
const MOODS = {
  happy: { hue: 0.12, face: `(ink 255 255 255)
(box 1 1 2 2)
(box 5 1 2 2)
(box 1 3 1 1)
(box 6 3 1 1)
(box 2 4 4 1)` },
  love: { hue: 0.92, face: `(ink 255 60 160)
(box 1 1 2 2)
(box 5 1 2 2)
(ink 255 255 255)
(box 1 1 1 1)
(box 5 1 1 1)
(box 2 4 4 1)` },
  giggle: { hue: 0.15, face: `(ink 255 255 255)
(box 0 2 1 1)
(box 1 1 1 1)
(box 2 2 1 1)
(box 5 2 1 1)
(box 6 1 1 1)
(box 7 2 1 1)
(box 2 4 4 2)
(ink 255 90 150)
(box 3 5 2 1)` },
  wonder: { hue: 0.52, face: `(ink 255 255 255)
(box 1 0 2 3)
(box 5 0 2 3)
(box 3 4 2 2)` },
  shy: { hue: 0.88, face: `(ink 255 255 255)
(box 2 2 1 1)
(box 6 2 1 1)
(box 3 5 2 1)
(ink 255 90 150)
(box 0 4 1 1)
(box 7 4 1 1)` },
  sleepy: { hue: 0.7, face: `(ink 255 255 255)
(box 1 2 2 1)
(box 5 2 2 1)
(box 3 5 1 1)` },
  angel: { hue: 0.5, angel: true, face: `(ink 140 235 255)
(box 1 1 2 2)
(box 5 1 2 2)
(ink 255 255 255)
(box 1 1 1 1)
(box 5 1 1 1)
(box 3 4 2 1)` },
};
const ORDER = ["love", "giggle", "wonder", "shy", "happy", "sleepy", "angel"];

// 🧁 Bake each face once.
const baked = new Map();
function face($, mood) {
  if (!baked.has(mood)) {
    let picture = null;
    // The guide can appear over a running KidLisp piece. Bake its face in
    // its own interpreter so parsing the face preserves the piece's program.
    try {
      const faceLisp = new KidLisp();
      const program = faceLisp.parse(MOODS[mood].face);
      picture = $.painting(FACE_W, FACE_H, (p) => faceLisp.evaluate(program, p));
    } catch {}
    baked.set(mood, picture);
  }
  return baked.get(mood);
}

// 🎨 The block's glass, tinted after what it is pointing at.
const GLASS = { signup: [0, 96, 0], login: [0, 0, 128], rax: [0, 40, 60], mail: [60, 20, 40] };

const rainbow = (h) => {
  const a = (((h % 1) + 1) % 1) * 6, f = a - Math.floor(a), q = 1 - f;
  const [r, g, b] = [[1, f, 0], [q, 1, 0], [0, 1, f], [0, q, 1], [f, 0, 1], [1, 0, q]][Math.floor(a) % 6];
  return [Math.round(60 + 195 * r), Math.round(60 + 195 * g), Math.round(60 + 195 * b)];
};

// 🪄 The tour.
export const HOP = 750, SPELL = 1050, HOLD = 2600; // (shared with Aesel the guide, lib/aesel-guide.mjs)
const state = { at: null, from: null, size: null, fromSize: null, target: null, mood: "love", stop: 0, since: 0, saying: "" };
const visits = new Map();
let glowKey = "";
let pose = null, returnFlight = null;

export function isAway() { return pose !== null; }
const glyphs = new Map(); // a letter's width in MatrixChunky8

// `text` is the API's text module ($.text); paintings may not carry one.
export function glyphWidth(text, ch) {
  let cw = glyphs.get(ch);
  if (cw === undefined) {
    cw = text.box(ch, undefined, undefined, undefined, undefined, "MatrixChunky8").box.width;
    glyphs.set(ch, cw);
  }
  return cw;
}

const captionInk = [248, 248, 235], pieceInk = [140, 230, 110];

// ✨ Letters fly from the fairy's mouth to their place in the caption.
// `avoid` holds regions a letter in flight should not cross.
export function spell($, lines, { bx, by, mouthX, mouthY, elapsed, stagger, flight, width, avoid = [] }) {
  let index = 0;
  lines.forEach((l, row) => {
    let lx = bx, column = 0;
    for (const ch of l.text) {
      const age = elapsed - index++ * stagger;
      const cw = width(ch);
      if (age >= 0 && ch !== " ") {
        const travel = Math.min(1, age / flight), settle = 1 - (1 - travel) ** 2;
        const px = Math.round(lerp(mouthX - cw / 2, lx, settle));
        const py = Math.round(lerp(mouthY - 4, by + row * 10, settle) - 2 * Math.sin(Math.PI * travel));
        if (travel === 1 || !avoid.some(r => px < r.x + r.w + 4 && px + cw + 1 > r.x - 4 &&
            py < r.y + r.h + 4 && py + 9 > r.y - 4)) {
          $.ink(9, 13, 23).write(ch, { x: px + 1, y: py + 1 }, undefined, undefined, false, "MatrixChunky8");
          const face = l.highlights?.get(column) ?? captionInk;
          $.ink(...face).write(ch, { x: px, y: py }, undefined, undefined, false, "MatrixChunky8");
        }
      }
      lx += cw;
      column += ch.length;
    }
  });
}

// The shape a target lends the block: its aspect, kept to about the same area.
function shapeOf(target, u) {
  const area = 10 * 11 * u * u;
  const aspect = target.id === "prompt" ? 13 / 15 : Math.max(0.5, Math.min(3.2, target.w / Math.max(1, target.h)));
  const w = Math.max(10 * u, Math.round(Math.sqrt(area * aspect)));
  return { w, h: Math.max(8 * u, Math.round(area / w)) };
}

function place(target, screen, size, u) {
  const b = target, gap = 10 * u;
  const centre = b.x + b.w / 2;
  // Float beside the target on its outer side (never between "Log in" and
  // "I'm new"), level with it.
  let left = centre < screen.width / 2;
  let x = left ? b.x - size.w - gap : b.x + b.w + gap;
  if (x < 4 || x + size.w > screen.width - 4) { left = !left; x = left ? b.x - size.w - gap : b.x + b.w + gap; }
  let y = Math.round(b.y + b.h / 2 - size.h / 2);
  if (x < 4 || x + size.w > screen.width - 4) {
    x = Math.round(centre - size.w / 2); // no room beside: above it, or below
    y = b.y - size.h - gap - 12 > 30 ? b.y - size.h - gap : b.y + b.h + gap + 12;
  }
  const margin = 9 * u; // rotor tips
  x = Math.max(margin, Math.min(screen.width - size.w - margin, x));
  y = Math.max(30, Math.min(screen.height - size.h - 6 * u, y)); // clear of the corner label
  return { x, y };
}

const ease = (t) => t * t * (3 - 2 * t);
const lerp = (a, b, t) => a + (b - a) * t;

export function paint($, regions, home) {
  const { screen, ink } = $;
  const now = performance.now();
  if (returnFlight) { recall($, home); return; }
  const targets = regions.filter(r => r.guide && r.w > 0 && r.h > 0);
  if (!targets.length) return rest($);
  const u = screen.height >= 560 && screen.width >= 480 ? 2 : 1;

  // Next stop.
  if (!state.target || now - state.since > HOP + SPELL + HOLD || !targets.some((t) => t.id === state.target.id)) {
    const last = targets.findIndex(t => t.id === state.target?.id);
    const next = targets[(last + 1) % targets.length];
    const lines = Array.isArray(next.guide) ? next.guide : [next.guide];
    const visit = visits.get(next.id) || 0;
    state.saying = lines[visit % lines.length];
    visits.set(next.id, visit + 1);
    state.stop += 1;
    state.fromSize = state.size || home || shapeOf(next, u);
    state.from = state.at || home || place(next, screen, state.fromSize, u);
    state.target = next;
    state.since = now;
    state.mood = next.id === "signup" ? (state.stop % 4 === 0 ? "angel" : "love") : ORDER[state.stop % ORDER.length];
  }
  const target = (state.target = targets.find((t) => t.id === state.target.id) || state.target); // follow moving buttons
  const size = shapeOf(target, u);
  const preferred = place(target, screen, size, u);
  // Leave room for the rotors, skids and bobbing at the landing site.
  const landing = placeMarker(screen.width, screen.height, {
    x: preferred.x - 10 * u, y: preferred.y - 4 * u, w: size.w + 20 * u, h: size.h + 10 * u,
  }, regions);
  if (!landing) return rest($);
  const to = { x: landing.x + 10 * u, y: landing.y + 4 * u };
  const t = Math.min(1, (now - state.since) / HOP), e = ease(t);
  const dist = Math.hypot(to.x - state.from.x, to.y - state.from.y);
  const flying = t < 1 && dist > screen.width * 0.4;
  const mood = flying ? "angel" : state.mood;
  const m = MOODS[mood];
  const w = Math.round(lerp(state.fromSize.w, size.w, e)), h = Math.round(lerp(state.fromSize.h, size.h, e));
  const lift = Math.sin(Math.PI * t) * Math.min(state.from.y * 0.5, 30 * u, 12 + dist * 0.2);
  const float = Math.round(Math.sin(now / 420) * 2 * u * e);
  const x = Math.round(lerp(state.from.x, to.x, e));
  const flightY = Math.round(lerp(state.from.y, to.y, e) - lift + float);
  const y = $.display?.safeTop ? Math.max($.display.safeTop + 6 * u, flightY) : flightY;
  state.at = to;
  state.size = size;
  if (t >= 1) { state.from = to; state.fromSize = size; }
  const landed = t >= 1;

  pose = { x, y, w, h };
  drawFairy($, pose, u, now, mood, flying, landed ? target.id : null);

  if (landed) {
    pointer($, x, y, w, h, target, now);
    const held = now - state.since - HOP;
    const width = (ch) => glyphWidth($.text, ch);
    const layout = captionLayout(screen, state.saying, width, landing, regions, held);
    if (layout) {
      const { page, bx, by, pageTime, elapsed } = layout;
      drawBubble($, layout.spot, landing);
      const count = page.reduce((n, l) => n + [...l.text].length, 0);
      const flight = Math.min(220, pageTime * 0.2);
      const stagger = Math.min(38, (Math.min(SPELL, pageTime * 0.65) - flight) / Math.max(1, count - 1));
      // Moving glyphs can cross a control on the way to a clear caption.
      spell($, page, { bx, by, mouthX: Math.round(x + w / 2), mouthY: Math.round(y + h / 2 + 2 * u),
        elapsed, stagger, flight, width, avoid: regions });
    }
  }

  glow($, x + w / 2, y + h / 2, m);
  $.needsPaint?.();
  return landed ? target.id : null;
}

// 👈 Inside a piece: fly in under the corner label, say how to get back,
// point at it, then leave. `label` is the label's visible box; `age` is ms
// since the hint began (negative waits); `leaving` sends it off early.
// `text` is the caller's text module, for measuring inside a painting.
// Returns false once it has gone. Draws in place and needs a repaint while true.
const HINT_IN = 700, HINT_HOLD = 3400, HINT_OUT = 500;
export function hint($, label, message, age, text, leaving = null) {
  if (age < 0) return true;
  const { screen } = $;
  const u = screen.height >= 560 && screen.width >= 480 ? 2 : 1;
  const size = { w: 10 * u, h: 9 * u };
  const to = { x: Math.round(label.x + 4 * u), y: Math.round(label.y + label.h + 6 * u) };
  const outAt = leaving ?? HINT_IN + HINT_HOLD;
  const out = Math.max(0, Math.min(1, (age - outAt) / HINT_OUT));
  if (out >= 1) return false;
  const now = performance.now();
  const t = Math.min(1, age / HINT_IN), e = ease(t);
  const from = { x: -size.w - 10 * u, y: to.y + 24 * u };
  const away = { x: -size.w - 10 * u, y: -size.h - 10 * u };
  const float = Math.round(Math.sin(now / 420) * u * e);
  let x = lerp(from.x, to.x, e), y = lerp(from.y, to.y, e) - Math.sin(Math.PI * t) * 8 * u + float;
  if (out > 0) { const o = ease(out); x = lerp(x, away.x, o); y = lerp(y, away.y, o); }
  x = Math.round(x); y = Math.round(y);
  const flying = t < 1 || out > 0;
  drawFairy($, { x, y, ...size }, u, now, flying ? "angel" : "happy", flying, null, 1 - out * 0.8);

  if (t >= 1 && out === 0) {
    pointer($, x, y, size.w, size.h, label, now);
    // The caption sits right of the fairy, letters flying out of its mouth.
    const width = (ch) => glyphWidth(text, ch);
    const lines = [{ text: message, width: [...message].reduce((n, ch) => n + width(ch), 0) }];
    const inset = 6;
    const spot = { x: x + size.w + 9 * u + 2, y: Math.round(y + size.h / 2 - 8) - inset + 3, w: lines[0].width + 1 + 2 * inset, h: 10 + 2 * inset };
    if (spot.x + spot.w > screen.width - 2) spot.x = Math.max(2, screen.width - 2 - spot.w);
    drawBubble($, spot, { x, y, w: size.w, h: size.h });
    spell($, lines, { bx: spot.x + inset, by: spot.y + inset, mouthX: Math.round(x + size.w / 2),
      mouthY: Math.round(y + size.h / 2), elapsed: age - HINT_IN, stagger: 35, flight: 180, width });
  }
  return true;
}

// The block stays recessed until the fairy reaches the live insertion point.
export function socket($, { x, y, w, h }, occupied = false) {
  if (!occupied) $.ink(9, 10, 24).box(x, y, w, h);
  $.ink(31, 32, 56).box(x, y, w, 1).box(x, y, 1, h);
  $.ink(77, 86, 119).box(x, y + h - 1, w, 1).box(x + w - 1, y, 1, h);
}

// Begin at the last painted pose, even when interrupted between two stops.
// The destination follows the caret if someone types or resizes during the zip.
export function recall($, home, occupied = false) {
  if (!pose || !home) return false;
  const now = performance.now();
  returnFlight ??= { from: pose, since: now };
  const { from, since } = returnFlight;
  const t = Math.min(1, (now - since) / 320);
  if (t >= 1) {
    rest($);
    return false;
  }
  const e = ease(t);
  pose = {
    x: Math.round(lerp(from.x, home.x, e)),
    y: Math.round(lerp(from.y, home.y, e)),
    w: Math.round(lerp(from.w, home.w, e)),
    h: Math.round(lerp(from.h, home.h, e)),
  };
  const u = $.screen.height >= 560 && $.screen.width >= 480 ? 2 : 1;
  socket($, home, occupied);
  drawFairy($, pose, u, now, "angel", true, null, 1 - e);
  glow($, pose.x + pose.w / 2, pose.y + pose.h / 2, MOODS.angel);
  return true;
}

// Fits the existing inline result icon slot so its hit area and label stay put.
export function paintSelection(ink, x, y) {
  ink(39, 36, 64).box(x, y, 7, 7);
  ink(122, 221, 237).box(x, y, 7, 7, "outline");
  ink(252, 170, 220).box(x + 2, y + 2, 1, 2).box(x + 4, y + 2, 1, 2);
  ink(247, 245, 239).box(x + 3, y + 4, 1, 1);
}

function drawFairy($, { x, y, w, h }, u, now, mood, flying, targetId, wings = 1) {
  const { ink } = $;
  // Rotor discs change apparent width as the blades turn. The motor pods,
  // offset arms and landing gear stay legible even at one pixel per unit.
  const spin = now / (flying ? 55 : 85);
  for (const side of [-1, 1]) {
    const root = side < 0 ? x : x + w - u;
    const reach = Math.round(5 * u * wings);
    const hub = root + side * reach;
    const armY = y + 2 * u, rotorY = y - 2 * u;
    ink(70, 96, 114).box(Math.min(root, hub), armY, reach + u, 2 * u);
    ink(181, 214, 219).box(hub - u, rotorY + u, 3 * u, 3 * u);
    const blade = Math.round((2 + 2 * Math.abs(Math.cos(spin + side))) * u * wings);
    ink(35, 51, 68).box(hub - blade, rotorY + u, 2 * blade + u, u);
    ink(178, 244, 252).box(hub - blade, rotorY, 2 * blade + u, u);
    ink(...(side < 0 ? [255, 110, 132] : [120, 255, 181])).box(hub, rotorY, u, u);
    const leg = side < 0 ? x + u : x + w - 2 * u;
    ink(102, 136, 157).box(leg, y + h, u, 2 * u);
    ink(208, 223, 226).box(leg - u, y + h + 2 * u, 3 * u, u);
  }

  // ▮ The block: glass tinted after its target, a rainbow ring round it as
  // the curtain caret wears, and inside, what it is pointing at.
  const glass = GLASS[targetId] || [18, 14, 36];
  ink(...glass, 200).box(x, y, w, h);
  if (targetId) interior($, targetId, x, y, w, h, u, now);
  const ring = 2 * (w + h), seg = 4;
  const edge = (pos, len, draw) => {
    for (let k = 0; k < seg; k++) {
      const a = Math.round((len * k) / seg), b = Math.round((len * (k + 1)) / seg);
      ink(...rainbow((pos + a) / ring + now / 2400), 235);
      draw(a, b - a);
    }
  };
  edge(0, w, (a, l) => $.box(x + a, y, l, u));
  edge(w, h, (a, l) => $.box(x + w - u, y + a, u, l));
  edge(w + h, w, (a, l) => $.box(x + w - a - l, y + h - u, l, u));
  edge(2 * w + h, h, (a, l) => $.box(x, y + h - a - l, u, l));
  const f = face($, mood);
  if (f && w >= FACE_W * u && h >= FACE_H * u && wings > 0.15) $.paste(f, Math.round(x + w / 2 - (FACE_W * u) / 2), Math.round(y + h / 2 - (FACE_H * u) / 2), u);
}

// 💬 A comic balloon: rounded corners, and a wedge tail that leaves the side
// facing the fairy and leans toward it. The tail stays in the packed
// rectangle's three-pixel margin, reaching past it only into clear air.
const CORNER = [3, 1, 1], CORNER_IN = [2, 1];
function roundBox($, x, y, w, h, insets) {
  for (let k = 0; k < h; k++) {
    const i = insets[Math.min(k, h - 1 - k)] ?? 0;
    if (w - 2 * i > 0) $.box(x + i, y + k, w - 2 * i, 1);
  }
}

export function drawBubble($, spot, landing) {
  const x = spot.x + 3, y = spot.y + 3, w = spot.w - 6, h = spot.h - 6;
  const paper = [22, 25, 46, 247], edge = [155, 223, 233];
  $.ink(...edge); roundBox($, x, y, w, h, CORNER);
  $.ink(...paper); roundBox($, x + 1, y + 1, w - 2, h - 2, CORNER_IN);

  const tx = landing.x + landing.w / 2, ty = landing.y + landing.h / 2;
  const dx = tx - x - w / 2, dy = ty - y - h / 2;
  const vertical = Math.abs(dy) * w >= Math.abs(dx) * h;
  const span = vertical ? w : h, start = vertical ? x : y;
  const half = Math.min(3, Math.floor((span - 2 * CORNER.length - 2) / 2));
  if (half < 1) return;
  const aim = vertical ? tx : ty;
  // The root sits across from the fairy, kept off the corners and leaning
  // toward the middle so the wedge reads as coming out of the balloon.
  const lo = start + CORNER.length + half, hi = start + span - 1 - CORNER.length - half;
  const along = Math.max(lo, Math.min(hi, Math.round(lerp(start + span / 2, aim, 0.6))));
  const side = Math.sign(vertical ? dy : dx) || 1;
  const base = vertical ? (side > 0 ? y + h - 1 : y) : (side > 0 ? x + w - 1 : x);
  const clear = vertical
    ? (side > 0 ? landing.y - base : base - (landing.y + landing.h))
    : (side > 0 ? landing.x - base : base - (landing.x + landing.w));
  const length = Math.max(3, Math.min(6, clear - 2));
  const tip = along + Math.max(-4, Math.min(4, Math.round((aim - along) * 0.5)));
  const strip = (at, a, b) => vertical ? $.box(a, at, b - a + 1, 1) : $.box(at, a, 1, b - a + 1);
  // Each edge joins the row before it, so a leaning tail has no gaps.
  let pa = along - half, pb = along + half;
  for (let i = 0; i <= length; i++) {
    const p = i / length, c = lerp(along, tip, p), r = half * (1 - p);
    const a = Math.round(c - r), b = Math.round(c + r), at = base + i * side;
    const a0 = Math.min(a, pa + 1), a1 = Math.max(a, pa - 1);
    const b0 = Math.min(b, pb + 1), b1 = Math.max(b, pb - 1);
    if (i > 0) { $.ink(...edge); strip(at, a0, a1); strip(at, b0, b1); }
    if (b0 - a1 >= 2) { $.ink(...paper); strip(at, a1 + 1, b0 - 1); }
    pa = a; pb = b;
  }
}

// Three pixels for the tail, one for the border and four of paper around the words.
const inset = 3 + 1 + 4, margin = 4;
export function captionWidth(screen) {
  return Math.min(screen.width - 2 * (inset + margin) - 1, 208);
}

export function captionLayout(screen, message, width, landing, regions, held, piece, wordColors) {
  const occupied = [...regions, landing];
  const gap = 5;
  const maxWidth = captionWidth(screen);
  for (const wrap of [maxWidth, Math.floor(maxWidth * 0.67), Math.floor(maxWidth * 0.45)]) {
    const lines = wrapCaption(message, width, wrap, piece, wordColors);
    if (!lines.length) continue;
    const w = Math.max(...lines.map(line => line.width)) + 1 + 2 * inset; // includes the shadow
    for (let rows = lines.length; rows > 0; rows--) {
      const h = rows * 10 - 1 + 2 * inset; // (the last line is nine tall with its shadow, not ten)
      const spot = placeMarker(screen.width, screen.height, {
        x: Math.round(landing.x + (landing.w - w) / 2), y: landing.y - h - 3, w, h,
      }, occupied, gap, { safeX: margin, safeY: margin });
      if (!spot) continue;
      const pageTime = (SPELL + HOLD) / Math.ceil(lines.length / rows);
      const index = Math.min(Math.ceil(lines.length / rows) - 1, Math.floor(held / pageTime));
      return { page: lines.slice(index * rows, (index + 1) * rows), spot, bx: spot.x + inset, by: spot.y + inset,
        pageTime, elapsed: held - index * pageTime };
    }
  }
  return null;
}

function wrapCaption(message, width, maxWidth, piece, wordColors) {
  const lines = [];
  let line = "", used = 0, highlights;
  const finish = () => { if (line) lines.push({ text: line, width: used, highlights }); line = ""; used = 0; highlights = undefined; };
  for (const paragraph of message.split("\n")) {
    for (const word of paragraph.split(/\s+/)) {
      const wordWidth = [...word].reduce((n, ch) => n + width(ch), 0);
      if (line && used + width(" ") + wordWidth > maxWidth) finish();
      if (line) { line += " "; used += width(" "); }
      const isPiece = piece && (word === piece || word === piece + ".");
      const colors = wordColors?.[word];
      let wordColumn = 0;
      for (const ch of word) {
        const color = colors?.[wordColumn] ?? (isPiece && ch !== "." ? pieceInk : undefined);
        wordColumn++;
        if (used + width(ch) > maxWidth) finish();
        if (width(ch) <= maxWidth) {
          if (color) (highlights ??= new Map()).set(line.length, color);
          line += ch;
          used += width(ch);
        }
      }
    }
    finish();
  }
  return lines;
}

// What the block holds, after its target: keys, a crosshair, an envelope.
function interior($, key, x, y, w, h, u, now) {
  const { ink } = $;
  if (key === "notepat") {
    const n = Math.max(3, Math.floor(w / (4 * u)));
    for (let k = 1; k < n; k++) ink(255, 255, 255, 70).box(x + Math.round((w * k) / n), y + u, 1, h - 2 * u);
    for (let k = 1; k < n; k++) if (k % 3 !== 0) ink(0, 0, 0, 120).box(x + Math.round((w * k) / n) - u, y + u, 2 * u, Math.round(h * 0.45));
  } else if (key === "rax") {
    const c = [80, 220, 255, 150 + Math.round(60 * Math.sin(now / 200))];
    ink(...c).box(x + Math.floor(w / 2), y + u, 1, h - 2 * u).box(x + u, y + Math.floor(h / 2), w - 2 * u, 1);
  } else if (key === "mail") {
    const steps = Math.floor(w / (2 * u));
    for (let k = 0; k < steps; k++) {
      const d = Math.round((k / steps) * (h / 2));
      ink(255, 255, 255, 80).box(x + k * u, y + u + d, u, u).box(x + w - (k + 1) * u, y + u + d, u, u);
    }
  } else if (key === "mimes") {
    for (let k = 0; k < 5; k++) ink(...rainbow(k / 5 + now / 3000), 70).box(x + Math.round((w * (k + 0.2)) / 5), y + u * 2, Math.max(1, Math.round(w / 8)), h - 4 * u);
  }
}

// A marching dotted line from the block's edge to the target's.
export function pointer($, x, y, w, h, b, now) {
  const near = (v, lo, hi) => Math.max(lo, Math.min(hi, v));
  const cx = x + w / 2, cy = y + h / 2;
  const tx = near(cx, b.x, b.x + b.w), ty = near(cy, b.y, b.y + b.h);
  const sx = near(tx, x, x + w), sy = near(ty, y, y + h);
  const len = Math.hypot(tx - sx, ty - sy);
  if (len < 4) return;
  const step = 3, march = (now / 60) % step;
  const n = Math.min(40, Math.floor(len / step));
  for (let k = 0; k < n; k++) {
    const d = k * step + march;
    if (d >= len) break;
    $.ink(255, 255, 255, 90 + Math.round(120 * (k / n))).box(Math.round(sx + ((tx - sx) * d) / len), Math.round(sy + ((ty - sy) * d) / len), 1, 1);
  }
}

// 💡 The glaze: [x, y, radius, hue] in image uv; a hue of 1 or more is an
// angel's (its ring). Sent only when it changes.
function glow($, cx, cy, m) {
  const { width, height } = $.screen;
  const value = [cx / width, cy / height, 28 / height, (m.angel ? 1 : 0) + m.hue];
  const key = value.map((v) => v.toFixed(3)).join();
  if (key === glowKey) return;
  glowKey = key;
  $.send?.({ type: "glaze:glow", content: value });
}

// The curtain is gone: turn the glass's glow off.
export function rest($) {
  pose = returnFlight = null;
  state.at = state.size = state.target = null;
  if (!glowKey) return;
  glowKey = "";
  $.send?.({ type: "glaze:glow", content: null });
}

export function sim($) {
  if (returnFlight) $.needsPaint?.();
}
