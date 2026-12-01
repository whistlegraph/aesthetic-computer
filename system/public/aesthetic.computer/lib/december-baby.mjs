// 🧚 December Baby, the prompt block fairy, on the prompt's curtain in winter.
// Its body is the curtain's caret: a block in a rainbow ring, with a face.
// It flits from one thing you can tap to the next (the prompt, "I'm new", the
// handle, MIMEs, rax, notepat…), taking that thing's shape as it lands: a
// button, a crosshair, piano keys, an envelope. Its word for the thing drops
// in loose above it, letter by letter, and a marching dotted line points the
// way. A visitor who is not signed in is shown "I'm new" at every other stop.
//
// Faces are KidLisp, run once into 8 × 6 paintings and pasted at 1×, 2× or
// 3× by screen size; everything else is a few dozen boxes a frame. The fairy
// also lights the prompt's glaze: a glow of its mood's hue on the glass where
// it is, and a ring of light when it is an angel.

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
  grumpy: { hue: 0.02, face: `(ink 255 255 255)
(box 0 0 2 1)
(box 2 1 1 1)
(box 6 0 2 1)
(box 5 1 1 1)
(box 1 2 2 1)
(box 5 2 2 1)
(box 2 4 4 1)
(box 1 5 1 1)
(box 6 5 1 1)` },
  crying: { hue: 0.58, face: `(ink 255 255 255)
(box 0 1 3 1)
(box 5 1 3 1)
(box 2 4 4 2)
(ink 90 200 255)
(box 1 2 1 3)
(box 6 2 1 3)` },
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
    try { picture = $.painting(FACE_W, FACE_H, (p) => { p.kidlisp(0, 0, FACE_W, FACE_H, MOODS[mood].face); }); } catch {}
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
const HOP = 750, SPELL = 700, HOLD = 2600; // ms: flight, the word dropping in, holding
const state = { at: null, from: null, size: null, fromSize: null, target: null, mood: "love", stop: 0, tour: 0, since: 0 };
let glowKey = "", lastPaint = 0;
const glyphs = new Map(); // a letter's width in MatrixChunky8

// The shape a target lends the block: its aspect, kept to about the same area.
function shapeOf(target, u) {
  const area = 10 * 11 * u * u;
  const aspect = target.key === "prompt" ? 13 / 15 : Math.max(0.5, Math.min(3.2, target.box.w / Math.max(1, target.box.h)));
  const w = Math.max(10 * u, Math.round(Math.sqrt(area * aspect)));
  return { w, h: Math.max(8 * u, Math.round(area / w)) };
}

function place(target, screen, size, u) {
  const b = target.box, gap = 10 * u;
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
  x = Math.max(4, Math.min(screen.width - size.w - 4, x));
  y = Math.max(30, Math.min(screen.height - size.h - 4, y)); // clear of the corner label
  return { x, y };
}

function pick(targets, signedOut) {
  const join = targets.find((t) => t.key === "signup");
  if (signedOut && join && state.stop % 2 === 0) return join;
  const others = targets.filter((t) => t !== join || !signedOut);
  if (!others.length) return join || null;
  state.tour += 1;
  return others[state.tour % others.length];
}

const ease = (t) => t * t * (3 - 2 * t);
const lerp = (a, b, t) => a + (b - a) * t;

export function paint($, targets, { signedOut = false } = {}) {
  const { screen, ink } = $;
  const now = performance.now();
  lastPaint = now;
  targets = targets.filter((t) => t?.box && t.box.w > 0);
  if (!targets.length) return rest($);
  const u = screen.height >= 560 && screen.width >= 480 ? 2 : 1;

  // Next stop.
  if (!state.target || now - state.since > HOP + SPELL + HOLD || !targets.some((t) => t.key === state.target.key)) {
    const next = pick(targets.filter((t) => t.key !== state.target?.key || targets.length === 1), signedOut) || targets[0];
    state.stop += 1;
    state.fromSize = state.size || shapeOf(next, u);
    state.from = state.at || place(next, screen, state.fromSize, u);
    state.target = next;
    state.since = now;
    state.mood = next.key === "signup" ? (state.stop % 4 === 0 ? "angel" : "love") : ORDER[state.stop % ORDER.length];
  }
  const target = (state.target = targets.find((t) => t.key === state.target.key) || state.target); // follow moving buttons
  const size = shapeOf(target, u);
  const to = place(target, screen, size, u);
  const t = Math.min(1, (now - state.since) / HOP), e = ease(t);
  const dist = Math.hypot(to.x - state.from.x, to.y - state.from.y);
  const flying = t < 1 && dist > screen.width * 0.4;
  const mood = flying ? "angel" : state.mood;
  const m = MOODS[mood];
  const w = Math.round(lerp(state.fromSize.w, size.w, e)), h = Math.round(lerp(state.fromSize.h, size.h, e));
  const lift = Math.sin(Math.PI * t) * Math.min(30 * u, 12 + dist * 0.2);
  const float = Math.round(Math.sin(now / 420) * 2 * u);
  const x = Math.round(lerp(state.from.x, to.x, e));
  const y = Math.round(lerp(state.from.y, to.y, e) - lift + float);
  state.at = to;
  state.size = size;
  if (t >= 1) { state.from = to; state.fromSize = size; }
  const landed = t >= 1;

  // 🪽 Wings: two thin pairs of light, flapping, behind the block.
  const flap = Math.abs(Math.sin(now / (flying ? 70 : 160)));
  const span = (3 + 2 * flap) * u;
  for (const side of [-1, 1]) {
    const root = side < 0 ? x : x + w;
    for (let i = 0; i < 4; i++) {
      const len = Math.round(span * (1 - i / 4));
      const wx = side < 0 ? root - len : root;
      ink(140, 235, 255, 150 - i * 25).box(wx, y + Math.round(h * 0.3) - (i + 1) * u, len, u); // upper wing, swept up
      if (i < 3) ink(255, 120, 200, 130 - i * 30).box(side < 0 ? root - Math.round(len * 0.7) : root, y + Math.round(h * 0.55) + i * u, Math.round(len * 0.7), u); // lower
    }
  }

  // ▮ The block: glass tinted after its target, a rainbow ring round it as
  // the curtain caret wears, and inside, what it is pointing at.
  const glass = landed && GLASS[target.key] || [18, 14, 36];
  ink(...glass, 200).box(x, y, w, h);
  if (landed) interior($, target.key, x, y, w, h, u, now);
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
  if (f) $.paste(f, Math.round(x + w / 2 - (FACE_W * u) / 2), Math.round(y + h / 2 - (FACE_H * u) / 2), u);

  // 😇 An angel wears a rainbow line for a halo.
  if (m.angel) {
    const hy = y - 4 * u + Math.round(Math.sin(now / 300) * u);
    for (let k = 0; k < 6; k++) ink(...rainbow(k / 6 + now / 1200), 230).box(x + Math.round(w * 0.2) + Math.round((w * 0.6 * k) / 6), hy, Math.ceil((w * 0.6) / 6), u);
  }

  // ✨ Motes falling off the block, in the ring's colours.
  for (let i = 0; i < 6; i++) {
    const life = (now / 1600 + i / 6) % 1;
    const mx = x + (((i * 37 + Math.floor(now / 1600 + i / 6) * 11) % 97) / 97) * w;
    ink(...rainbow(i / 6 + now / 2400), Math.round(220 * (1 - life))).box(Math.round(mx), Math.round(y + h + life * 18 * u), u, u);
  }

  // 🔤 The word, loose: letters drop in one by one and bob on their own,
  // above the block; a marching dotted line runs from the block to the target.
  if (landed) {
    const held = now - state.since - HOP;
    const width = (ch) => {
      let cw = glyphs.get(ch);
      if (cw === undefined) {
        cw = $.text.box(ch, undefined, undefined, undefined, undefined, "MatrixChunky8").box.width;
        glyphs.set(ch, cw);
      }
      return cw;
    };
    // Wrap long words too. Keep the entire caption, its padding and shadow on the paper.
    const maxWidth = Math.min(screen.width - 8, 144);
    const lines = [];
    let line = "", used = 0;
    const finish = () => { if (line) lines.push({ text: line, width: used }); line = ""; used = 0; };
    for (const paragraph of target.label.split("\n")) {
      for (const word of paragraph.split(/\s+/)) {
        const wordWidth = [...word].reduce((n, ch) => n + width(ch), 0);
        if (line && used + width(" ") + wordWidth > maxWidth) finish();
        if (line) { line += " "; used += width(" "); }
        for (const ch of word) {
          if (used + width(ch) > maxWidth) finish();
          if (width(ch) <= maxWidth) { line += ch; used += width(ch); }
        }
      }
      finish();
    }
    const rows = Math.max(1, Math.floor((screen.height - 10) / 10));
    const start = Math.floor(held / 1150) % Math.max(1, Math.ceil(lines.length / rows)) * rows;
    const page = lines.slice(start, start + rows);
    if (page.length) {
      const bw = Math.max(...page.map(l => l.width)) + 6, bh = page.length * 10 + 4;
      const bx = Math.max(0, Math.min(screen.width - bw - 1, Math.round(x + (w - bw) / 2)));
      const above = y - bh - 5;
      const by = Math.max(0, Math.min(screen.height - bh - 1, above >= 1 ? above : y + h + 3));
      ink(0, 0, 0, 150).box(bx + 1, by + 1, bw, bh);
      ink(8, 10, 18).box(bx, by, bw, bh);
      page.forEach((l, row) => {
        let lx = bx + 3;
        for (const ch of l.text) {
          if (ch !== " ") ink(248, 248, 235).write(ch, { x: lx, y: by + 2 + row * 10 }, undefined, undefined, false, "MatrixChunky8");
          lx += width(ch);
        }
      });
    }
    pointer($, x, y, w, h, target.box, now);
  }

  glow($, x + w / 2, y + h / 2, m);
  $.needsPaint?.();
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
function pointer($, x, y, w, h, b, now) {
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
  if (!glowKey) return;
  state.at = state.size = state.target = null;
  glowKey = "";
  $.send?.({ type: "glaze:glow", content: null });
}

// Call from sim: if the curtain stopped painting the fairy, rest the glow.
export function sim($) {
  if (glowKey && performance.now() - lastPaint > 300) rest($);
}
