// 👶 December Baby, a sign spinner for the prompt's curtain in winter.
// The baby hops from one thing you can tap to the next: the line to type in,
// "I'm new", the handle, notepat and the rest. At each one it spins a little
// sign that names it, then holds it still, pointing. A visitor who is not
// signed in is shown "I'm new" at every other stop.
//
// Each mood is a KidLisp program, run once into a 1× painting and pasted at
// 1×, 2× or 3× by screen size. A frame is a few pastes, a sign and a handful
// of particles. The baby also lights the prompt's glaze: a mood-tinted glow
// on the glass where it stands, and a ring of light when it is an angel.

// 🎨 Pixel art: a 16 × 24 baby. Rows 0–1 are the curl, 2–17 the head, 17–23
// the onesie. Arms are stubs; the right hand (13, 18) holds the stick.
const W = 16, H = 24;
const body = (onesie, trim) => `
(ink 66 34 48)
(box 3 2 10 3)
(box 1 3 14 4)
(box 0 5 16 10)
(box 1 13 14 4)
(box 3 15 10 3)
(box 3 17 10 7)
(box 1 17 3 4)
(box 12 17 3 4)
(ink 255 214 182)
(box 4 3 8 1)
(box 2 4 12 2)
(box 1 6 14 8)
(box 2 14 12 2)
(box 4 16 8 1)
(box 2 18 1 2)
(box 13 18 1 2)
(box 4 22 3 1)
(box 9 22 3 1)
(ink 128 78 46)
(box 4 3 8 1)
(box 2 4 12 1)
(box 2 5 1 1)
(box 13 5 1 1)
(box 8 2 1 1)
(box 9 1 1 1)
(ink ${onesie})
(box 4 17 8 5)
(ink ${trim})
(box 6 18 4 3)
(box 4 17 8 1)`;

const CHEEKS = (a) => `(ink 255 120 140 ${a})
(box 2 10 2 2)
(box 12 10 2 2)`;
const SMILE = `(ink 120 40 50)
(box 6 12 1 1)
(box 7 13 2 1)
(box 9 12 1 1)`;

// Each mood: its face, the onesie and trim it wears, its hue on the glass.
const MOODS = {
  happy: { hue: 0.12, face: `(ink 40 26 34)
(box 4 8 2 2)
(box 10 8 2 2)
(ink 255 255 255)
(box 4 8 1 1)
(box 10 8 1 1)
${CHEEKS(160)}
${SMILE}` },
  love: { hue: 0.95, face: `${CHEEKS(190)}
(ink 235 40 80)
(box 2 7 2 1)
(box 5 7 2 1)
(box 2 8 5 1)
(box 3 9 3 1)
(box 4 10 1 1)
(box 9 7 2 1)
(box 12 7 2 1)
(box 9 8 5 1)
(box 10 9 3 1)
(box 11 10 1 1)
(ink 255 170 190)
(box 2 7 1 1)
(box 9 7 1 1)
${SMILE}` },
  giggle: { hue: 0.15, face: `(ink 40 26 34)
(box 3 9 1 1)
(box 4 8 2 1)
(box 6 9 1 1)
(box 9 9 1 1)
(box 10 8 2 1)
(box 12 9 1 1)
${CHEEKS(170)}
(ink 120 40 50)
(box 6 11 4 3)
(ink 255 150 160)
(box 7 13 2 1)
(ink 255 255 255)
(box 6 11 4 1)` },
  wonder: { hue: 0.52, face: `(ink 40 26 34)
(box 3 7 3 3)
(box 10 7 3 3)
(ink 255 255 255)
(box 3 7 1 1)
(box 10 7 1 1)
(ink 128 78 46)
(box 3 5 3 1)
(box 10 5 3 1)
(ink 120 40 50)
(box 7 12 2 2)
(ink 255 140 150)
(box 7 13 2 1)` },
  shy: { hue: 0.9, face: `(ink 40 26 34)
(box 5 9 1 2)
(box 11 9 1 2)
(ink 255 100 130 210)
(box 2 10 3 2)
(box 11 10 3 2)
(ink 120 40 50)
(box 7 13 1 1)
(box 8 12 1 1)` },
  sleepy: { hue: 0.7, face: `(ink 40 26 34)
(box 4 9 2 1)
(box 10 9 2 1)
${CHEEKS(110)}
(ink 120 40 50)
(box 7 13 2 1)` },
  grumpy: { hue: 0.02, face: `(ink 128 78 46)
(box 3 6 2 1)
(box 5 7 1 1)
(box 11 6 2 1)
(box 10 7 1 1)
(ink 40 26 34)
(box 4 8 2 2)
(box 10 8 2 2)
(ink 255 90 90 130)
(box 2 10 2 2)
(box 12 10 2 2)
(ink 120 40 50)
(box 6 13 1 1)
(box 7 12 2 1)
(box 9 13 1 1)` },
  crying: { hue: 0.58, face: `(ink 128 78 46)
(box 3 6 1 1)
(box 4 5 2 1)
(box 12 6 1 1)
(box 10 5 2 1)
(ink 40 26 34)
(box 3 8 3 1)
(box 10 8 3 1)
(ink 90 180 255)
(box 4 9 1 4)
(box 11 9 1 4)
(ink 120 40 50)
(box 6 11 4 3)
(ink 255 150 160)
(box 7 13 2 1)` },
  angel: { hue: 0.13, angel: true, onesie: "250 250 255", trim: "255 220 110", face: `(ink 40 26 34)
(box 4 8 2 1)
(box 3 9 1 1)
(box 6 9 1 1)
(box 10 8 2 1)
(box 9 9 1 1)
(box 12 9 1 1)
${CHEEKS(150)}
${SMILE}` },
};
const ORDER = ["love", "giggle", "wonder", "shy", "happy", "sleepy", "grumpy", "crying", "angel"];

// A halo (10 × 3) and wings (36 × 10, up and down), all KidLisp too.
const HALO = `(ink 255 214 90)
(box 1 0 8 1)
(box 0 1 1 1)
(box 9 1 1 1)
(box 1 2 8 1)
(ink 255 250 210)
(box 2 0 3 1)`;
// One wing's rows, mirrored for the other; white above, pale blue below,
// a few darker feather notches.
const wing = (rows, notches) => {
  const flip = (list) => list.map(([x, y, w, h]) => [36 - x - w, y, w, h]);
  const boxes = (list) => list.concat(flip(list)).map((b) => `(box ${b.join(" ")})`).join("\n");
  const split = rows[0][1] + 3;
  return `(ink 255 255 255)\n${boxes(rows.filter((r) => r[1] < split))}\n(ink 214 230 255)\n${boxes(rows.filter((r) => r[1] >= split))}\n(ink 160 186 235)\n${boxes(notches)}`;
};
const WINGS = [
  wing([[6, 0, 3, 1], [3, 1, 7, 1], [1, 2, 9, 1], [0, 3, 10, 1], [0, 4, 10, 1], [1, 5, 9, 1], [3, 6, 7, 1], [5, 7, 5, 1]],
    [[2, 5, 1, 1], [4, 6, 1, 1], [6, 7, 1, 1]]),
  wing([[6, 2, 4, 1], [3, 3, 7, 1], [1, 4, 9, 1], [0, 5, 10, 1], [0, 6, 9, 1], [1, 7, 7, 1], [3, 8, 4, 1]],
    [[1, 7, 1, 1], [3, 8, 1, 1], [5, 8, 1, 1]]),
];

// 🧁 Bake each KidLisp program once into a painting.
const baked = new Map();
function bake($, key, w, h, source) {
  if (!baked.has(key)) {
    let picture = null;
    try { picture = $.painting(w, h, (p) => { p.kidlisp(0, 0, w, h, source); }); } catch {}
    baked.set(key, picture);
  }
  return baked.get(key);
}
function sprite($, mood) {
  const m = MOODS[mood];
  return bake($, mood, W, H, body(m.onesie || "222 44 66", m.trim || "255 245 245") + "\n" + m.face);
}

// 🪧 The tour.
const HOP = 700, SPIN = 900, HOLD = 2600; // ms
const state = { at: null, from: null, to: null, target: null, mood: "love", stop: 0, tour: 0, since: 0 };
let glowKey = "", lastPaint = 0;
const labelWidths = new Map();

function place(target, screen, s) {
  const b = target.box, w = W * s, h = H * s, gap = 4;
  const centre = b.x + b.w / 2;
  // Stand beside the target on its outer side (never between "Log in" and
  // "I'm new"), feet on its baseline.
  let left = centre < screen.width / 2;
  let x = left ? b.x - w - gap : b.x + b.w + gap;
  if (x < 2 || x + w > screen.width - 2) { left = !left; x = left ? b.x - w - gap : b.x + b.w + gap; }
  let y = b.y + b.h - h;
  if (x < 2 || x + w > screen.width - 2) {
    // No room beside: stand above it (or below, near the top).
    x = Math.round(centre - w / 2);
    y = b.y - h - 14 > 24 ? b.y - h - 14 : b.y + b.h + 14;
  }
  x = Math.max(2, Math.min(screen.width - w - 2, x));
  // Keep the sign above the head clear of the corner label (SCREEN.md).
  y = Math.max(30 + 3 * s, Math.min(screen.height - h - 2, y));
  return { x, y, point: centre < x + w / 2 ? -1 : 1 };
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

export function paint($, targets, { signedOut = false } = {}) {
  const { screen, ink } = $;
  const now = performance.now();
  lastPaint = now;
  targets = targets.filter((t) => t?.box && t.box.w > 0);
  if (!targets.length) return rest($);
  const s = screen.height >= 420 && screen.width >= 360 ? 3 : screen.height >= 220 && screen.width >= 220 ? 2 : 1;

  // Next stop.
  const phase = now - state.since;
  if (!state.target || phase > HOP + SPIN + HOLD || !targets.some((t) => t.key === state.target.key)) {
    const next = pick(targets.filter((t) => t.key !== state.target?.key || targets.length === 1), signedOut) || targets[0];
    state.stop += 1;
    state.from = state.at || place(next, screen, s);
    state.target = next;
    state.since = now;
    state.mood = next.key === "signup" ? (state.stop % 4 === 0 ? "angel" : "love") : ORDER[state.stop % ORDER.length];
  }
  state.target = targets.find((t) => t.key === state.target.key) || state.target; // follow moving buttons
  const to = place(state.target, screen, s);
  const t = Math.min(1, (now - state.since) / HOP);
  const dx = to.x - state.from.x, dy = to.y - state.from.y;
  const dist = Math.hypot(dx, dy);
  const flying = t < 1 && dist > screen.width * 0.4;
  const lift = t < 1 ? Math.sin(Math.PI * t) * Math.min(28 * s, 10 + dist * 0.25) : 0;
  const e = ease(t);
  const mood = t < 1 && flying ? "angel" : state.mood;
  const m = MOODS[mood];
  const held = now - state.since - HOP; // ms into the sign's turn
  const bob = t >= 1 ? Math.round(Math.abs(Math.sin(now / (mood === "sleepy" ? 600 : 180))) * (mood === "sleepy" ? 1 : s)) : 0;
  const x = Math.round(state.from.x + dx * e);
  const y = Math.round(state.from.y + dy * e - lift - bob);
  state.at = { x: to.x, y: to.y };
  if (t >= 1) state.from = to;

  // Wings and halo for the angel.
  if (m.angel) {
    const flap = Math.floor(now / (flying ? 90 : 260)) % 2;
    const wings = bake($, "wings" + flap, 36, 10, WINGS[flap]);
    if (wings) $.paste(wings, x - 10 * s, y + 12 * s, s);
  }
  const picture = sprite($, mood);
  if (picture) $.paste(picture, x, y, s);
  if (m.angel) {
    const halo = bake($, "halo", 10, 3, HALO);
    if (halo) $.paste(halo, x + 3 * s, y - 3 * s + Math.round(Math.sin(now / 300) * s), s);
  }

  // 🪧 The sign: up on a stick from the right hand, spun on arrival, then
  // held, jabbing toward what it names.
  if (t >= 1) {
    const label = state.target.label;
    let lw = labelWidths.get(label);
    if (lw === undefined) {
      lw = $.text.box(label, undefined, undefined, undefined, undefined, "MatrixChunky8").box.width;
      labelWidths.set(label, lw);
    }
    const pw = lw + 6, ph = 11;
    const hx = x + 13 * s + Math.floor(s / 2), hy = y + 18 * s;
    const top = y - ph - 3 - (m.angel ? 3 * s : 0);
    ink(150, 104, 64).box(hx, top + ph, Math.max(1, s - 1), hy - top - ph); // stick
    const spin = Math.max(0, 1 - held / SPIN);
    const angle = ease(spin) * Math.PI * 4;
    const face = Math.cos(angle);
    const jab = spin === 0 ? Math.round(Math.max(0, Math.sin(now / 160)) * 2) * to.point : 0;
    const cw = Math.max(1, Math.round(pw * Math.abs(face)));
    let px = Math.round(hx - cw / 2) + jab;
    px = Math.max(1, Math.min(screen.width - cw - 1, px));
    const tint = hueRGB(m.hue);
    if (face > 0) {
      ink(40, 20, 30).box(px - 1, top - 1, cw + 2, ph + 2);
      ink(...tint).box(px, top, cw, ph);
      ink(255, 255, 255, 90).box(px, top, cw, 1);
      // The arrow's tip, toward the target.
      const tipX = to.point < 0 ? px - 3 : px + cw;
      ink(...tint).box(tipX, top + 3, 3, ph - 6).box(to.point < 0 ? tipX - 1 : tipX + 3, top + 4, 1, ph - 8);
      if (face > 0.8) ink(30, 14, 26).write(label, { x: px + 3, y: top + 2 }, undefined, undefined, false, "MatrixChunky8");
    } else {
      ink(40, 20, 30).box(px - 1, top - 1, cw + 2, ph + 2);
      ink(...tint.map((v) => v * 0.6)).box(px, top, cw, ph);
    }
  }

  particles($, mood, x, y, s, now);
  glow($, x + (W * s) / 2, y + (H * s) / 2, m);
  $.needsPaint?.();
}

// ✨ Up to six small marks a frame, by mood.
function particles($, mood, x, y, s, now) {
  const { ink } = $;
  const cx = x + 8 * s;
  for (let i = 0; i < 6; i++) {
    const life = ((now / 1400 + i / 6) % 1);
    const fade = Math.round(255 * (1 - life));
    const sx = cx + Math.round(Math.sin(i * 2.4 + now / 500) * (6 + life * 10) * s / 2);
    const rise = y - Math.round(life * 18 * s);
    if (mood === "love" && i < 4) {
      ink(255, 80, 120, fade).box(sx, rise, 1, 1).box(sx + 2, rise, 1, 1).box(sx, rise + 1, 3, 1).box(sx + 1, rise + 2, 1, 1);
    } else if (mood === "sleepy" && i < 3) {
      ink(200, 200, 255, fade).box(sx + 4 * s, rise, 3, 1).box(sx + 5 * s, rise + 1, 1, 1).box(sx + 4 * s, rise + 2, 3, 1);
    } else if (mood === "crying" && i < 4) {
      const fall = y + 12 * s + Math.round(life * 20 * s);
      ink(90, 180, 255, fade).box(x + (i % 2 ? 11 : 4) * s - Math.round(life * 4 * (i % 2 ? -1 : 1)), fall, 1, 2);
    } else if (mood === "grumpy" && i < 4) {
      ink(200, 200, 210, Math.round(fade * 0.6)).box(x + (i % 2 ? 15 : 0) * s, y + 4 * s - Math.round(life * 10 * s), 2, 2);
    } else if (mood === "wonder" && i === 0) {
      const blink = Math.floor(now / 300) % 2;
      if (blink) ink(255, 240, 120).box(x + 17 * s, y, 1, 3 * s).box(x + 17 * s, y + 4 * s, 1, 1);
    } else if ((mood === "angel" || mood === "giggle" || mood === "happy") && i < 5) {
      ink(255, 230, 140, fade).box(sx, rise, 1, 1);
      if (life < 0.4) ink(255, 255, 220, fade).box(sx - 1, rise, 3, 1).box(sx, rise - 1, 1, 3);
    }
  }
}

// 💡 The glaze: [x, y, radius, hue] in image uv; a hue of 1 or more is an
// angel's (its ring). Sent only when it changes.
function glow($, cx, cy, m) {
  const { width, height } = $.screen;
  const r = Math.max(40, H * 3) / height;
  const value = [cx / width, cy / height, r, (m.angel ? 1 : 0) + m.hue];
  const key = value.map((v) => v.toFixed(3)).join();
  if (key === glowKey) return;
  glowKey = key;
  $.send?.({ type: "glaze:glow", content: value });
}

// The curtain is gone: turn the glass's glow off.
export function rest($) {
  if (!glowKey) return;
  glowKey = "";
  $.send?.({ type: "glaze:glow", content: null });
}

// Call from sim: if the curtain stopped painting the baby, rest the glow.
export function sim($) {
  if (glowKey && performance.now() - lastPaint > 300) rest($);
}

function hueRGB(h) {
  const k = (n) => (n + h * 6) % 6;
  const f = (n) => Math.round(255 * (1 - 0.5 * Math.max(0, Math.min(k(n), 4 - k(n), 1))));
  return [f(5), f(3), f(1)];
}
