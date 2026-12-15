// 🫏 Aesel the guide: the curtain's little donkey (2026-12-09, @jeffrey:
// "instead of out of the glowing prompt a larger hole opened and the aesel
// donkey sprite ran out, and that was the little guy instead of the drone").
// The glowing caret widens into a hole, Aesel runs out of it and round the
// curtain saying what each thing is, and runs back down when someone stirs.
// Same calls as the drone (lib/december-baby.mjs), which stays as the other
// character (`guide drone`) and says the in-piece hints; the balloon and the
// letters flying from the mouth are the drone's own.
// Frames: lib/aesel-guide-sprite.mjs, compiled from aesel/art/aesel-guide/.

import { placeMarker } from "./hud-pack.mjs";
import { SIZE, BASELINE, ALPHABET, PALETTE, FRAMES } from "./aesel-guide-sprite.mjs?v=4d1d53915fce";
import { SPELL, HOLD, glyphWidth, spell, drawBubble, captionWidth, captionLayout } from "./december-baby.mjs?v=1ef6863c7008";

const RGB = PALETTE.map((h) => [0, 2, 4].map((i) => parseInt(h.slice(i, i + 2), 16)));
const MOUTH = { x: 23, y: 18 }; // facing right, in frame pixels
const OPEN = 240, RISE = 320, CLOSE = 220; // the hole opening, Aesel coming up it, the hole closing
const TROT_FRAME = 75, HOME_RUN = 280, DIVE = 140;
const MOODS = ["point", "happy", "wonder", "laugh", "shy", "wave", "sleepy"];
const STANDING = ["idle", "talk", "point", "happy", "wonder", "laugh", "shy", "wave", "sleepy"];

// Planted hoof centres in the unmirrored sprite, on BASELINE. A missing hoof
// is off the paper. In run1 the legs overlap, so only one print is visible.
const contacts = {
  run0: { rear: 9, front: 18 }, run1: { rear: 12 },
  run2: { front: 18 }, run3: { front: 18 },
  tuck: {}, leap: {},
  idle: { rear: 11, front: 17 }, blink: { rear: 12, front: 18 },
  talk: { rear: 11, front: 17 }, point: { rear: 13, front: 17 },
  happy: { rear: 11, front: 17 }, wonder: { rear: 12, front: 16 },
  laugh: { rear: 13, front: 18 }, shy: { rear: 10, front: 17 },
  wave: { rear: 13, front: 18 }, sleepy: { rear: 11, front: 17 },
};
let planted = {};
const prints = [];
const PRINT_LIFE = 2400;

function groundEffects($, name, left, x, y, u, height, now) {
  const fx = left ? SIZE - BODY.x - BODY.w : BODY.x;
  const sole = y + (BASELINE - BODY.y) * u;
  const feet = height > 0 ? {} : contacts[name];
  for (const [hoof, column] of Object.entries(feet)) {
    if (hoof in planted) continue;
    const px = x + ((left ? SIZE - 1 - column : column) - fx) * u;
    prints.push({ x: px, y: sole, u, at: now });
  }
  planted = feet;
  while (prints.length && now - prints[0].at >= PRINT_LIFE) prints.shift();
  for (const mark of prints) {
    const alpha = Math.round(145 * (1 - (now - mark.at) / PRINT_LIFE));
    $.ink(101, 80, 104, alpha).box(mark.x - mark.u, mark.y, 3 * mark.u, mark.u)
      .box(mark.x, mark.y + mark.u, mark.u, mark.u);
  }
  if (height > 0) {
    const near = 1 / (1 + height / (12 * u));
    const radius = Math.round((3 + 5 * near) * u);
    const mid = Math.round(x + BODY.w * u / 2), floor = Math.round(sole + height);
    $.ink(64, 48, 70, Math.round(40 + 65 * near))
      .box(mid - radius, floor, 2 * radius, u)
      .box(mid - radius + u, floor + u, 2 * radius - 2 * u, u);
  }
}

// The body's box over every standing frame, so a stop never jumps.
const BODY = (() => {
  let x0 = SIZE, x1 = 0, y0 = SIZE, y1 = 0;
  for (const name of STANDING)
    FRAMES[name].forEach((row, y) => [...row].forEach((ch, x) => {
      if (ch === ".") return;
      x0 = Math.min(x0, x); x1 = Math.max(x1, x); y0 = Math.min(y0, y); y1 = Math.max(y1, y);
    }));
  return { x: x0, y: y0, w: x1 - x0 + 1, h: y1 - y0 + 1 };
})();

// 🎨 A frame as a buffer, facing either way, darker while it is still down the hole.
const buffers = new Map();
function frame(name, left, shade = 1) {
  const key = `${name}${left ? "<" : ">"}${shade}`;
  let b = buffers.get(key);
  if (!b) {
    const pixels = new Uint8ClampedArray(SIZE * SIZE * 4);
    FRAMES[name].forEach((row, y) => [...row].forEach((ch, x) => {
      const k = ALPHABET.indexOf(ch);
      if (k <= 0) return;
      const o = (y * SIZE + (left ? SIZE - 1 - x : x)) * 4;
      const [r, g, bl] = RGB[k - 1];
      pixels[o] = r * shade; pixels[o + 1] = g * shade; pixels[o + 2] = bl * shade; pixels[o + 3] = 255;
    }));
    buffers.set(key, (b = { width: SIZE, height: SIZE, pixels }));
  }
  return b;
}

const unit = (screen) => (screen.height >= 1000 && screen.width >= 900 ? 2 : 1);
const ease = (t) => t * t * (3 - 2 * t);
const lerp = (a, b, t) => a + (b - a) * t;
const clamp01 = (t) => Math.max(0, Math.min(1, t));
const rainbow = (h) => {
  const a = (((h % 1) + 1) % 1) * 6, f = a - Math.floor(a), q = 1 - f;
  const [r, g, b] = [[1, f, 0], [q, 1, 0], [0, 1, f], [0, q, 1], [f, 0, 1], [1, 0, q]][Math.floor(a) % 6];
  return [Math.round(60 + 195 * r), Math.round(60 + 195 * g), Math.round(60 + 195 * b)];
};

const pieceHints = {
  laklok: "to chat",
  notepat: "to play music",
  changes: "to see recent edits",
  apps: "to find a download",
  desktop: "to get the Mac app",
  mime: "to browse media",
  give: "to support AC",
  mail: "to open your inbox",
  wallet: "to see your balance",
  handle: "to choose your handle",
  me: "for your profile",
  login: "to sign in",
  signup: "to get a handle",
};

// The rax mark's pink r, yellow from its confetti a, and the three axis inks.
const pink = [255, 95, 240], yellow = [255, 230, 0], red = [255, 58, 58];
const raxColors = {
  rax: [pink, yellow, red],
  Random: [pink],
  Access: [yellow],
  XYZ: [red, [70, 255, 70], [91, 140, 255]],
};

function caption($, target, width, held) {
  const { piece } = target;
  if (target.id === "prompt" && state.stop === 1) {
    const dots = Math.max(0, Math.min(3, Math.floor((held - SPELL) / 300)));
    return "Enter command up here!\nSuch as" + ".".repeat(dots);
  }
  if (piece === "rax") return "rax for Random Access XYZ";
  const hint = pieceHints[piece];
  const line = `${piece}${hint ? " " + hint : ""}.`;
  const handle = piece === "me" && $.handle?.();
  if (!handle) return line;

  // Keep the handle intact on narrow screens, even if the address needs two lines.
  const domain = "aesthetic.computer/", name = `${handle}!`, prefix = "Also @ ";
  const measure = (s) => [...s].reduce((n, ch) => n + width(ch), 0);
  const room = captionWidth($.screen) - measure(domain);
  const nameWidth = measure(name);
  const split = nameWidth > room;
  const lead = measure(prefix) + (split ? 0 : nameWidth) <= room ? prefix : "";
  return `${line}\n${lead}${domain}${split ? "\n" : ""}${name}`;
}

const state = { out: null, at: null, target: null, mood: "point", stop: 0, since: 0, left: false };
let pose = null; // the body's box on screen, and which way it faces
let back = null; // the run home: { from, since }
let hole = null; // { opensAt, closesAt }

export function isAway() { return state.out !== null; }

// How open the hole is, 0 (the caret's socket) to 1.
function openness(now) {
  if (!hole) return 0;
  return ease(clamp01((now - hole.opensAt) / OPEN)) * (1 - ease(clamp01((now - hole.closesAt) / CLOSE)));
}

// The hole grows from the caret, right and down, to fit Aesel standing.
function holeRect(home, u, screen, e) {
  const w = Math.round(lerp(home.w, (BODY.w + 6) * u, e)), h = Math.round(lerp(home.h, (BODY.h + 4) * u, e));
  return { x: Math.max(2, Math.min(screen.width - w - 2, home.x)), y: Math.max(2, Math.min(screen.height - h - 2, home.y)), w, h };
}

// Where Aesel stands at the bottom of the hole (the frame's top left).
const inHole = (r, u) => ({ x: Math.round(r.x + r.w / 2 - (BODY.x + BODY.w / 2) * u), y: r.y + r.h - u - (BASELINE + 1) * u });

// The caret's socket, opened to a hole while Aesel comes up or goes down it.
export function socket($, home, occupied = false) {
  const { ink, screen } = $;
  const now = performance.now(), e = openness(now), u = unit(screen);
  const { x, y, w, h } = holeRect(home, u, screen, e);
  if (!occupied || e > 0) ink(9, 10, 24).box(x, y, w, h);
  if (e > 0) ink(4, 4, 12).box(x + u, y + u, w - 2 * u, Math.round(h * 0.3)); // the dark goes down
  ink(31, 32, 56).box(x, y, w, 1).box(x, y, 1, h);
  ink(77, 86, 119).box(x, y + h - 1, w, 1).box(x + w - 1, y, 1, h);
  if (e <= 0) return;
  // The rim keeps the caret's glow, round the whole of the opening.
  const ring = 2 * (w + h), a = Math.round(230 * e);
  for (let k = 0; k < ring; k += u) {
    const [px, py] = k < w ? [x + k, y] : k < w + h ? [x + w - u, y + k - w] : k < 2 * w + h ? [x + w - (k - w - h) - u, y + h - u] : [x, y + h - (k - 2 * w - h) - u];
    ink(...rainbow(k / ring + now / 2400), a).box(px, py, u, u);
  }
}

// A few staggered pinpricks on the control's rim while its caption is up.
function glisten($, target, held, u) {
  for (let i = 0; i < 3; i++) {
    const cycle = held / 1300 + i / 3;
    const phase = cycle % 1;
    if (phase >= 0.48) continue;
    const pulse = Math.sin(Math.PI * phase / 0.48);
    const along = (0.17 + i * 0.37 + Math.floor(cycle) * 0.23) % 1;
    const side = (i + Math.floor(cycle)) % 4;
    const x = Math.round(target.x + (side === 1 ? 1 : side === 3 ? 0 : along) * (target.w - 1));
    const y = Math.round(target.y + (side === 0 ? 0 : side === 2 ? 1 : along) * (target.h - 1));
    if (pulse > 0.75) {
      $.ink(239, 186, 255, Math.round(160 * pulse))
        .box(x - u, y, 3 * u, u).box(x, y - u, u, 3 * u);
    }
    $.ink(255, 247, 211, Math.round(255 * pulse)).box(x, y, u, u);
  }
}

function draw($, name, left, bodyX, bodyY, u, shade = 1) {
  const fx = left ? SIZE - BODY.x - BODY.w : BODY.x;
  $.paste(frame(name, left, shade), bodyX - fx * u, bodyY - BODY.y * u, u);
}

export function paint($, regions, home) {
  const { screen } = $;
  const now = performance.now();
  if (back) { recall($, home); return null; }
  const targets = regions.filter((r) => r.piece && r.w > 0 && r.h > 0);
  if (!targets.length || !home) { rest($); return null; }
  const u = unit(screen);
  // The caret can be claimed after other controls, but always opens the tour.
  const first = targets.find((r) => r.id === "prompt") ?? targets[0];
  const size = { w: BODY.w * u, h: BODY.h * u };

  // ⛏️ Out of the glowing caret first: it opens, and Aesel comes up running.
  if (state.out === null) {
    state.out = now; hole = { opensAt: now, closesAt: Infinity };
    state.at = state.target = null;
  }
  const up = now - state.out - OPEN;
  if (up >= 0 && !state.at) {
    const spot = inHole(holeRect(home, u, screen, 1), u);
    state.left = first.x + first.w / 2 < spot.x + (BODY.x + BODY.w / 2) * u;
    const fx = state.left ? SIZE - BODY.x - BODY.w : BODY.x;
    pose = { x: spot.x + fx * u, y: spot.y + BODY.y * u, ...size };
  }
  if (up < RISE) {
    if (pose) draw($, `run${Math.floor(now / 90) % 4}`, state.left, pose.x, pose.y, u, Math.ceil(clamp01(up / RISE) * 4) / 4 || 0.25);
    $.needsPaint?.();
    return null;
  }
  if (!state.at) { state.at = { x: pose.x, y: pose.y }; hole.closesAt = now + 160; }

  // Next stop.
  if (!state.target || now - state.since >= state.run + SPELL + HOLD || !targets.some((t) => t.id === state.target.id && t.piece === state.target.piece)) {
    const last = targets.findIndex((t) => t.id === state.target?.id);
    const next = state.target ? targets[(last + 1) % targets.length] : first;
    state.stop += 1;
    state.from = state.at;
    state.target = next;
    state.since = now;
    state.run = null;
    state.mood = next.id === "signup" ? "wave" : MOODS[state.stop % MOODS.length];
  }
  const target = (state.target = targets.find((t) => t.id === state.target.id) || state.target); // follow moving buttons
  // Start at the control's centre so the packer finds the nearest clear spot around it.
  const landing = placeMarker(screen.width, screen.height, {
    x: Math.round(target.x + (target.w - size.w) / 2),
    y: Math.round(target.y + (target.h - size.h) / 2), ...size,
  }, regions, 2 * u);
  if (!landing) { rest($); return null; }
  const to = landing;
  // Choose whole strides once, so moving controls can't change the beat mid-run.
  if (state.run === null) {
    const distance = Math.hypot(to.x - state.from.x, to.y - state.from.y);
    const strides = Math.min(4, 1 + Math.round(distance / 100));
    state.run = strides * 4 * TROT_FRAME;
  }
  const age = now - state.since, held = age - state.run;
  const t = Math.min(1, age / state.run), e = (t + ease(t)) / 2;
  const x = Math.round(lerp(state.from.x, to.x, e));
  const runY = Math.round(lerp(state.from.y, to.y, e));
  const y = $.display?.safeTop ? Math.max($.display.safeTop + 2 * u, runY) : runY;
  state.at = to;
  const landed = t >= 1;
  if (landed) state.from = to;

  let name;
  if (!landed) {
    if (Math.abs(to.x - state.from.x) > 2) state.left = to.x < state.from.x;
    name = `run${Math.floor(age / TROT_FRAME) % 4}`;
  } else {
    state.left = target.x + target.w / 2 < x + size.w / 2;
    // Every held stance has a second frame. Blink briefly between poses;
    // groundEffects keeps planted hooves down across the frame change.
    name = held < SPELL * 0.9 ? (Math.floor(held / 110) % 2 ? "talk" : "idle")
      : (held - SPELL * 0.9) % 960 >= 790 ? "blink" : state.mood;
  }
  pose = { x, y, ...size };
  groundEffects($, name, state.left, x, y, u, 0, now);
  draw($, name, state.left, x, y, u);

  if (landed) {
    const width = (ch) => glyphWidth($.text, ch);
    const layout = captionLayout(screen, caption($, target, width, held), width, landing, regions, held, target.piece,
      target.piece === "rax" ? raxColors : undefined);
    if (layout) {
      glisten($, target, held, u);
      const { page, bx, by, pageTime, elapsed } = layout;
      drawBubble($, layout.spot, landing);
      const count = page.reduce((n, l) => n + [...l.text].length, 0);
      const flight = Math.min(220, pageTime * 0.2);
      const stagger = Math.min(38, (Math.min(SPELL, pageTime * 0.65) - flight) / Math.max(1, count - 1));
      const mx = state.left ? SIZE - 1 - MOUTH.x : MOUTH.x, fx = state.left ? SIZE - BODY.x - BODY.w : BODY.x;
      spell($, page, { bx, by, mouthX: x + (mx - fx) * u, mouthY: y + (MOUTH.y - BODY.y) * u,
        elapsed, stagger, flight, width, avoid: regions });
    }
  }
  $.needsPaint?.();
  return landed ? target.id : null;
}

// 🏃 Home: the hole opens again, Aesel runs back to it and goes down, and it
// closes to the caret. False once it is over.
export function recall($, home, occupied = false) {
  if (!pose || !home) { rest(); return false; }
  const now = performance.now(), u = unit($.screen);
  if (!back) {
    back = { from: { ...pose }, since: now };
    hole = { opensAt: now - OPEN * openness(now), closesAt: now + Math.max(OPEN, HOME_RUN) + DIVE }; // (from as open as it is)
  }
  const age = now - back.since;
  if (age >= Math.max(OPEN, HOME_RUN) + DIVE + CLOSE) { rest($); return false; }
  socket($, home, occupied);
  const r = holeRect(home, u, $.screen, 1), spot = inHole(r, u);
  const left = spot.x + (BODY.x + BODY.w / 2) * u < back.from.x + back.from.w / 2;
  const fx = left ? SIZE - BODY.x - BODY.w : BODY.x;
  const goal = { x: spot.x + fx * u, y: spot.y + BODY.y * u };
  const e = ease(clamp01(age / HOME_RUN));
  const dive = clamp01((age - Math.max(OPEN, HOME_RUN)) / DIVE);
  if (dive < 1) {
    pose = { ...back.from, x: Math.round(lerp(back.from.x, goal.x, e)), y: Math.round(lerp(back.from.y, goal.y, e)) };
    const shade = dive > 0 ? Math.max(0.25, Math.floor((1 - dive) * 4) / 4) : 1;
    const name = e < 1 ? (e < 0.5 ? "leap" : "tuck") : `run${Math.floor(now / 90) % 4}`;
    const lift = Math.round(8 * u * Math.sin(Math.PI * e));
    groundEffects($, e < 1 ? name : "tuck", left, pose.x, pose.y - lift, u, lift, now);
    draw($, name, left, pose.x, pose.y - lift, u, shade);
  }
  $.needsPaint?.();
  return true;
}

// Fits the inline result icon slot (7 × 7): Aesel's face, ears up.
export function paintSelection(ink, x, y) {
  ink(...RGB[0]).box(x + 1, y, 1, 3).box(x + 5, y, 1, 3);
  ink(251, 137, 170).box(x + 1, y, 1, 2).box(x + 5, y, 1, 2);
  ink(178, 156, 187).box(x + 1, y + 2, 5, 4);
  ink(...RGB[0]).box(x + 2, y + 3, 1, 1).box(x + 4, y + 3, 1, 1);
  ink(251, 224, 196).box(x + 2, y + 5, 3, 2);
}

export function rest() {
  prints.length = 0;
  planted = {};
  pose = back = hole = null;
  state.out = null;
  state.stop = 0;
  state.at = state.target = null;
}

export function sim($) {
  if (back) $.needsPaint?.();
}
