// Patriarchassassin, 26.12.29
// Hold to creep up the hall. The patriarch's gaze sweeps it while he gives
// his toast: stand still in it, or hide behind a pillar. Reach the throne
// before the toast ends.

import { glow, result } from "../lib/games.mjs?v=711d54671fed";

const { abs, atan2, cos, hypot, max, min, sin, PI, round } = Math;
const NAME = "patriarchassassin", TOAST = 32, CONE = 0.23;
const spots = [[0.3, 0.34], [0.7, 0.34], [0.12, 0.54], [0.5, 0.54], [0.88, 0.54], [0.3, 0.74], [0.7, 0.74]];

let W, H, throne, pillars, me, to, held, moving;
let state, t, phase, gaze, seen, heat, ended, streak = 0, last, stepAt, hum;

function lay({ width, height }) {
  const sx = W ? width / W : 1, sy = H ? height / H : 1;
  W = width; H = height;
  const r = max(4, round(min(W, H) * 0.05));
  throne = { x: W / 2, y: max(34, H * 0.13), r: r * 1.5 };
  pillars = spots.map(([x, y]) => ({ x: W * x, y: H * y, r }));
  if (me) { me.x *= sx; me.y *= sy; me.r = r * 0.5; }
}

function start($) {
  lay($.screen);
  me = { x: W / 2, y: H - 14, r: pillars[0].r * 0.5 };
  to = { ...me };
  held = moving = seen = false;
  state = "wait"; // wait → play → won | lost
  t = heat = 0;
  phase = Math.random() * PI * 2;
  gaze = PI / 2;
  last = stepAt = undefined;
}

// How far along a ray from the throne the first pillar stands.
function reach(a) {
  const dx = cos(a), dy = sin(a);
  let far = hypot(W, H);
  for (const p of pillars) {
    const ox = p.x - throne.x, oy = p.y - throne.y, along = ox * dx + oy * dy;
    if (along <= 0) continue;
    const off2 = ox * ox + oy * oy - along * along;
    if (off2 < p.r * p.r) far = min(far, along - Math.sqrt(p.r * p.r - off2));
  }
  return far;
}

function watched() {
  const a = atan2(me.y - throne.y, me.x - throne.x), d = hypot(me.x - throne.x, me.y - throne.y);
  return abs(a - gaze) < CONE && d < reach(a) + me.r;
}

function finish($, won, why) {
  state = won ? "won" : "lost";
  ended = { at: performance.now(), why };
  streak = won ? streak + 1 : 0;
  hum?.kill(0.1);
  hum = undefined;
  const { sound } = $;
  if (won) {
    sound.synth({ type: "noise-white", tone: 3000, duration: 0.12, volume: 0.4 });
    sound.synth({ type: "sawtooth", tone: 440, slide: 70, duration: 0.7, decay: 0.6, volume: 0.3 });
  } else {
    sound.synth({ type: "square", tone: 196, duration: 0.25, volume: 0.25 });
    sound.synth({ type: "square", tone: 131, duration: 0.6, attack: 0.25, volume: 0.25 });
  }
  result($, NAME, won);
}

function boot($) {
  start($);
}

function sim($) {
  const now = performance.now(), dt = min(0.05, (now - (last ?? now)) / 1000);
  last = now;
  if (state !== "play") return;
  const { sound } = $;
  t += dt;
  // His head wanders: a slow sweep with a quicker one on top, faster each win in a row.
  phase += dt * (0.85 + min(streak, 6) * 0.12);
  const wide = min(1.15, atan2(W / 2, H * 0.45));
  gaze = PI / 2 + wide * (0.78 * sin(phase) + 0.22 * sin(phase * 2.7 + 1));

  const dx = to.x - me.x, dy = to.y - me.y, d = hypot(dx, dy);
  moving = held && d > 1.5;
  if (moving) {
    const step = min(d, H * 0.12 * dt);
    me.x += (dx / d) * step;
    me.y += (dy / d) * step;
    for (const p of pillars) {
      const px = me.x - p.x, py = me.y - p.y, gap = hypot(px, py) || 1, need = p.r + me.r;
      if (gap >= need) continue;
      // Slide round the pillar on the side nearer the finger, so a straight walk never sticks.
      const side = -py * (to.x - me.x) + px * (to.y - me.y) >= 0 ? 1 : -1;
      const qx = px - (py / gap) * side * step, qy = py + (px / gap) * side * step, q = hypot(qx, qy) || 1;
      me.x = p.x + (qx / q) * need;
      me.y = p.y + (qy / q) * need;
    }
    me.x = max(me.r, min(W - me.r, me.x));
    me.y = max(throne.y, min(H - me.r - 6, me.y));
    if (now > (stepAt ?? 0)) {
      stepAt = now + 260;
      sound.synth({ type: "noise-white", tone: 500, duration: 0.03, volume: 0.06 });
    }
  }

  seen = watched();
  heat = max(0, heat + dt * (seen ? (moving ? 3 : 0.22) : -0.3));
  if (seen && !hum) hum = sound.synth({ type: "sawtooth", tone: 80, duration: "🔁", volume: 0.02 });
  hum?.update({ tone: 80 + heat * 160, volume: seen ? 0.04 + heat * 0.2 : 0, duration: 0.08 });

  if (hypot(me.x - throne.x, me.y - throne.y) < throne.r + me.r) return finish($, true, "down he goes");
  if (heat >= 1) return finish($, false, "seen");
  if (t >= TOAST) finish($, false, "the toast is over");
}

function act($) {
  const { event: e } = $;
  if (e.is("reframed")) return lay($.screen);
  if (e.is("touch")) {
    if (state === "won" || state === "lost") {
      if (performance.now() - ended.at > 900) start($);
      return;
    }
    if (state === "wait") state = "play";
    held = true;
  }
  if (e.is("touch") || e.is("draw")) to = { x: e.x, y: e.y };
  if (e.is("lift")) held = false;
}

function paint($) {
  const { wipe, ink, line, circle, write, screen } = $;
  if (screen.width !== W || screen.height !== H) lay(screen);
  wipe(38, 20, 30);
  const tile = max(8, round(min(W, H) / 10));
  for (let y = 0; y < H; y += tile) for (let x = (y / tile) % 2 ? tile : 0; x < W; x += tile * 2)
    ink(46, 25, 37).box(x, y, tile, tile);
  const rug = throne.r * 1.6;
  ink(96, 24, 40).box(round(W / 2 - rug / 2), throne.y, round(rug), H);

  // The gaze: a fan of rays, each stopped by the first pillar it meets.
  const far = hypot(W, H), rays = round(CONE * 2 * far * 0.7), hot = min(1, heat);
  const live = state === "play" || state === "wait";
  if (live) for (let i = 0; i <= rays; i++) {
    const a = gaze - CONE + (CONE * 2 * i) / rays, d = reach(a);
    ink(255, 230 - hot * 170, 150 - hot * 110, seen ? 74 : 46)
      .line(throne.x, throne.y, throne.x + cos(a) * d, throne.y + sin(a) * d);
  }

  for (const p of pillars) {
    ink(18, 10, 16, 150).circle(p.x + 2, p.y + 3, p.r, true);
    ink(170, 160, 150).circle(p.x, p.y, p.r, true);
    ink(214, 206, 196).circle(p.x - 1, p.y - 1, p.r * 0.62, true);
  }

  // The patriarch: a throne, a head that turns with his gaze, a crown, a beard.
  const R = throne.r, down = state === "won", look = down ? 0 : cos(gaze) * R * 0.3;
  ink(60, 36, 20).box(round(throne.x - R * 1.2), round(throne.y - R * 1.5), round(R * 2.4), round(R * 2.2));
  ink(150, 110, 40).box(round(throne.x - R * 1.2), round(throne.y - R * 1.5), round(R * 2.4), 2);
  const hx = throne.x + (down ? R * 0.9 : 0), hy = throne.y + (down ? R * 0.5 : 0);
  ink(120, 30, 50).circle(throne.x, throne.y + R * 0.2, R, true);
  ink(232, 190, 160).circle(hx + look, hy - R * 0.2, R * 0.62, true);
  ink(240, 240, 236).circle(hx + look, hy + R * 0.22, R * 0.4, true);
  ink(250, 205, 70).box(round(hx + look - R * 0.5), round(hy - R * 0.95), round(R), max(2, round(R * 0.28)));
  if (!down) ink(30, 18, 24).box(round(hx + look * 1.6 - R * 0.28), round(hy - R * 0.3), 1, 1).box(round(hx + look * 1.6 + R * 0.2), round(hy - R * 0.3), 1, 1);

  // The assassin: a hood, and a blade that shows only when moving.
  ink(10, 6, 12, 140).circle(me.x + 1, me.y + 2, me.r, true);
  ink(seen ? 90 : 34, 30, 60).circle(me.x, me.y, me.r, true);
  ink(210, 200, 230).box(round(me.x), round(me.y - me.r * 0.4), 1, 1);
  if (moving || down) ink(235, 240, 255).line(me.x + me.r, me.y, me.x + me.r, me.y - me.r * 1.3);
  if (seen && live) ink(255, 80, 80).write("!", { x: me.x, y: me.y - me.r - 12, center: "x" });

  // The toast runs out along the bottom; suspicion fills over it.
  const left = max(0, 1 - t / TOAST);
  ink(20, 10, 16).box(0, H - 4, W, 4);
  ink(236, 200, 120).box(0, H - 4, round(W * left), 2);
  ink(236, 68, 82).box(0, H - 2, round(W * hot), 2);

  glow($);
  const words = state === "wait" ? "hold to creep" : ended && !live ? ended.why : "";
  if (words) ink(255, 244, 230).write(words, { x: W / 2, y: H - 20, center: "x" });
  if (state === "wait") ink(200, 170, 180).write("freeze in his gaze", { x: W / 2, y: H - 32, center: "x" });
}

function leave() {
  hum?.kill(0.1);
  hum = undefined;
}

function meta() {
  return { title: "Patriarchassassin", desc: "Creep up the hall while the patriarch looks away.", genre: "game" };
}

export { boot, sim, act, paint, leave, meta };
