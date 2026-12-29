// Moonwalk, 26.12.28
// One button. Bolt walks along a little half moon by itself: press to turn
// it around before it steps off an end. A star waits near each end, and the
// moon is won with both: turning early, or tapping about, never reaches one.

import { after, again, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=2cdf1df45d96";
import { frame, glint, gold, pink, plum, rose, shower, stage, white } from "../lib/onebut-art.mjs?v=557ecc282c6f";
import { backdrop, half, mascot, planet } from "../lib/onebut-space.mjs?v=e3b67a99e813";

const { abs, floor, min, random, round: whole, sin, PI } = Math;
const edge = 26; // How far from the middle Bolt can stand, in units.
const warn = 0.75; // Beats of wobble before the edge.
const butter = [250, 238, 186], honey = [232, 214, 160];
let r, pos, dir, turned, warned, stars;

function start($) {
  r = round($, 9, { set: "space", call: "moonwalk", hud: ["silver", "gold"] });
  pos = 0;
  dir = random() < 0.5 ? -1 : 1;
  turned = -9;
  warned = false;
  stars = [-18, 18]; // One to pick up near each end: both, to win.
}

const pace = () => min(14, 10 + r.level); // Units a beat.
const left = () => (edge - dir * pos) / pace(); // Beats until the edge.

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose", t = after(r), y = f - 12;
  backdrop(st, b, { top: [14, 18, 58], bottom: [78, 70, 170], land: false });
  planet(p, 15, y + 54, 7, [150, 214, 250], [190, 246, 180], false); // On a tall screen, one more far below.
  // The half moon, flat side up, and a flag planted on it.
  half(p, plum, cx, y - 1, edge + 6, 17, -1);
  half(p, butter, cx, y, edge + 5, 15, -1);
  half(p, honey, cx + 3, y + 5, edge - 4, 9, -1);
  p(white, cx - edge - 4, y, edge * 2 + 8);
  for (const [dx, dy, a] of [[-16, 4, 4], [6, 3, 3], [18, 6, 2], [-4, 9, 3]]) {
    half(p, honey, cx + dx, y + dy, a, 2, -1);
    p(white, cx + dx - a + 1, y + dy + 2, a * 2 - 2);
  }
  p(plum, cx + 4, y - 17, 2, 17);
  for (let i = 0; i < 9; i++) p(i < 8 ? pink : rose, cx + 6 + i, y - 16 + (floor(b * 2 + i / 3) % 2), 1, 6);
  for (const d of [-1, 1]) if (!r.result && dir === d && left() < warn && floor(b * 8) % 2) p(rose, cx + d * (edge + 3) - 2, y, 4, 2);
  for (const s of stars) {
    glint(p, cx + s, y - 6 - (floor(b) % 2), 2, gold);
    p(white, cx + s, y - 6 - (floor(b) % 2));
  }
  // Bolt steps on the half beat, wobbles at an end and tumbles off it.
  const shaky = !r.result && left() < warn, walk = !r.result && b >= 0;
  const x = cx + pos + (lost ? dir * min(8, t * 8) : shaky ? floor(b * 8) % 2 : 0);
  const drop = lost ? whole(t * t * 30) : won ? -whole(abs(sin(t * PI)) * 5) : 0;
  mascot(p, x, y + 1 + drop, {
    look: won ? "joy" : lost ? "dizzy" : shaky ? "wow" : "open", arms: won || shaky || lost ? 1 : 0,
    step: walk && floor(b * 2) % 2 ? dir : walk ? -dir : 0, squash: b - turned < 0.2 ? 1 : 0, blink: b - floor(b) < 0.25,
  });
  shower(st, x, y - 22, t, won);
  frame(st, r, shaky ? "turn around!" : b < 0 ? "get both stars" : "tap to turn around");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  dir = -dir;
  turned = since(r);
  warned = false;
  sound.synth({ type: "square", tone: dir < 0 ? "c5" : "e5", slide: dir < 0 ? "e5" : "a5", duration: 0.1, attack: 0.002, decay: 0.6, volume: 0.16 });
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result || r.beat < 0) return;
  pos += dir * pace() * min(0.2, r.beat - r.was);
  const near = stars.find((s) => abs(s - pos) < 3);
  if (near) {
    stars = stars.filter((s) => s !== near);
    sound.synth({ type: "sine", tone: stars.length ? "e6" : "a6", duration: 0.2, attack: 0.002, decay: 0.8, volume: 0.26 });
    if (!stars.length) return end(r, true, sound);
  }
  if (left() < warn && !warned) {
    warned = true;
    for (const at of [0, 120]) sound.synth({ type: "square", tone: "e6", duration: 0.06, volume: 0.14, at: Date.now() + at });
  }
  if (left() <= 0) {
    sound.synth({ type: "square", tone: "a4", slide: "a2", duration: 0.5, volume: 0.2 });
    return end(r, false, sound);
  }
  if (r.beat >= r.beats - 1) end(r, false, sound); // Still on the moon, but a star short.
}

function meta() {
  return { title: "Moonwalk", desc: "One button. Turn Bolt around before it walks off the moon.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
