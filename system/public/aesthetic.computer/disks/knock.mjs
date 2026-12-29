// Knock, 26.12.28
// One button. The owl hoots a little pattern and the porch lanterns light
// to it. Then it is your turn: knock it back on the same beats.

import { after, again, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=952222028181";
import { candy, frame, glint, gold, ice, moon, oval, pink, pixel, plum, quaver, rose, shower, sky, stage, stars, white } from "../lib/onebut-art.mjs?v=557ecc282c6f";
import { boards, glow, lantern, mascot, mauve, night, owl, pumpkin } from "../lib/onebut-spooky.mjs?v=811bbb4dafa2";

const { abs, floor, max, min, random, round: whole, sin, PI } = Math;
const easy = [[0, 1, 2], [0, 2], [0, 1, 3]], more = [[0, 2, 3], [0, 1, 2, 3]];
const rise = ["d5", "f5", "a5", "d6"];
let r, hoots, hits, misses, knocked, lit;

function start($) {
  r = round($, 10, { set: "spooky", call: "knock", hud: ["khaki", "peru"] });
  const all = r.level < 2 ? easy : [...easy, ...more];
  hoots = all[floor(random() * all.length)]; // The beats of the first bar it hoots on.
  hits = hoots.map(() => 0); // 1 is knocked back and -1 is let go by.
  misses = 0;
  knocked = lit = -9;
}

// How far off its beat a knock may land, in beats.
const slack = () => max(0.38, 0.45 - r.level * 0.02);

// One slip is forgiven. With every hoot answered or gone by, the door opens.
function settle(sound, slip) {
  if (slip && ++misses > 1) return end(r, false, sound);
  if (hits.every(Boolean)) end(r, true, sound);
}

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose", mine = b >= 3.6;
  const X = (d) => cx + whole(d * min(1.2, W / 86));
  sky(st, night, mauve);
  stars(st, b, 10);
  moon(p, W - 16, max(6, min(15, f - 62)));
  // The front of the house, and the porch roof a little crooked on it.
  const eave = f - 47;
  p([122, 94, 172], 0, eave, W, 47);
  for (let y = eave + 3; y < f; y += 5) p([108, 82, 158], 0, y, W, 1);
  for (let x = -2; x < W; x += 6) {
    const dip = whole((x / W) * 2);
    oval(p, plum, x + 3, eave - 4 + dip, 4, 4);
    oval(p, x % 12 ? [168, 104, 160] : [150, 92, 150], x + 3, eave - 5 + dip, 3, 3);
  }
  p(plum, 0, eave - 1, W, 3);
  p([196, 146, 166], 0, eave - 1, W, 1);
  boards(st);
  // A lit window by the door.
  const wx = X(-41);
  p(plum, wx - 1, f - 33, 12, 15);
  p(glow, wx, f - 32, 10, 13);
  p([255, 244, 200], wx + 1, f - 31, 3, 4);
  p(plum, wx + 5, f - 32, 1, 13);
  p(plum, wx, f - 26, 10, 1);
  p([196, 146, 166], wx - 2, f - 18, 14, 1);
  // The door, and who is behind it.
  p(plum, cx - 11, f - 30, 22, 30);
  if (won) {
    p(glow, cx - 9, f - 28, 18, 28);
    p([255, 244, 200], cx - 6, f - 28, 12, 28);
    pumpkin(p, cx - 1, f - whole(abs(sin(after(r) * PI)) * 2), { size: 6, lit: true });
    p(plum, cx + 7, f - 28, 3, 28);
    p([206, 118, 140], cx + 8, f - 28, 1, 28);
  } else {
    p([206, 118, 140], cx - 9, f - 28, 18, 28);
    for (const [dx, dy, h] of [[-7, -26, 10], [1, -26, 10], [-7, -13, 11], [1, -13, 11]]) {
      p([176, 92, 124], cx + dx, f + dy, 6, h);
      p([226, 146, 160], cx + dx, f + dy, 6, 1);
    }
    p(plum, cx + 5, f - 15, 3, 3);
    p(gold, cx + 6, f - 15, 1, 2);
  }
  p(plum, cx - 10, f, 20, 3);
  for (let i = 0; i < 6; i++) p(i % 2 ? pink : rose, cx - 9 + i * 3, f + 1, 3, 1);
  pumpkin(p, X(19), f + 1, { size: 5 });
  // Four hooks for the four beats of a bar, and a lantern on each beat hooted.
  const hook = (k) => X(-24 + k * 16);
  for (let k = 0; k < 4; k++) {
    const i = hoots.indexOf(k), x = hook(k);
    if (i < 0) p(plum, x, eave + 2, 1, 2);
    else if (hits[i] > 0) lantern(p, x, eave + 2, b - lit < 0.5 ? 2 : 1, gold);
    else lantern(p, x, eave + 2, mine || lost || b < k ? 0 : b - k < 0.6 ? 2 : 1, ice);
  }
  // A firefly keeps the beat along them.
  if (b >= 0 && !r.result) {
    const beat = ((b % 4) + 4) % 4, on = floor(beat), hop = beat - on;
    const fx = hook(on) + (hook((on + 1) % 4) - hook(on)) * hop, fy = eave + 17 - sin(hop * PI) * (on === 3 ? 6 : 3);
    oval(p, [255, 240, 150, 70], fx, fy, 3, 3);
    glint(p, fx, fy, hop < 0.3 ? 1 : 0, mine ? gold : white);
  }
  // The owl on its post.
  const ox = X(33), hooting = !mine && !r.result && hoots.some((h) => b >= h && b - h < 0.5);
  p(plum, ox - 4, f - 13, 8, 13);
  p([168, 118, 138], ox - 3, f - 12, 6, 12);
  p([200, 150, 164], ox - 3, f - 12, 6, 1);
  owl(p, ox, f - 13, { hoot: hooting, blink: won || (!hooting && floor(b) % 4 === 3 && b % 1 < 0.2) });
  if (hooting) pixel(p, quaver, candy, ox - 15, f - 36 - whole((b % 1) * 6));
  const tap = b - knocked < 0.25 && !r.result;
  mascot(p, cx - 21 + (tap ? 2 : 0), f + 2, {
    look: won ? "joy" : lost ? "dizzy" : tap ? "sleep" : mine ? "open" : "wow",
    lift: 3 + (won ? whole(abs(sin(after(r) * PI)) * 4) : whole(0.5 + 0.5 * sin(b * PI))), wave: b, arms: won || tap ? 1 : 0,
  });
  if (tap) glint(p, cx - 11, f - 21, 2, gold);
  shower(st, cx, f - 26, after(r), won);
  frame(st, r, b < 0 ? "echo the owl" : mine ? "knock it back!" : "listen...");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  const b = since(r);
  if (b - knocked < 0.2) return; // A bounce of the finger.
  knocked = b;
  sound.synth({ type: "square", tone: "d3", duration: 0.05, volume: 0.3 });
  sound.synth({ type: "noise-white", tone: 600, duration: 0.05, volume: 0.2 });
  const i = hoots.findIndex((h, k) => !hits[k] && abs(b - h - 4) <= slack());
  if (i < 0) return b < 4 - slack() ? null : settle(sound, true); // Before its turn a knock is only a knock.
  hits[i] = 1;
  lit = b;
  sound.synth({ type: "harp", tone: rise[i], duration: 0.3, volume: 0.4 });
  settle(sound, false);
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  hoots.forEach((h, i) => {
    cue(r, sound, h, { type: "triangle", tone: "a4", slide: "f4", duration: 0.3, attack: 0.04, decay: 0.6, vibrato: 0.3, volume: 0.42 });
    if (!hits[i] && !r.result && r.beat > h + 4 + slack()) {
      hits[i] = -1;
      settle(sound, true);
    }
  });
  for (let k = 4; k < 8; k++) cue(r, sound, k, { type: "sine", tone: "d6", duration: 0.04, volume: 0.1 });
  if (!r.result && r.beat >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Knock", desc: "One button. Knock the owl's rhythm back on the door.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
