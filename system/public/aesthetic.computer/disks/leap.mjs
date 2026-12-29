// Leap, 26.12.28
// One button. The bun runs through the meadow and a toadstool comes up on
// every fourth beat: press to hop over it.

import { after, again, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=952222028181";
import { amber, bun, candy, clouds, cream, frame, hills, land, leaf, moss, oval, pixel, plum, rose, shower, sky, stage, sun, white } from "../lib/onebut-art.mjs?v=557ecc282c6f";

const { abs, max, round: whole, sin, PI } = Math;
const speed = 20; // Units of ground a beat.
const air = 1.7, height = 19; // A hop, in beats and units.
const breath = 0.3; // Beats on the ground before the next hop: hopping without a stop lands on a toadstool.
const carrot = ["...l.l.", "....l..", "..#g#..", "..#g#..", "...#..."];
let r, shrooms, jumped, hit;

function start($) {
  r = round($, 12, { call: "leap", hud: ["red", "white"] });
  shrooms = r.level < 2 ? [4, 8] : r.level < 4 ? [4, 7, 10] : [3, 6, 8, 10];
  jumped = hit = -9;
}

// How high the bun is at beat `b`.
const up = (b) => {
  const t = (b - jumped) / air;
  return t > 0 && t < 1 ? height * 4 * t * (1 - t) : 0;
};

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st;
  const won = r.result === "win", lost = r.result === "lose";
  const b = lost ? hit : r.beat, far = max(0, b) * speed, x = cx - 20;
  sky(st, [132, 196, 255], [226, 250, 222]);
  sun(p, W - 14, 14, r.beat);
  clouds(st, r.beat);
  hills(st, leaf, far * 0.3);
  land(st, [196, 240, 160], moss, far);
  for (const at of shrooms) {
    const sx = whole(x + (at - b) * speed);
    if (sx < -12 || sx > W + 12) continue;
    p(plum, sx - 3, f - 5, 6, 6);
    p(cream, sx - 2, f - 4, 4, 5);
    oval(p, plum, sx, f - 7, 7, 4);
    oval(p, rose, sx, f - 7, 6, 3);
    p(white, sx - 4, f - 8, 2);
    p(white, sx + 1, f - 9, 2);
    p(white, sx + 3, f - 7, 1);
  }
  const prize = whole(x + (shrooms.at(-1) + 1.4 - b) * speed);
  if (!won && prize < W + 8) pixel(p, carrot, { ...candy, g: amber }, prize - 3, f - 6);
  const high = up(b), stride = high ? 0 : whole(abs(sin(b * PI * 2)) * 2);
  bun(p, x, f - whole(high) - stride - (won ? whole(abs(sin(after(r) * PI)) * 4) : 0), {
    look: won ? "joy" : lost ? "dizzy" : high ? "wow" : "open",
    squash: lost ? 2 : high ? -1 : stride ? 0 : 1, ears: high > 6 ? 1 : 0,
  });
  shower(st, x, f - 14, after(r), won);
  frame(st, r, "hop the toadstools");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e) || since(r) - jumped < air + breath) return;
  jumped = since(r);
  sound.synth({ type: "sine", tone: "c5", slide: "c6", duration: 0.16, volume: 0.36 });
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  for (const at of shrooms) {
    // A tick-tock into each toadstool, so the hop can be felt coming.
    cue(r, sound, at - 2, { type: "sine", tone: "g5", duration: 0.08, volume: 0.22 });
    cue(r, sound, at - 1, { type: "sine", tone: "g5", duration: 0.08, volume: 0.22 });
    if (abs(at - r.beat) * speed < 5 && up(r.beat) < 6) {
      hit = r.beat;
      sound.synth({ type: "square", tone: 180, slide: 90, duration: 0.2, volume: 0.22 });
      return end(r, false, sound);
    }
  }
  if (r.beat > shrooms.at(-1) + 1) {
    sound.synth({ type: "harp", tone: "g6", duration: 0.3, volume: 0.4 });
    end(r, true, sound);
  }
}

function meta() {
  return { title: "Leap", desc: "One button. Hop the bun over the toadstools.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
