// Trot, 26.12.29
// The third line of the tale: "I carry it all morning". One button. Two
// ticks count it in, then a step to every beat: press on each of six beats
// to walk. One stumble is let go; a second, or two beats missed, loses.

import { again, crossed, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=3771d85a933b";
import { cream, frost, gold, hash, hills, land, leaf, moss, oval, pink, plum, sky, sun } from "../lib/onebut-art.mjs?v=45db1fe3c5e0";
import { aesel, back, frame, load, peak, scene, sing, stance, told } from "../lib/onebut-tale.mjs?v=1191ea25af30";

const { abs, floor, max, min, round: whole, sin, PI } = Math;
const first = 4, steps = 6; // The beat of the first step, and how many there are.
const slack = () => max(0.24, 0.34 - r.level * 0.02);
let r, was, taken, slips, last;

function start($) {
  r = round($, 12, { set: "tale", call: "trot", hud: ["gold", "white"] });
  was = told($, 2);
  taken = []; // For each beat walked: true once its step is in.
  slips = 0;
  last = -9;
}

function boot($) {
  start($);
}

const walked = () => taken.filter(Boolean).length;

function paint($) {
  const st = scene($, 2, 4), { r: p, cx, W, floor: f, k, head } = st, b = r.beat, x = cx - 2 * k, done = walked(), stride = 16 * k;
  // 🛣️ The road rolls by from a beat before the first step, and the sun climbs as the steps go in.
  const go = max(0, b - (first - 1)) * stride, low = f - 10 * k;
  sky(st, [136, 190, 255], [255, 236, 208]);
  sun(p, 13, whole(low - (low - head - 12) * min(1, done / steps)), b);
  hills(st, [164, 216, 200], go * 0.12, 16 * k);
  hills(st, [126, 218, 140], go * 0.35, 9 * k);
  for (let i = 0; i < 5; i++) { // Trees go by.
    const span = W + 40 * k, tx = ((((i * 0.2 + hash(i) * 0.1) * span - go * 0.6) % span) + span) % span - 20 * k;
    p(plum, tx - k, f - 9 * k, 2 * k, 9 * k);
    if (st.lap === 1) for (let j = 0; j < 14 * k; j++) { // Pines, on the second lap.
      const half = 1 + whole((j % (5 * k)) * 0.9 + j * 0.15);
      p(plum, tx - half - 1, f - 20 * k + j, half * 2 + 2, 1);
      p(moss, tx - half, f - 20 * k + j, half * 2, 1);
    } else {
      oval(p, plum, tx, f - 13 * k, 5 * k + 1, 6 * k + 1);
      oval(p, st.lap ? (i % 2 ? pink : frost) : i % 2 ? moss : leaf, tx, f - 13 * k, 5 * k, 6 * k); // Blossom, on the third.
    }
  }
  land(st, [196, 240, 160], [70, 168, 124], go);
  p([240, 226, 184], 0, f + 2, W, 5 * k);
  p([212, 192, 148], 0, f + 2 + 5 * k, W, 1);
  // A stone in the road for each step, under Aesel's hooves on its beat.
  for (let i = 0; i < steps; i++) {
    const sx = x + (first + i - b) * stride;
    if (sx < -8 || sx > W + 8) continue;
    oval(p, plum, sx, f + 2 + 2 * k, 4 * k + 1, k + 2);
    oval(p, taken[i] ? gold : b > first + i + 0.5 ? [190, 176, 190] : cream, sx, f + 2 + 2 * k, 4 * k, k + 1);
  }
  const ago = b - last, moving = ago < 0.5, hop = moving ? whole(abs(sin(ago * 2 * PI)) * 2 * k) : 0;
  aesel(p, x, f - hop, r.result === "win" ? "happy" : moving ? "run" + (floor(b * 4) % 4) : stance(was, b), k);
  peak(st, ...back(st, x, hop), load(st, was), { lean: moving ? sin(ago * 2 * PI) * 2 * k : 0, flag: b });
  const on = floor(b) - first;
  frame(st, r, 2, b < first - 2 ? "walk on the beat" : b < first ? ["ready", "go"][floor(b) - first + 2] ?? "" : on < steps ? "step" : "");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  const b = since(r), i = whole(b) - first;
  if (b < first - 0.5) return; // The line is still being sung.
  if (i >= 0 && i < steps && !taken[i] && abs(b - whole(b)) <= slack()) {
    taken[i] = true;
    last = b;
    sound.synth({ type: "noise-white", tone: 300, duration: 0.05, attack: 0.001, decay: 0.3, volume: 0.3 });
    sound.synth({ type: "harp", tone: ["d5", "e5", "f#5", "a5", "b5", "d6"][walked() - 1], duration: 0.25, volume: 0.36 });
    return;
  }
  slips++;
  sound.synth({ type: "square", tone: 196, slide: 130, duration: 0.1, volume: 0.18 });
  if (slips > 1) end(r, false, sound);
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  sing(r, sound, 2);
  if (r.result) return;
  for (const b of [first - 2, first - 1]) cue(r, sound, b, { type: "sine", tone: "a5", duration: 0.08, attack: 0.002, decay: 0.5, volume: 0.3 }); // Ready, go.
  for (let i = 0; i < steps; i++) cue(r, sound, first + i, { type: "sine", tone: "d5", duration: 0.06, attack: 0.002, decay: 0.5, volume: 0.16 }); // The beat to step on.
  const missed = () => Array.from({ length: steps }, (_, i) => i).filter((i) => !taken[i] && r.beat > first + i + slack()).length;
  if (missed() > 1) return end(r, false, sound);
  if (crossed(r, first + steps - 1 + slack() + 0.2) || r.beat >= r.beats) end(r, walked() >= steps - 1, sound);
}

function meta() {
  return { title: "Trot", desc: "One button. Press on every beat to walk the donkey through the morning.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
