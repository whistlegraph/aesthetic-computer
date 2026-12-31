// Sunset, 26.12.29
// The fifth line of the tale: "the sun goes down behind me". One button.
// The sun comes down the sky, faster as it goes. Press as it touches the
// hill to hold it there. Too soon and it shakes loose, once; too late and
// it is gone.

import { again, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=71d1f3299af4";
import { hills, land, sky, stars } from "../lib/onebut-art.mjs?v=16c7405c05a4";
import { NIGHT, aesel, back, frame, load, mix, orb, peak, scene, sing, stance, told } from "../lib/onebut-tale.mjs?v=749a9e3bbd8d";

const { max, min, round: whole } = Math;
const from = 4, till = 8; // The beats the sun is on its way down.
const touch = [0.82, 1.04]; // The shares of the way down between which it is on the hill.
let r, was, early, held;

function start($) {
  r = round($, 11, { set: "tale", call: "sunset", hud: ["coral", "white"] });
  was = told($, 4);
  early = 0;
  held = null; // Where the sun was stopped.
}

function boot($) {
  start($);
}

// How far down the sun is on beat `b`, as a share of the way, and where
// that puts it: it slows as it nears the hill, and then sinks behind it.
const way = (b) => max(0, (b - from) / (till - from));
const size = (st) => min(whole(st.W * 0.24), 20 * st.k);
function fall(st, b) {
  const rad = size(st), top = st.head + rad + 4, rest = st.floor - rad, k = way(b);
  // On the ground at the first share of `touch`, a third sunk by the last.
  const y = k < touch[0] ? top + (rest - top) * (1 - (1 - k / touch[0]) ** 1.6) : rest + ((k - touch[0]) / (touch[1] - touch[0])) * rad * 0.7;
  return [whole(st.W * 0.7), y];
}
const touching = (b) => way(b) >= touch[0] && way(b) <= touch[1];

function paint($) {
  const st = scene($, 4, 3), { r: p, W, floor: f, k } = st, b = r.beat, lost = r.result === "lose", gone = lost && !held;
  const w = way(held?.b ?? b), [sx, sy] = held?.at || fall(st, b), rad = size(st), x = whole(W * 0.36);
  // 🌇 Against the light: the sun comes down behind Aesel and the mountain, and they go dark.
  sky(st, mix([84, 62, 152], [40, 30, 92], gone ? 1 : w * 0.5), mix([255, 170, 110], gone ? [120, 70, 130] : [255, 120, 96], w));
  if (gone || w > 0.6) stars(st, b, gone ? 14 : 6);
  if (!gone) {
    orb(p, sx, sy, rad + 3 * k, [255, 190, 130], 0, f);
    orb(p, sx, sy, rad, touching(held?.b ?? b) ? [255, 120, 80] : [[255, 214, 110], [255, 170, 190], [255, 244, 214]][st.lap], 0, f);
    orb(p, sx - rad * 0.35, sy - rad * 0.35, max(2, rad >> 2), [255, 240, 190], 0, f);
  }
  hills(st, [96, 58, 122], 0, 9 * k);
  land(st, [176, 110, 130], [92, 58, 112], 0, false);
  if (!gone) for (let j = 0; j < 3; j++) p([255, 170, 120], sx - rad + j * 3 * k, f + 3 + j * 2, (rad - j * 3 * k) * 2, 1); // Its light on the ground.
  // Aesel's own shadow, longer as the sun gets low.
  for (let j = 0; j < min(9, whole(w * 10)); j++) p(NIGHT, x - 12 * k - j * 2, f + 2 + j, 18 * k, 1);
  aesel(p, x, f, r.result === "win" ? "happy" : stance(was, b), k, NIGHT);
  peak(st, ...back(st, x), load(st, was), { mono: NIGHT });
  frame(st, r, 4, b < from ? "stop the sun" : early ? "not yet..." : "press as it touches");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e) || since(r) < from) return;
  const b = since(r);
  if (touching(b)) {
    held = { b, at: fall(scene($, 4, 3), b) };
    sound.synth({ type: "harp", tone: "d5", duration: 1.2, volume: 0.6 });
    sound.synth({ type: "sine", tone: "a5", duration: 0.9, attack: 0.002, decay: 0.8, volume: 0.3 });
    return end(r, true, sound);
  }
  sound.synth({ type: "square", tone: 196, slide: 130, duration: 0.1, volume: 0.18 });
  if (++early > 1) end(r, false, sound);
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  sing(r, sound, 4);
  if (r.result) return;
  if (way(r.beat) > touch[1] + 0.06) end(r, false, sound); // Gone.
}

function meta() {
  return { title: "Sunset", desc: "One button. Press as the sun touches the hill.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
