// Rise, 26.12.29
// The first line of the tale: "I'm a little donkey". One button. Aesel is
// asleep before dawn. Hold to stand it up, and let go between the marks:
// short of them it sinks back for one more try, past them it topples.

import { again, crossed, end, leave, press, round, tick, up } from "../lib/onebut.mjs?v=945d0065b90a";
import { amber, cream, gold, hash, oval, plum } from "../lib/onebut-art.mjs?v=1a32be989e43";
import { aesel, frame, mix, orb, scene, sing, told } from "../lib/onebut-tale.mjs?v=27899e3fa12c";

const { floor, max, min, round: whole } = Math;
const low = 0.62, high = 0.9; // The marks, as shares of standing.
const scale = ["d4", "e4", "f#4", "a4", "b4", "d5", "e5", "f#5", "a5"];
let r, was, stood, tries, holding;

function start($) {
  r = round($, 11, { set: "tale", call: "rise", hud: ["orchid", "white"] });
  was = told($, 0);
  stood = tries = 0;
  holding = false;
}

function boot($) {
  start($);
}

function paint($) {
  const st = scene($, 0), { r: p, cx, W, H, floor: f, k, head } = st, b = r.beat, won = r.result === "win", lost = r.result === "lose";
  // 🛖 The stable before dawn: a plank wall, a bed of straw, and a window.
  p([58, 40, 76], 0, 0, W, f);
  for (let x = (W % 12) >> 1; x < W; x += 12) p([46, 31, 64], x, 0, 1, f);
  for (let i = 0; i < 9; i++) p([72, 52, 92], whole(hash(i) * W), whole(hash(i + 20) * f), 3, 1);
  p([92, 64, 84], 0, f, W, H - f);
  p([128, 92, 100], 0, f, W, 2);
  // 🪟 The sun climbs into the window as Aesel gets up: between the marks, all of it is in the pane.
  const ww = 24 * k, wh = 26 * k, wx = st.lap % 2 ? max(4, cx - 6 * k - ww) : min(W - ww - 4, cx + 6 * k), top = max(head + 3, f - 34 * k - wh), sill = top + wh, rad = 5 * k;
  const day = min(1, stood / high), inside = stood >= low && stood <= high;
  const sy = sill - rad - ((stood - low) / (high - low)) * (wh - 2 * rad);
  p(plum, wx - 2, top - 2, ww + 4, wh + 4);
  for (let j = 0; j < wh; j++) p(mix(mix([40, 34, 96], [120, 170, 240], day), mix([92, 66, 140], [255, 200, 160], day), j / wh), wx, top + j, ww, 1);
  if (!lost || stood <= high) orb(p, wx + ww / 2, sy, rad, inside || won ? gold : amber, top, sill);
  p(plum, wx, top + (wh >> 1), ww, 1);
  p(plum, wx + (ww >> 1), top, 1, wh);
  p([150, 108, 110], wx - 4, sill + 2, ww + 8, 2 * k);
  // The light it throws on the floor, and the straw.
  const ax = st.lap % 2 ? min(W - 17 * k, cx + 16 * k) : max(17 * k, cx - 16 * k);
  if (st.lap === 2) { // A lantern, on a later lap.
    p(plum, cx, 0, 1, head + 4);
    p(plum, cx - 2 * k, head + 4, 4 * k + 1, 5 * k);
    p(floor(b * 2) % 2 ? gold : amber, cx - 2 * k + 1, head + 5, 4 * k - 1, 5 * k - 2);
  }
  if (inside || won) for (let j = 0; j < 3 * k; j++) p([170, 128, 110], ax - 6 * k + j * 2, f + 3 + j, 30 * k, 1);
  oval(p, [200, 156, 78], ax, f + 1, 19 * k, 3 * k);
  for (let i = 0; i < 16; i++) p(i % 3 ? gold : cream, ax - 17 * k + whole(hash(i + 5) * 34 * k), f - 1 - whole(hash(i + 60) * 2 * k), 3, 1);
  // Asleep, then getting its legs under it, then up.
  const name = won ? (floor(b * 2) % 2 ? "happy" : "idle") : lost || stood < 0.3 ? "sleepy" : stood < low ? "shy" : "wonder";
  aesel(p, ax, f, name, k);
  if (name === "sleepy") for (let i = 0; i < 3; i++) { // z z z
    const up = ((b * 0.5 + i / 3) % 1) * 14 * k;
    p(cream, ax + 12 * k + i * 3 * k, f - 16 * k - whole(up), 1 + i, 1);
  }
  frame(st, r, 0, b < 0 ? "wake up" : holding ? "let go in the window" : tries ? "once more" : "hold to raise the sun");
}

function act($) {
  const { event: e, sound } = $;
  if (press(r, e)) holding = true;
  else if (up(e) && holding && !r.result) {
    holding = false;
    if (stood >= low && stood <= high) return end(r, true, sound);
    if (stood > high || ++tries > 1) return end(r, false, sound); // Past the marks, or short twice.
    sound.synth({ type: "sine", tone: 294, slide: 220, duration: 0.14, volume: 0.2 });
  }
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  sing(r, sound, 0);
  if (r.result) return;
  if (holding) {
    stood += (r.dt * 2) / 3.5; // Up in three and a half beats.
    if (crossed(r, floor(r.beat * 2) / 2)) sound.synth({ type: "harp", tone: scale[min(8, floor(stood * 9))], duration: 0.2, volume: 0.28 });
    if (stood > 1) return end(r, false, sound);
  } else stood = max(0, stood - r.dt * 0.8); // It sinks back when let be.
  if (r.beat >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Rise", desc: "One button. Hold to stand the donkey up, and let go between the marks.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
