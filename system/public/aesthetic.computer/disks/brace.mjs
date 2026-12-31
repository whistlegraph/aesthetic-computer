// Brace, 26.12.29
// The fourth line of the tale: "I carry it past noon". One button. Two
// gusts cross the hill. Hold while a gust blows and the mountain stays up;
// let go when it passes, or the mountain is pushed over the other way.

import { again, cue, end, leave, press, round, tick, up } from "../lib/onebut.mjs?v=71d1f3299af4";
import { cloud, land, leaf, moss, oval, plum, sky, sun, white } from "../lib/onebut-art.mjs?v=16c7405c05a4";
import { aesel, back, frame, load, peak, scene, sing, stance, told } from "../lib/onebut-tale.mjs?v=e2a2273aa33a";

const { abs, floor, max, min, round: whole } = Math;
const rocks = [[[232, 170, 132], [246, 196, 150], [206, 140, 120]], [[214, 110, 96], [240, 150, 120], [170, 80, 90]], [[226, 226, 240], [255, 255, 255], [190, 190, 220]]];
const gusts = [[4, 5.6], [7, 8.8]]; // The beats each gust blows from and to.
let r, was, lean, holding, wind;

function start($) {
  r = round($, 11, { set: "tale", call: "brace", hud: ["skyblue", "white"] });
  was = told($, 3);
  lean = 0; // -1 to 1: at either end the mountain is off.
  hush();
}

function hush() {
  holding = false;
  wind?.kill?.(0.1);
  wind = null;
}

function boot($) {
  start($);
}

const blowing = (b) => gusts.some(([from, to]) => b >= from && b < to);
const coming = (b) => gusts.some(([from]) => b >= from - 1 && b < from);

function paint($) {
  const st = scene($, 3), { r: p, cx, W, floor: f, k, head } = st, b = r.beat, x = cx - 2 * k, lost = r.result === "lose";
  // 🏜️ Noon on the flats: a high sun, far mesas, and nothing to stand behind.
  sky(st, [70, 164, 255], [236, 244, 255]);
  sun(p, W - 16, head + 12, b);
  for (let i = 0; i < 3; i++) {
    const mx = whole((i * 0.42 - 0.08) * W), wide = whole(W * 0.3), tall = (9 + i * 4) * k;
    const [rock, lit, shade] = rocks[st.lap]; // Sandstone, then red rock, then salt.
    p(rock, mx, f - tall, wide, tall);
    p(lit, mx, f - tall, wide, k);
    p(shade, mx + wide - 3 * k, f - tall, 3 * k, tall);
  }
  land(st, [250, 228, 160], [224, 184, 116], 0, false);
  // 🌬️ The gust: a cloud across the top, streaks down the whole sky, a weed bowling along the ground.
  let blow = 0;
  gusts.forEach(([from, to], n) => {
    const t = (b - (from - 1)) / (to - from + 1);
    if (t < 0 || t > 1.15) return;
    blow = b >= from && b < to ? 1 : 0.3;
    cloud(p, -18 * k + t * (W + 36 * k), head + 8 + n * 4, k);
    for (let i = 0; i < 9; i++) p(white, ((-30 + t * (W + 70) * 1.6 - i * 23) % (W + 40)) - 10, head + 6 + whole(i * (f - head - 8) / 9), 8 + (i % 3) * 5, 1);
    const wx = -10 + t * (W + 20), wy = f - 3 * k - whole(abs(Math.sin(t * 22)) * 5 * k);
    oval(p, [150, 104, 84], wx, wy, 3 * k, 3 * k);
    oval(p, [206, 160, 110], wx, wy, 3 * k - 1, 3 * k - 1);
    p([150, 104, 84], wx - 2 * k, wy, 4 * k, 1);
  });
  for (const [at, tall] of [[0.12, 15], [0.9, 11]]) { // Cactus, bent by the wind.
    for (let j = 0; j < tall * k; j++) {
      const bend = whole(blow * (j / (tall * k)) ** 2 * 4 * k), bx = whole(at * W) + bend, y = f - 1 - j;
      p(plum, bx - 2 * k, y, 4 * k, 1);
      p(j % 3 ? moss : leaf, bx - 2 * k + 1, y, 4 * k - 2, 1);
      if (j === whole(tall * k * 0.5)) p(moss, bx - 5 * k, y - 3 * k, 2 * k, 4 * k), p(moss, bx - 5 * k, y, 4 * k, k);
    }
  }
  const high = load(st, was);
  aesel(p, x, f, r.result === "win" ? "happy" : holding ? "wonder" : lost ? "shy" : stance(was, b), k);
  peak(st, ...back(st, x), lost ? high * 0.4 : high, { lean: lost ? (lean > 0 ? high : -high) * 0.9 : lean * high * 0.45, flag: lost ? undefined : b });
  frame(st, r, 3, blowing(b) ? "hold!" : holding ? "let go" : coming(b) ? "here it comes" : b < 3 ? "brace for the wind" : "");
}

function act($) {
  const { event: e } = $;
  if (press(r, e)) holding = true;
  else if (up(e)) holding = false;
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  sing(r, sound, 3);
  if (r.result) return hush();
  const b = r.beat, gust = blowing(b), beats = r.dt * 2;
  if (gust && !wind) wind = sound.synth({ type: "noise-white", tone: 700, duration: "🔁", attack: 0.2, volume: 0.12 });
  else if (!gust && wind) wind.kill?.(0.3), (wind = null);
  gusts.forEach(([from]) => cue(r, sound, from - 1, { type: "sine", tone: "f#5", slide: "a5", duration: 0.4, volume: 0.2 })); // Here it comes.
  // The wind pushes it over; a hold pushes back, and with no wind pushes it over the other way.
  if (gust) lean += holding ? -min(abs(lean), beats * 1.2) * Math.sign(lean) : beats * 0.95;
  else if (holding && b > 0) lean -= beats * 0.8;
  else lean -= min(abs(lean), beats * 0.6) * Math.sign(lean);
  if (abs(lean) >= 1) {
    sound.synth({ type: "triangle", tone: 147, slide: 82, duration: 0.3, volume: 0.3 });
    return end(r, false, sound);
  }
  if (b >= gusts.at(-1)[1] + 0.4) end(r, true, sound);
}

function meta() {
  return { title: "Brace", desc: "One button. Hold while the wind blows and let go when it passes.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
