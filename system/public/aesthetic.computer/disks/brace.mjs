// Brace, 26.12.29
// The fourth line of the tale: "I carry it past noon". One button. Two
// gusts cross the hill. Hold while a gust blows and the mountain stays up;
// let go when it passes, or the mountain is pushed over the other way.

import { again, cue, end, leave, press, round, tick, up } from "../lib/onebut.mjs?v=091055598d0a";
import { cloud, stage, white } from "../lib/onebut-art.mjs?v=8e487a83e13c";
import { backdrop, frame, picture, sing, told } from "../lib/onebut-tale.mjs?v=92e3e92626ed";

const { abs, floor, max, min } = Math;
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
  const st = stage($), { r: p, cx, W, floor: f } = st, b = r.beat, x = cx - 4, lost = r.result === "lose";
  backdrop(st, 3, was, b);
  // The gust: a cloud that crosses from the left, and streaks of wind with it.
  gusts.forEach(([from, to], n) => {
    const k = (b - (from - 1)) / (to - from + 1);
    if (k < 0 || k > 1.15) return;
    cloud(p, -18 + k * (W + 36), f - 40 - n * 4, 0.9);
    for (let i = 0; i < 5; i++) p(white, -30 + k * (W + 60) - i * 13, f - 34 + i * 5, 7 + (i % 2) * 4, 1);
  });
  picture(st, 3, was, b, x, { lean: lost ? (lean > 0 ? 16 : -16) : lean * 9, name: r.result === "win" ? "happy" : holding ? "wonder" : lost ? "shy" : undefined, high: lost ? 6 : undefined });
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
