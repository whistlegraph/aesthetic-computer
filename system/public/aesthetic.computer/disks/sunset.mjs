// Sunset, 26.12.29
// The fifth line of the tale: "the sun goes down behind me". One button.
// The sun comes down the sky, faster as it goes. Press as it touches the
// hill to hold it there. Too soon and it shakes loose, once; too late and
// it is gone.

import { again, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=091055598d0a";
import { stage } from "../lib/onebut-art.mjs?v=8e487a83e13c";
import { backdrop, frame, picture, sing, suns, told } from "../lib/onebut-tale.mjs?v=92e3e92626ed";

const { max, round: whole } = Math;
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
function fall(st, b) {
  const { dusk: [x, low], high: top } = suns(st), k = way(b);
  return [x, k < 1 ? top + (low - top) * (1 - (1 - k) ** 2) : low + (k - 1) * 40];
}
const touching = (b) => way(b) >= touch[0] && way(b) <= touch[1];

function paint($) {
  const st = stage($), { cx } = st, b = r.beat, at = held?.at || fall(st, b), lost = r.result === "lose";
  backdrop(st, 4, was, b, lost && !held ? { sun: { at: [at[0], st.floor + 30] } } : { sun: { at: at.map(whole), color: touching(held?.b ?? b) ? [255, 132, 84] : [255, 196, 96] } });
  picture(st, 4, was, b, cx - 4, { name: r.result === "win" ? "happy" : undefined });
  frame(st, r, 4, b < from ? "stop the sun on the hill" : early ? "not yet..." : "press as it touches");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e) || since(r) < from) return;
  const b = since(r);
  if (touching(b)) {
    held = { b, at: fall(stage($), b) };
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
