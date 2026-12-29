// Squirt, 26.12.28
// One button. Hold to fill Ink with water and let go to jet over to the
// rock: a row of bubbles shows where it will land. Short of the rock, Ink
// swims back for one more go; past it, the trip is over.

import { after, again, crossed, end, leave, press, round, since, tick, up } from "../lib/onebut.mjs?v=e701e50af00b";
import { frame, glint, gold, pink, plum, rose, shower, stage, white } from "../lib/onebut-art.mjs?v=45e25cb45323";
import { backdrop, bubble, coral, fish, kelp, lilac, mascot, pale, rock, stone, teal, wreck } from "../lib/onebut-sea.mjs?v=71e48c6f3a15";

const { abs, floor, max, min, round: whole, sin, PI } = Math;
const span = 80; // Units a full jet carries Ink.
const rockAt = 50, rockWide = 13; // The rock from Ink's seat, and how far off its middle a landing may be.
const flight = 1; // Beats in the water.
const scale = ["f4", "g4", "a4", "c5", "d5", "f5", "g5", "a5", "c6"];
let r, mode, charge, jet;

function start($) {
  r = round($, 12, { set: "sea", call: "squirt" });
  mode = "sit"; // Then "fill", "jet", and "flop" after a short one.
  charge = 0;
  jet = null; // The beat Ink let go, how far it goes, and the beat it came down.
}

// Beats to fill right up.
const full = () => max(3, 4 - r.level * 0.25);
const good = (far) => abs(far - rockAt) <= rockWide;

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose", t = after(r);
  const x0 = cx - 34, y0 = f - 5, tx = x0 + rockAt, top = f - 11;
  backdrop(st, b, { top: [92, 196, 232], bottom: [50, 104, 204], far: [70, 138, 214], light: 30 });
  wreck(p, cx - 6, f);
  kelp(p, W - 4, f, 24, b, { stem: teal });
  coral(p, W - 13, f + 1, lilac);
  fish(p, W + 10 - ((b * 4 + 20) % (W + 30)), f - 34 + whole(sin(b * PI / 2) * 2), [255, 168, 140], -1);
  rock(p, x0, f + 1, 12, 6);
  // The rock to land on, with a bed of anemone on top.
  p(plum, tx - 13, top - 1, 26, 13);
  p(plum, tx - 15, top + 3, 30, 9);
  p(stone, tx - 12, top, 24, 11);
  p(stone, tx - 14, top + 4, 28, 7);
  p(pale, tx - 12, top, 24, 2);
  p(pale, tx - 9, top + 5, 3);
  p(pale, tx + 5, top + 7, 4);
  for (let i = -5; i < 5; i++) {
    const tuft = (i + floor(b)) % 2 ? 1 : 0;
    p(plum, tx + i * 2 - 1, top - 3 - tuft, 3, 3 + tuft);
    p(i % 2 ? pink : rose, tx + i * 2, top - 2 - tuft, 2, 2 + tuft);
  }
  // Where a jet of `far` units is after `k` of its flight.
  const path = (far, k) => [x0 + far * k, y0 + ((good(far) ? top - 2 : f) - y0) * k - sin(k * PI) * (10 + far * 0.14)];
  let x = x0, y = y0, look = "open", squash = 0, puff = 0;
  if (mode === "fill") {
    const far = charge * span, fine = good(far);
    for (let k = 0.14; k < 1; k += 0.14) {
      const [px, py] = path(far, k);
      p([72, 40, 81, 110], px, py + 1, 2, 2);
      p(fine ? gold : white, px, py, 2, 2);
    }
    const [lx, ly] = path(far, 1);
    glint(p, min(W - 3, lx), ly - 2, 1 + (floor(b * 4) % 2), fine ? gold : white);
    puff = charge * 3;
    x += charge > 0.8 ? floor(b * 12) % 2 : 0;
  } else if (jet) {
    const back = jet.land ? min(1, (b - jet.land - 0.6) / (jet.back - 0.6)) : 0; // Of the swim back.
    [x, y] = path(jet.far, min(1, (b - jet.at) / flight));
    x = min(W - 9, x);
    if (won) y -= whole(abs(sin(t * PI)) * 4);
    else if (lost || (mode === "flop" && back < 0)) squash = 2; // Flat on the sand.
    else if (mode === "jet") {
      for (let i = 1; i < 4; i++) bubble(p, x - i * 5, y - 8 + ((i * 3 + floor(b * 8)) % 5), 1 + (i % 2));
      look = "wow";
      squash = -1;
    } else {
      x += (x0 - x) * back;
      y += (y0 - y) * back - sin(back * PI) * 6;
    }
    if (squash > 0) look = "dizzy";
  }
  if (won) look = "joy";
  else if (lost) look = "dizzy";
  if (!won) glint(p, tx, top - 12 + whole(sin(b * PI) * 1.5), 1, gold);
  mascot(p, x, y, { look, squash, puff, wave: b * (mode === "flop" ? 4 : 1) });
  shower(st, tx, top - 26, t, won);
  frame(st, r, mode === "fill" ? (good(charge * span) ? "let go!" : charge * span > rockAt ? "too much!" : "hold...") : mode === "jet" ? "whee!" : jet ? "one more go" : "hold to fill up");
}

function launch(sound) {
  mode = "jet";
  jet = { at: since(r), far: charge * span };
  sound.synth({ type: "sine", tone: "f5", slide: "f6", duration: 0.3, volume: 0.3 });
  sound.synth({ type: "noise-white", tone: 1600, duration: 0.25, attack: 0.01, decay: 0.5, volume: 0.1 });
}

function act($) {
  const { event: e, sound } = $;
  if (press(r, e) && mode === "sit") {
    mode = "fill";
    charge = 0;
  } else if (up(e) && mode === "fill" && !r.result) launch(sound);
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  if (mode === "fill") {
    // Every half beat a step up the scale: the rock is where it gets high.
    charge = min(1, charge + r.dt * 2 / full());
    if (crossed(r, floor(r.beat * 2) / 2)) sound.synth({ type: "harp", tone: scale[min(8, floor(charge * 9))], duration: 0.2, volume: 0.3 });
    if (charge >= 1 || r.beat >= r.beats - flight) launch(sound);
  } else if (mode === "jet" && r.beat >= jet.at + flight) {
    if (good(jet.far)) {
      sound.synth({ type: "harp", tone: "f6", duration: 0.4, volume: 0.5 });
      return end(r, true, sound);
    }
    sound.synth({ type: "sine", tone: "d4", slide: "a3", duration: 0.16, volume: 0.32 });
    if (jet.far > rockAt) return end(r, false, sound);
    mode = "flop";
    jet.land = r.beat;
    jet.back = 1.1 + jet.far / span; // Beats on the sand and swimming back.
  } else if (mode === "flop" && r.beat >= jet.land + jet.back) {
    mode = "sit";
    jet = null;
  }
  if (r.beat >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Squirt", desc: "One button. Hold to fill up, let go to jet to the rock.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
