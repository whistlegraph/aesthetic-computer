// Squirt, 26.12.28
// One button, in and out like rowing. A wave rolls by every two beats:
// hold to fill Ink with water and let go as the wave passes, to jet along
// on it. Three good jets reach the rock. Off the wave, the jet is a dribble.

import { after, again, crossed, cue, end, leave, press, round, since, tick, up } from "../lib/onebut.mjs?v=3771d85a933b";
import { frame, glint, gold, pink, plum, rose, shower, stage, white } from "../lib/onebut-art.mjs?v=45db1fe3c5e0";
import { backdrop, bubble, coral, fish, kelp, lilac, mascot, pale, rock, stone, teal, wreck } from "../lib/onebut-sea.mjs?v=ef36a72925cb";

const { abs, floor, max, min, round: whole, sin, PI } = Math;
const rockAt = 50; // The rock, in units from Ink's seat.
const jets = 3; // Good jets from the seat to the rock.
const flight = 0.8; // Beats a jet lasts.
const fill = 0.6; // Beats of hold that fill Ink up.
const roll = 24; // Units a wave rolls in a beat.
const scale = ["f4", "a4", "c5", "f5"];
let r, waves, rode, done, held, jet, dribble;

function start($) {
  r = round($, 12, { set: "sea", call: "squirt", hud: ["deepskyblue", "white"] });
  waves = [2, 4, 6, 8, 10].filter((at) => at + flight < r.beats); // The beats a wave passes Ink on.
  rode = []; // The waves Ink has jetted on.
  done = 0; // Good jets so far.
  held = null; // The beat the fill began on.
  jet = dribble = -9; // The beats of the last jet and the last dribble.
}

// How far off the wave a let-go may be, in beats.
const slack = () => max(0.3, 0.45 - r.level * 0.03);
const full = (b) => held !== null && b - held >= fill;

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
  // Ink, a third of the way on for each jet, in an arc while one lasts.
  const k = min(1, (b - jet) / flight), went = done - 1 + k, far = (jet > 0 ? went : done) / jets;
  const flying = jet > 0 && k < 1, home = done >= jets && !flying;
  let x = x0 + far * rockAt, y = y0 + (home ? top - 2 - y0 : 0) - (flying ? sin(k * PI) * 12 : 0);
  if (done >= jets && flying) y += (top - 2 - y0) * k;
  // The waves: a curl of bubbles that rolls up to Ink on the beat and on past.
  if (!r.result) for (const at of waves) {
    const wx = x0 + (done / jets) * rockAt - (at - b) * roll;
    if (wx < -6 || wx > W + 6 || rode.includes(at)) continue;
    p([255, 255, 255, 70], wx - 2, f - 46, 4, 46);
    p([255, 255, 255, 150], wx - 1, f - 46, 1, 46);
    for (let j = 0; j < 9; j++) bubble(p, wx + 2 - whole(sin(j * 0.7 + b * PI) * 4), f - 4 - j * 5, 2 - (j % 3 ? 0 : 1));
    for (const d of [-3, 0, 3]) p(white, wx + d - 1, f - 48 - (d ? 0 : 2), 3, 2); // Its crest.
  }
  for (let i = 1; i < jets; i++) glint(p, x0 + (i / jets) * rockAt, f - 1, done >= i ? 1 : 0, done >= i ? gold : white); // Where each jet comes down.
  let look = "open", squash = 0, puff = 0;
  const wave = waves.find((at) => !rode.includes(at) && at + slack() >= b), near = wave !== undefined && abs(wave - b) <= slack();
  if (held !== null && !r.result) {
    puff = min(1, (b - held) / fill) * 3;
    x += full(b) ? floor(b * 12) % 2 : 0;
    if (full(b)) look = "wow";
  } else if (flying) {
    for (let i = 1; i < 4; i++) bubble(p, x - i * 5, y - 8 + ((i * 3 + floor(b * 8)) % 5), 1 + (i % 2));
    look = "wow";
    squash = -1;
  } else if (b - dribble < 0.6) {
    bubble(p, x - 7, y - 6 - whole((b - dribble) * 8), 1); // All it had.
    look = "dizzy";
  }
  if (won) {
    look = "joy";
    y -= whole(abs(sin(t * PI)) * 4);
  } else if (lost) {
    look = "dizzy";
    squash = 2;
  }
  if (!won) glint(p, tx, top - 12 + whole(sin(b * PI) * 1.5), 1, gold);
  mascot(p, x, y, { look, squash, puff, wave: b });
  shower(st, tx, top - 26, t, won);
  frame(st, r, flying ? "whee!" : held !== null ? (!full(b) ? "fill up..." : near ? "let go!" : "wait for the wave") : b - dribble < 0.8 ? "on the wave!" : done ? "again!" : "hold, let go on the wave");
}

function act($) {
  const { event: e, sound } = $;
  if (press(r, e)) return void (held = since(r));
  if (!up(e) || held === null || r.result) return;
  const b = since(r), ready = full(b), wave = waves.find((at) => !rode.includes(at) && abs(at - b) <= slack());
  held = null;
  if (!ready || wave === undefined) return weak(sound);
  rode.push(wave);
  done++;
  jet = b;
  sound.synth({ type: "sine", tone: "f5", slide: "f6", duration: 0.3, volume: 0.3 });
  sound.synth({ type: "noise-white", tone: 1600, duration: 0.25, attack: 0.01, decay: 0.5, volume: 0.1 });
}

// A let-go off the wave, or with too little in: a dribble that goes nowhere.
function weak(sound) {
  dribble = since(r);
  sound.synth({ type: "sine", tone: "d4", slide: "a3", duration: 0.16, volume: 0.3 });
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  const b = r.beat;
  for (const at of waves) {
    // Breathe in a beat before each wave, and out as it passes.
    cue(r, sound, at - 1, { type: "sine", tone: "c5", duration: 0.08, volume: 0.2 });
    cue(r, sound, at, { type: "sine", tone: "f5", duration: 0.12, volume: 0.24 });
  }
  if (held !== null) {
    // A step up the scale every quarter beat until Ink is full.
    const step = floor((b - held) * 4);
    if (step < 3 && crossed(r, held + (step + 1) / 4)) sound.synth({ type: "harp", tone: scale[step + 1], duration: 0.2, volume: 0.26 });
    if (b - held > 3) { // Held too long, it all leaks out.
      held = null;
      weak(sound);
    }
  }
  if (done >= jets) {
    if (b < jet + flight) return;
    sound.synth({ type: "harp", tone: "f6", duration: 0.4, volume: 0.5 });
    return end(r, true, sound);
  }
  // Not enough waves left to get there.
  const left = waves.filter((at) => !rode.includes(at) && at + slack() >= b).length;
  if (left < jets - done || b >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Squirt", desc: "One button. Fill up, then let go as each wave passes to jet to the rock.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
