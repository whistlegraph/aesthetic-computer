// Aim, 26.12.28
// One button, and a lead. A cannon swings from side to side by itself and a
// balloon drifts across the far end of the yard. Press to fire where the
// cannon points: the ball takes a beat to get there, so fire a little ahead
// of the balloon. Three balls.

import { after, again, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=e4227191ea16";
import { frame, stage } from "../lib/onebut-art.mjs?v=0c3806a49cd8";
import { arrived, dusk, failed, open, orb, prism, ready, shape, shot, tiles } from "../lib/taprax.mjs?v=206989f3d835";

const { abs, cos, max, min, sin, PI } = Math;
const reach = 7; // Metres from the cannon to where the balloon drifts.
const flight = 1; // Beats a ball takes to get there.
const swing = 0.8; // How far the cannon turns to each side, in radians.
const near = 0.17; // How far off the balloon, in radians, a ball still bursts it.
let r, balls, shots, burst, made;

function start($) {
  r = round($, 10, { set: "taprax", call: "aim" });
  open();
  balls = 3;
  shots = []; // Each ball in the air: the beat it left and the way it went.
  burst = null; // Where the balloon was hit.
}

// The cannon turns from one side to the other in four beats; the balloon
// crosses slowly the other way round, so they meet twice.
const turn = (b) => -swing * cos((max(0, b) * PI) / 4);
const drift = (b) => -0.5 + 0.14 * max(0, b);
const spot = (a, far, y = 0) => [sin(a) * far, y, cos(a) * far];

function build() {
  made = {
    base: shape((b) => { prism(b, [0, 0.2, 0], 0.7, 0.4, 10, 0x6f6d78, { top: 0x8e8c99 }); prism(b, [0, 0.55, 0], 0.4, 0.3, 10, 0x4a3f6b); }),
    barrel: shape(({ box }) => { box(0, 0.75, 0.55, 0.36, 0.36, 1.5, 0x3e63dd, 0x2f4ba8, 0x8da4ef); box(0, 0.75, 1.32, 0.46, 0.46, 0.14, 0xffc53d); }),
    ball: shape((b) => orb(b, [0, 0, 0], 0.22, 0x2b2548, { other: 0x8e8c99, shade: 0.1, bands: 4, sides: 8 })),
    balloon: shape((b) => { orb(b, [0, 0, 0], 0.85, 0xe5484d, { tall: 1.2 }); b.box(0, -1.6, 0, 0.03, 1.2, 0.03, 0xfff7c2); }),
    bit: [0xe5484d, 0xffc53d, 0xfff7c2].map((color) => shape(({ box }) => box(0, 0, 0, 0.16, 0.16, 0.16, color))),
    mark: shape(({ box }) => box(0, 0.006, 0, 0.14, 0.004, 0.5, 0xfff7c2)),
    ground: shape((b) => tiles(b, 8, 1.6, 0x24503f, 0x2c5f4a)),
    sky: shape((b) => dusk(b, 0x2a6e6a, 0x07141c)),
  };
}

function boot($) {
  start($);
}

function paint($) {
  $.wipe(8, 20, 24);
  if (ready() && !made) build();
  const b = r.beat, won = r.result === "win", lost = r.result === "lose", t = after(r);
  const a = turn(r.result ? r.at : b), bal = drift(won ? burst.at : b), high = 2.4 + sin(b * PI / 2) * 0.15;
  // The camera stands behind the cannon and leans with it; a ball in the air pulls its eye and its focus out after it.
  const live = shots.at(-1), k = live && !r.result ? min(1, (b - live.at) / flight) : 0;
  const lean = a * 0.35, look = live && k < 1 && !r.result ? spot(live.way, 2 + k * (reach - 2), 0.6 + k * 1.2) : spot(lean, 3.4, 0.9);
  const want = won
    ? { eye: spot(burst.way * 0.7, 3.4, 2.2), at: spot(burst.way, reach, high), mm: 50, stop: 1.4, blur: 5, rate: 3 }
    : { eye: [-sin(lean) * 6, 4.2, -cos(lean) * 6], at: look, mm: 28, stop: 2, blur: 6, focus: 6 + (live && k < 1 ? 2 + k * (reach - 2) : 1.2), roll: lost ? 0.07 : a * 0.04, rate: 5 };
  const st = made && shot($, want, (p) => {
    p.draw(made.sky);
    p.draw(made.ground);
    for (let i = 3; i <= 9; i++) p.draw(made.mark, ...spot(a, i * 0.6)), p.draw(made.mark, ...spot(a, i * 0.6 + 0.3), a); // Where it points, dotted along the ground.
    p.draw(made.base);
    p.draw(made.barrel, 0, 0, 0, a, live && b - live.at < 0.2 ? -0.12 : 0);
    if (!won) p.draw(made.balloon, ...spot(bal, reach, high), b * 0.3);
    for (const s of shots) {
      const far = (b - s.at) / flight;
      if (far < 1.6 && !(won && s === shots.at(-1) && far >= 1)) p.draw(made.ball, ...spot(s.way, 1.3 + far * (reach - 1.3), 0.75 + far * (high - 0.75) + sin(min(1, far) * PI) * 0.8), b * 5);
    }
    if (won) for (let i = 0; i < 18; i++) { // The balloon, in bits.
      const [x, y, z] = spot(burst.way, reach, high), fly = min(1.5, t) * 2.2;
      p.draw(made.bit[i % 3], x + sin(i * 2.4) * fly, y + cos(i * 1.7) * fly - t * t * 0.5, z + sin(i * 4.1) * fly * 0.6, t * 6 + i);
    }
  }, { sky: [0.03, 0.08, 0.1] });
  frame(st || stage($), r, failed() ? "no 3d here" : b < 0 ? "pop the balloon" : !balls && !r.result ? "" : shots.length ? "lead it!" : "tap to fire");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e) || !balls) return;
  const b = since(r);
  if (shots.length && b - shots.at(-1).at < 0.35) return; // The cannon is still kicking.
  balls--;
  shots.push({ at: b, way: turn(b) });
  sound.synth({ type: "noise-white", tone: 400, duration: 0.14, attack: 0.002, decay: 0.7, volume: 0.2 });
  sound.synth({ type: "sine", tone: "g4", slide: "g5", duration: 0.4, volume: 0.2 });
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r) || arrived()) return start($);
  if (r.result) return;
  const b = r.beat;
  // A low note as the cannon turns back at each side.
  for (let n = 0; n < 4; n++) cue(r, sound, n * 4, { type: "triangle", tone: n % 2 ? "e3" : "a2", duration: 0.2, volume: 0.3 });
  for (const s of shots) {
    if (s.done || b < s.at + flight) continue;
    s.done = true;
    if (abs(s.way - drift(s.at + flight)) <= near) {
      burst = { at: s.at + flight, way: s.way };
      sound.synth({ type: "noise-white", tone: 2200, duration: 0.12, attack: 0.002, decay: 0.7, volume: 0.26 });
      sound.synth({ type: "harp", tone: "e6", duration: 0.4, volume: 0.45 });
      return end(r, true, sound);
    }
    sound.synth({ type: "sine", tone: "d4", slide: "a3", duration: 0.14, volume: 0.24 });
  }
  if ((!balls && shots.every((s) => s.done)) || b >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Aim", desc: "One button. Fire the swinging cannon a little ahead of the drifting balloon.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
