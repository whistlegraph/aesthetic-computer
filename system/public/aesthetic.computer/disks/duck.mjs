// Duck, 26.12.28
// One button. A bat carries a lantern over the yard, twice. Hold to duck
// Wisp behind the headstone while the light goes by, then let go: candy
// falls after each pass, and a ghost that stays hidden catches none. Every
// candy is needed, so Wisp has to come up between the passes.

import { after, again, cue, end, leave, press, round, tick, up } from "../lib/onebut.mjs?v=b6f5cb604416";
import { candy, frame, glint, gold, oval, pixel, shower, stage } from "../lib/onebut-art.mjs?v=45db1fe3c5e0";
import { backdrop, bat, lantern, mascot, pumpkin, tombstone, tree } from "../lib/onebut-spooky.mjs?v=4cb025db2997";

const { abs, floor, min, round: whole, sin, PI } = Math;
const pass = 26; // Units the bat flies in a beat.
const bonbon = ["#..###..#", "#y#hwh#y#", "#yhhhhhy#", "#y#hhh#y#", "#..###..#"];
const grass = [112, 190, 164], soil = [58, 106, 124];
let r, sweeps, have, ducked, low, caught;

function start($) {
  r = round($, 11, { set: "spooky", call: "duck", hud: ["orange", "yellow"] });
  sweeps = r.beats < 10 ? [3] : [4, 8]; // The beats the light is on Wisp.
  have = sweeps.map(() => false); // The candy caught after each pass.
  ducked = false;
  low = 0;
  caught = -9;
}

// Half the beats the light stays on Wisp.
const wide = () => min(0.35, 0.25 + r.level * 0.02);

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st;
  const won = r.result === "win", lost = r.result === "lose", t = after(r);
  const b = caught > 0 ? caught : r.beat;
  const X = (d) => cx + whole(d * min(1.2, W / 86)), hx = cx + 2;
  backdrop(st, r.beat, { hx: X(-25) });
  tree(p, X(37), f + 1);
  tombstone(p, X(24), f + 1, { w: 5, h: 11, carved: false });
  tombstone(p, X(-9), f + 1, { w: 4, h: 9, carved: false });
  // Wisp is behind the big stone: up over it, or down with only a curl showing.
  const hop = won ? whole(abs(sin(t * PI)) * 4) : 0, wy = f - 13 + whole(low * 13) - hop;
  const near = sweeps.some((at) => abs(b - at) < 1.2);
  mascot(p, hx, wy, {
    look: won ? "joy" : caught > 0 ? "wow" : lost ? "dizzy" : low > 0.5 ? "sleep" : near ? "wow" : "open",
    wave: b, arms: won || (near && low < 0.5) ? 1 : 0, halo: low < 0.3, cast: false,
  });
  p(soil, hx - 13, f, 26, 8);
  p(grass, hx - 13, f, 26, 2);
  tombstone(p, hx, f + 1, { w: 10, h: 20 });
  pumpkin(p, X(-33), f + 5, { size: 6, lit: true });
  pumpkin(p, X(-21), f + 6, { size: 4, carved: false });
  pumpkin(p, X(31), f + 6, { size: 5 });
  // The candy: one falls after each pass and waits over the stone.
  sweeps.forEach((at, i) => {
    const fall = min(1, (b - at - 0.3) / 0.5), y = f - 60 + whole(fall * 18);
    if (have[i]) pixel(p, bonbon, candy, hx + 11 + i * 3, wy - 22 + i * 7);
    else if (fall >= 0 && !(b > sweeps[i + 1] - 0.6)) {
      pixel(p, bonbon, candy, hx - 4, y + whole(sin(b * PI)));
      glint(p, hx + 7, y, floor(b * 2) % 2, gold);
    }
  });
  // The bat, its lantern and the light under it.
  sweeps.forEach((at, i) => {
    if (abs(b - at) > 3) return;
    const bx = whole(hx + (b - at) * pass * (i % 2 ? -1 : 1)), by = f - 47 + whole(sin(b * PI) * 1.5), top = by + 14;
    for (let y = top; y < f + 5; y++) {
      const w = 2 + whole(((y - top) / (f + 5 - top)) * 9);
      p([255, 236, 150, 84], bx - w, y, w * 2, 1);
    }
    oval(p, [255, 240, 170, 110], bx, f + 4, 12, 2);
    bat(p, bx, by, floor(b * 4) % 2, [132, 104, 204]);
    lantern(p, bx, by + 2, 1);
  });
  shower(st, hx, f - 30, t, won);
  const coming = sweeps.some((at) => b > at - 2 && b < at + wide());
  frame(st, r, low > 0.5 ? (coming ? "stay down..." : "let go: candy!") : coming ? "hold to duck!" : b < sweeps[0] ? "hold to duck the light" : "catch the candy");
}

function act({ event: e }) {
  if (press(r, e)) ducked = true;
  else if (up(e)) ducked = false;
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  low += ((ducked && !r.result ? 1 : 0) - low) * min(1, r.dt * 16);
  if (r.result) return;
  const b = r.beat, last = sweeps.at(-1);
  const catches = (i) => {
    sound.synth({ type: "harp", tone: i ? "a6" : "f6", duration: 0.3, volume: 0.4 });
    have[i] = true;
  };
  for (const at of sweeps) {
    // Two ticks as the bat comes over, and a low hum as it passes.
    cue(r, sound, at - 2, { type: "sine", tone: "a5", duration: 0.08, volume: 0.24 });
    cue(r, sound, at - 1, { type: "sine", tone: "a5", duration: 0.08, volume: 0.24 });
    cue(r, sound, at, { type: "triangle", tone: "d4", duration: 0.4, attack: 0.1, decay: 0.5, vibrato: 0.3, volume: 0.3 });
    if (!ducked && abs(b - at) < wide()) { // Lit up.
      caught = b;
      sound.synth({ type: "triangle", tone: 620, slide: 300, duration: 0.3, vibrato: 0.5, volume: 0.3 });
      return end(r, false, sound);
    }
  }
  // Up between two passes, Wisp catches the candy there. Up after the last, it wins.
  sweeps.forEach((at, i) => !ducked && !have[i] && b > at + 0.6 && b < sweeps[i + 1] - 0.6 && catches(i));
  if (!ducked && b > last + 0.6) {
    catches(sweeps.length - 1);
    return end(r, have.every(Boolean), sound); // One long hide through both passes misses the first candy.
  }
  if (b >= r.beats) end(r, false, sound); // Still hiding: the last candy is on the ground.
}

function meta() {
  return { title: "Duck", desc: "One button. Duck the lantern light, then pop up for candy.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
