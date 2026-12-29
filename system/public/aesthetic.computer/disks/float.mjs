// Float, 26.12.28
// One button. Ink drifts through the kelp forest: hold to float up over the
// coral, then let go to sink under the anchor.

import { after, again, crossed, cue, end, leave, press, round, tick, up } from "../lib/onebut.mjs?v=ff91a91c3fb8";
import { frame, frost, gold, pink, pixel, plum, shower, stage } from "../lib/onebut-art.mjs?v=45db1fe3c5e0";
import { backdrop, bubble, coralRed, kelp, mascot, pale, rock, school, starfish, stone } from "../lib/onebut-sea.mjs?v=ef36a72925cb";

const { abs, floor, max, min, round: whole, sin, PI } = Math;
const speed = 14; // Units of sea a beat.
const room = 30; // How high Ink may float over the sand.
const lift = 20, sink = 15; // Units a beat, up and down.
const tall = 20; // Ink, legs to crown.
const anchor = [
  "......#####......",
  ".....#sssss#.....",
  ".....#s###s#.....",
  ".....#s#.#s#.....",
  ".....#s###s#.....",
  ".###############.",
  ".#ppsssssssssss#.",
  ".######psss#####.",
  "......#psss#.....",
  "......#psss#.....",
  "##....#psss#...##",
  "#p#...#psss#..#s#",
  "#p##..#psss#.##s#",
  "#ps###sssss###ss#",
  ".#sssssssssssss#.",
  "..####sssss####..",
  "......#####......",
];
let r, high, vy, rising, gates;

function start($) {
  r = round($, 12, { set: "sea", call: "float", hud: ["aqua", "yellow"] });
  high = 8;
  vy = 0;
  rising = false;
  // Each gate comes by on its beat. The coral stands `top` high on the
  // sand; the anchor hangs down to `low` over it.
  gates = [{ at: 4, top: min(21, 17 + r.level), wide: 11 }, { at: 9, low: max(25, 29 - r.level), wide: 11 }];
}

function boot($) {
  start($);
}

// Three tube sponges in a clump, the tallest `top` high.
function sponge(p, x, y, top) {
  for (const [dx, h, color] of [[-5, top - 6, pink], [5, top - 9, [255, 168, 140]], [0, top, coralRed]]) {
    p(plum, x + dx - 3, y - h - 1, 7, h + 1);
    p(color, x + dx - 2, y - h, 5, h);
    p(frost, x + dx - 2, y - h, 5, 1);
    p(plum, x + dx - 1, y - h, 3, 1);
    p(frost, x + dx - 2, y - h + 2, 1, max(1, h - 4));
    for (let j = 4; j < h - 1; j += 4) p([226, 84, 128], x + dx + (j % 8 ? 0 : 1), y - h + j);
  }
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose", t = after(r);
  const at = r.result ? r.at : b, far = max(0, at) * speed, x = cx - 22;
  backdrop(st, b, { top: [120, 230, 206], bottom: [38, 138, 196], far: [70, 176, 196], shift: far, light: 26 });
  school(st, b, f - 50, [255, 255, 255, 110], -1);
  // The forest behind: tall kelp that slides by more slowly.
  for (let i = 0; i < 6; i++) {
    const kx = ((((i * 31 + 9 - far * 0.6) % 186) + 186) % 186) - 20;
    kelp(p, kx, f, 26 + (i % 3) * 9, b + i, { stem: [44, 160, 160], blade: [70, 190, 168], edge: false });
  }
  for (let i = 0; i < 3; i++) rock(p, ((((i * 67 + 40 - far) % 200) + 200) % 200) - 20, f + 1, 4 + i, 3);
  for (const g of gates) {
    const gx = whole(x + (g.at - at) * speed);
    if (gx < -14 || gx > W + 14) continue;
    if (g.top) sponge(p, gx, f + 1, g.top);
    else {
      const yb = f - g.low;
      for (let y = yb - 20; y > -4; y -= 4) { // The chain, up to the boat.
        p(plum, gx - 1, y, 3, 3);
        p(pale, gx, y + 1);
        p(plum, gx, y + 3);
      }
      pixel(p, anchor, { "#": plum, s: stone, p: pale }, gx - 8, yb - 16);
    }
  }
  const home = whole(x + (gates.at(-1).at + 2.2 - at) * speed);
  if (home < W + 8) starfish(p, home, f - 3 - (won ? whole(abs(sin(t * PI)) * 3) : 0), gold);
  const y = f - whole(high) - (won ? whole(abs(sin(t * PI)) * 4) : 0);
  if (rising && !r.result) for (let i = 0; i < 3; i++) bubble(p, x - 5 + i * 5, y + 2 + ((floor(b * 6) + i * 2) % 5), 1 + (i === 1));
  mascot(p, x, y, {
    look: won ? "joy" : lost ? "dizzy" : rising ? "wow" : "open", wave: b * (rising ? 4 : 1),
    squash: lost ? 2 : rising ? -1 : vy < -6 && high > 0 ? 1 : 0,
  });
  shower(st, x, y - 12, t, won);
  const next = gates.find((g) => g.at + 0.8 > b);
  frame(st, r, b < 0 ? "hold to float" : !next ? "almost there" : next.top ? "hold to float up" : "let go to sink");
}

function act($) {
  const { event: e, sound } = $;
  if (press(r, e)) {
    rising = true;
    sound.synth({ type: "sine", tone: "f5", slide: "c6", duration: 0.16, volume: 0.3 });
  } else if (up(e) && rising) {
    rising = false;
    if (!r.result) sound.synth({ type: "sine", tone: "c6", slide: "a5", duration: 0.12, volume: 0.18 });
  }
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  const dt = r.dt * 2; // In beats.
  vy += ((rising ? lift : -sink) - vy) * min(1, dt * 5);
  high = min(room, max(0, high + vy * dt));
  for (const g of gates) {
    // Two notes into each gate: they step up for the coral, down for the anchor.
    const [one, two] = g.top ? ["f5", "a5"] : ["a5", "f5"];
    cue(r, sound, g.at - 2, { type: "sine", tone: one, duration: 0.09, volume: 0.24 });
    cue(r, sound, g.at - 1, { type: "sine", tone: two, duration: 0.09, volume: 0.24 });
    if (crossed(r, g.at + 0.9)) sound.synth({ type: "harp", tone: g.top ? "a5" : "c6", duration: 0.25, volume: 0.36 });
    const hit = g.top ? high < g.top - 3 : high + tall > g.low + 3;
    if (abs(g.at - r.beat) * speed < g.wide && hit) {
      sound.synth({ type: "sine", tone: "d4", slide: "a3", duration: 0.2, volume: 0.34 });
      return end(r, false, sound);
    }
  }
  if (r.beat >= min(r.beats, gates.at(-1).at + 1.3)) { // Past them both, or out of beats unhurt.
    sound.synth({ type: "harp", tone: "f6", duration: 0.35, volume: 0.45 });
    end(r, true, sound);
  }
}

function meta() {
  return { title: "Float", desc: "One button. Hold to float up, let go to sink.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
