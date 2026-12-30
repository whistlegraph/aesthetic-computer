// Pearl, 26.12.28
// One button. Ink carries a pearl back and forth over a yawning clam: press
// to let it go and land it in the shell. A miss leaves one more pearl.

import { after, again, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=945d0065b90a";
import { frame, gold, glint, leaf, pink, plum, shower, stage, white } from "../lib/onebut-art.mjs?v=1a32be989e43";
import { backdrop, bowl, bubble, coral, coralRed, dome, fish, kelp, lilac, mascot, pearl, rock, school, starfish, teal } from "../lib/onebut-sea.mjs?v=aee447b723c8";

const { abs, cos, floor, max, min, round: whole, sin, PI } = Math;
const reach = 26; // How far Ink swims to each side of the middle.
const fall = 1; // Beats a pearl takes to reach the sand.
const spots = [-18, 0, 18]; // Where the clam may sit: Ink is over each on a beat.
let r, clam, pearls, drop, spilt, thud, plays = 0;

function start($) {
  r = round($, 12, { set: "sea", call: "pearl", hud: ["lightpink", "white"] });
  clam = spots[(1 + r.level + plays++) % 3]; // The middle first, then each side.
  pearls = 2;
  drop = null; // The pearl in the water: the beat it was let go and where.
  spilt = [];
  thud = -9;
  console.log(`🥁 clam at: ${clam}`); // The layout, for anything that plays along.
}

// Where Ink is at beat `b`, in units from the middle. It turns every four beats.
// Ink starts at the end far from the clam, so the first press is never a free one.
const sway = (b) => (clam < 0 ? reach : -reach) * cos(max(0, b) * PI / 4);

// How far from the middle of the clam a pearl may land.
const mouth = () => max(7, 11 - r.level * 0.5);

function boot($) {
  start($);
}

function shellfish(p, x, y, gape, look, full) {
  const top = y - 4 - gape, tint = [164, 134, 236], lip = [228, 214, 255];
  p(plum, x - 11, top, 22, gape + 2);
  p([116, 58, 112], x - 10, top, 20, gape + 1);
  p([226, 110, 150], x - 7, y - 5, 14, 1); // Its soft bed.
  for (const d of [-1, 1]) {
    const ex = d < 0 ? x - 7 : x + 5;
    if (look === "sleep" || gape < 3) p(lip, ex - 1, y - 6, 3);
    else if (look === "joy") {
      p(white, ex - 1, y - 6);
      p(white, ex, y - 7);
      p(white, ex + 1, y - 6);
    } else {
      p(white, ex - 1, y - 9, 3, 3);
      p(plum, ex, y - 9, 1, 2);
    }
  }
  if (full) pearl(p, x, y - 7);
  dome(p, plum, x, top + 1, 13, 8);
  dome(p, lilac, x, top, 12, 7);
  bowl(p, plum, x, y - 4, 13, 5);
  bowl(p, lilac, x, y - 4, 12, 4);
  for (const i of [-8, -4, 0, 4, 8]) {
    p(tint, x + i - 1, top - 5 + whole(abs(i) / 3), 1, 5 - whole(abs(i) / 3));
    p(tint, x + i - 1, y - 3, 1, 3 - whole(abs(i) / 4));
  }
  p(lip, x - 11, top - 1, 22, 1);
  p(lip, x - 11, y - 4, 22, 1);
  p(white, x - 8, top - 5, 2);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose", t = after(r);
  backdrop(st, b);
  school(st, b, f - 44);
  kelp(p, 4, f, 22, b);
  kelp(p, W - 5, f, 28, b + 1);
  kelp(p, W - 11, f, 16, b + 2, { stem: teal, blade: leaf });
  coral(p, 13, f + 1, coralRed);
  rock(p, W - 20, f + 1, 6, 4);
  starfish(p, 24, f + 5, pink);
  fish(p, ((b * 5 + 30) % (W + 30)) - 15, f - 12 + whole(sin(b * PI / 2) * 2), gold);
  // Ink over the clam. A row of small bubbles shows where the pearl would go.
  const high = min(46, f - 30), at = r.result ? r.at : b;
  const ix = cx + sway(drop && !r.result ? b : at), iy = f - high + whole(sin(b * PI) * 1.4) - (won ? whole(abs(sin(t * PI)) * 4) : 0);
  const holding = !drop && pearls > 0 && !r.result;
  if (holding && b >= 0) for (let y = iy + 8; y < f - 16; y += 4) bubble(p, ix, y + (floor(b * 4) % 4));
  const cxm = cx + clam, hit = won || (drop && abs(drop.x - clam) <= mouth() && b - drop.at > fall * 0.9);
  for (const x of spilt) pearl(p, cx + x, f + 1);
  shellfish(p, cxm, f + 2, won ? 5 : lost ? 2 : 5 + (floor(max(0, b)) % 2), won ? "joy" : lost ? "sleep" : "open", hit);
  if (drop && !hit) {
    const k = min(1, (b - drop.at) / fall);
    pearl(p, cx + drop.x, iy + 2 + (f - 2 - iy) * k * k);
  }
  mascot(p, ix, iy, { look: won ? "joy" : lost ? "dizzy" : b - thud < 1 ? "wow" : "open", wave: b * (r.result ? 1 : 2), squash: drop && b - drop.at < 0.3 ? -1 : 0 });
  if (holding) pearl(p, ix, iy + 2);
  if (pearls > 1 && !r.result) { // The spare, in a bubble of its own.
    const sx = W - 10, sy = 9 + whole(sin(b * PI / 2) * 1.5);
    bubble(p, sx, sy, 5);
    pearl(p, sx, sy);
  }
  if (won) glint(p, cxm + 5, f - 12, floor(b * 2) % 2, gold);
  shower(st, cxm, f - 10, t, won);
  frame(st, r, b < 0 ? "drop the pearl" : pearls < 2 && !drop ? "one more pearl" : "into the clam");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e) || drop || !pearls) return;
  const b = since(r);
  if (b < 0 || b > r.beats - fall) return;
  pearls--;
  drop = { at: b, x: sway(b) };
  sound.synth({ type: "sine", tone: "a5", slide: "d5", duration: 0.3, volume: 0.32 });
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  // A ping on each beat Ink is right over the clam, and a bloop as it turns.
  for (let at = 0; at < r.beats; at++) {
    if (abs(sway(at) - clam) < 1 && at) cue(r, sound, at, { type: "sine", tone: "c6", duration: 0.14, attack: 0.002, decay: 0.7, volume: 0.3 });
    else if (at % 4 === 0) cue(r, sound, at, { type: "sine", tone: "f4", slide: "a4", duration: 0.12, volume: 0.22 });
  }
  if (drop && r.beat >= drop.at + fall) {
    if (abs(drop.x - clam) <= mouth()) {
      sound.synth({ type: "harp", tone: "f6", duration: 0.4, volume: 0.5 });
      sound.synth({ type: "sine", tone: "c6", duration: 0.5, attack: 0.002, decay: 0.8, volume: 0.3 });
      return end(r, true, sound);
    }
    sound.synth({ type: "sine", tone: "d4", slide: "a3", duration: 0.14, volume: 0.3 });
    spilt.push(drop.x);
    thud = r.beat;
    drop = null;
    if (!pearls) return end(r, false, sound);
  }
  if (r.beat >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Pearl", desc: "One button. Drop the pearl into the clam.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
