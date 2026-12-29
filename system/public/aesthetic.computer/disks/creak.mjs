// Creak, 26.12.28
// One button, two lengths of press. Wisp tiptoes down the hall to the
// cookie jar: a tap is one step, a hold let go is a hop over a board.
// Two of the boards creak. The first creak stirs the cat; the second wakes it.

import { after, again, crossed, end, leave, press, round, since, tick, up } from "../lib/onebut.mjs?v=2cdf1df45d96";
import { amber, frame, glass, gold, pink, plum, rose, oval, shower, stage, white } from "../lib/onebut-art.mjs?v=557ecc282c6f";
import { candle, cat, cobweb, mascot, pane, room } from "../lib/onebut-spooky.mjs?v=d99d14dd13fd";

const { abs, floor, min, round: whole, sin, PI } = Math;
const boards = 7; // Steps from the door to the jar.
const long = 0.4; // Beats of hold that make a press a long step.
// Where the creaky boards may be: every one of these catches a walk of all taps, and of all long steps.
const halls = [[2, 4], [2, 6], [4, 6]];
let r, creaky, at, shown, held, creaks, stirred, plays = 0;

function start($) {
  r = round($, 12, { set: "spooky", call: "creak", hud: ["tan", "peru"] });
  creaky = r.level < 2 ? halls[(r.level + plays++) % halls.length] : [2, 4, 6];
  at = shown = creaks = 0; // The board Wisp is on, where it is drawn, and the creaks so far.
  held = null; // The beat the press began on.
  stirred = -9;
  console.log(`🥁 creaky boards: ${creaky.join(" ")}`); // The layout, for anything that plays along.
}

function boot($) {
  start($);
}

function cookie(p, x, y) {
  oval(p, plum, x, y, 4, 4);
  oval(p, [232, 176, 110], x, y, 3, 3);
  p(plum, x - 2, y - 1);
  p(plum, x + 1, y - 2);
  p(plum, x, y + 1);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose";
  const w = lost ? 1 : won ? 0 : b - stirred < 1.5 ? 0.5 : 0; // The cat: 0 asleep, 0.5 stirring, 1 looking.
  const ready = held !== null && !r.result && b - held >= long, going = abs(shown - at) > 0.05;
  const X = (d) => cx + whole(d * min(1.2, W / 86)); // The hall spreads out on a wide screen.
  room(st, b);
  pane(p, X(24), f - 50, b);
  cobweb(p, W - 1, 0, -1, 12);
  // A portrait of a pumpkin, a little crooked.
  const px = X(-38);
  p(plum, px, f - 42, 12, 13);
  p(gold, px + 1, f - 41, 10, 11);
  p([92, 66, 146], px + 2, f - 40, 8, 9);
  oval(p, amber, px + 6, f - 35, 3, 3);
  p(plum, px + 5, f - 36);
  p(plum, px + 7, f - 36);
  // The runner down the hall.
  p(plum, 0, f + 3, W, 7);
  p(rose, 0, f + 4, W, 5);
  // The boards, on the floor line where the words do not cover them: a pale
  // mark for a quiet one, a plank sprung up at one end for one that creaks.
  const door = X(-36), span = X(34) - 24 - door;
  for (let i = 1; i <= boards; i++) {
    const bx = door + whole((i / boards) * span);
    if (!creaky.includes(i)) p([214, 170, 190], bx - 2, f + 1, 4, 1);
    else {
      const sprung = b - stirred < 0.5 && at === i ? floor(b * 8) % 2 : 0; // It creaks.
      p(plum, bx - 5, f - 1, 11, 4);
      p(amber, bx - 4, f, 9, 2);
      p(plum, bx + 2, f - 4 - sprung, 4, 4);
      p(gold, bx + 3, f - 3 - sprung, 2, 3);
      p(plum, bx - 2, f, 1, 2);
    }
  }
  // The shelf, the cat on it and a candle beside it.
  const sx = X(-8), sy = f - 27;
  if (w === 1) p([255, 226, 120, 60], 0, sy + 3, W, f - sy - 3); // Its look fills the hall.
  p(plum, sx - 16, sy, 38, 3);
  p([190, 140, 160], sx - 15, sy, 36, 1);
  p(plum, sx - 12, sy + 3, 2, 4);
  p(plum, sx + 16, sy + 3, 2, 4);
  candle(p, sx + 19, sy, b);
  cat(p, sx, sy, { eye: w, ear: w === 0.5 ? floor(b * 8) % 2 : 0, tail: w ? 0 : whole(sin(b * PI * 0.5)) });
  if (w === 0.5) {
    p(gold, sx - 17, sy - 20, 2, 5);
    p(gold, sx - 17, sy - 14, 2, 2);
  } else if (!w) for (let i = 0; i < 2; i++) { // It breathes out a little z.
    const t = (b * 0.5 + i / 2) % 1, zx = sx - 16 - whole(t * 6), zy = sy - 16 - whole(t * 10);
    p([255, 255, 255, 255 * (1 - t)], zx, zy, 3, 1);
    p([255, 255, 255, 255 * (1 - t)], zx + 1, zy + 1);
    p([255, 255, 255, 255 * (1 - t)], zx, zy + 2, 3, 1);
  }
  // The little table and the jar.
  const tx = X(34);
  p(plum, tx - 8, f - 14, 16, 3);
  p([190, 140, 160], tx - 7, f - 14, 14, 1);
  p(plum, tx - 6, f - 11, 2, 11);
  p(plum, tx + 4, f - 11, 2, 11);
  oval(p, plum, tx, f - 21, 7, 7);
  oval(p, glass, tx, f - 21, 6, 6);
  for (const [dx, dy] of [[-2, -2], [2, 0], [-2, 2]]) {
    oval(p, [232, 176, 110], tx + dx, f - 20 + dy, 2, 2);
    p(plum, tx + dx - 1, f - 21 + dy);
  }
  p(white, tx - 4, f - 25, 1, 3);
  if (!won) {
    p(plum, tx - 5, f - 30, 10, 3);
    p(rose, tx - 4, f - 29, 8, 1);
    p(plum, tx - 1, f - 32, 2, 2);
  }
  const x = door + whole((shown / boards) * span), step = going ? whole(abs(sin(b * PI * 2)) * 2) : 0;
  mascot(p, x, f + 2, {
    look: won ? "joy" : lost || w ? "wow" : "open", // Crouched for a press, up on its toes once the press is a long one.
    lift: 3 + step + (ready ? 3 : 0) + (won ? whole(abs(sin(after(r) * PI)) * 4) : 0), wave: b * 2, arms: won || ready ? 1 : 0,
    squash: held !== null && !ready && !r.result ? 1 : 0,
  });
  if (won) cookie(p, x + 11, f - 25 - whole(abs(sin(after(r) * PI)) * 4));
  if (going && step) p([255, 255, 255, 120], x - 8, f + 2, 2, 1); // Dust off the boards.
  shower(st, x, f - 16, after(r), won);
  frame(st, r, w === 1 ? "shh..." : ready ? "let go: hop!" : w ? "careful..." : b < 0 ? "hop the creaky boards" : "tap: step  hold: hop");
}

function act({ event: e, sound }) {
  if (press(r, e)) return void (held = since(r));
  if (!up(e) || held === null || r.result) return;
  const far = since(r) - held >= long; // A long press is a long step.
  held = null;
  at = min(boards, at + (far ? 2 : 1));
  sound.synth({ type: "harp", tone: far ? "f4" : "d4", duration: 0.14, volume: 0.34 });
  if (at >= boards) {
    sound.synth({ type: "harp", tone: "a5", duration: 0.3, volume: 0.4 });
    return end(r, true, sound);
  }
  if (!creaky.includes(at)) return;
  stirred = since(r);
  sound.synth({ type: "sawtooth", tone: 150, slide: 230, duration: 0.28, vibrato: 0.6, attack: 0.02, decay: 0.5, volume: 0.2 }); // The board.
  if (++creaks > 1) {
    sound.synth({ type: "triangle", tone: 880, slide: 520, duration: 0.3, vibrato: 0.6, volume: 0.34 });
    return end(r, false, sound); // Seen.
  }
  sound.synth({ type: "triangle", tone: "a5", slide: "d6", duration: 0.16, vibrato: 0.4, volume: 0.3, at: Date.now() + 180 }); // A mew: it stirs.
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  shown += (at - shown) * min(1, r.dt * 14);
  if (r.result) return;
  // A soft tick as a press turns long, so the two lengths can be felt.
  if (held !== null && crossed(r, held + long)) sound.synth({ type: "sine", tone: "a5", duration: 0.05, volume: 0.2 });
  if (r.beat >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Creak", desc: "One button. Tap a step, hold a long one, and tiptoe over the creaky boards to the cookie jar.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
