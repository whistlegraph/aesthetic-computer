// Creak, 26.12.28
// One button. Hold to tiptoe Wisp down the creaky hall to the cookie jar.
// The cat's ears twitch a beat before it looks: let go until it dozes off.

import { after, again, crossed, cue, end, leave, press, round, tick, up } from "../lib/onebut.mjs?v=9ea4a8644bab";
import { amber, frame, glass, gold, pink, plum, rose, oval, shower, stage, white } from "../lib/onebut-art.mjs?v=5e90ecefa56d";
import { candle, cat, cobweb, mascot, pane, room } from "../lib/onebut-spooky.mjs?v=88451ae09959";

const { abs, floor, min, round: whole, sin, PI } = Math;
const grace = 0.3; // Beats the cat takes to find its focus.
let r, looks, need, far, moving;

function start($) {
  r = round($, 12, { set: "spooky", call: "creak" });
  looks = r.level < 2 ? [3, 7] : [3, 6, 9]; // The beats its eyes open on, a beat long.
  need = min(5.5, 4 + r.level * 0.3); // Beats of tiptoe from the door to the jar.
  far = 0;
  moving = false;
}

// The cat at beat `b`: 0 asleep, 0.5 stirring, 1 looking.
function watch(b) {
  for (const at of looks) {
    if (b >= at && b < at + 1) return 1;
    if (b >= at - 1 && b < at) return 0.5;
  }
  return 0;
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
  const w = lost ? 1 : won ? 0 : watch(b), going = moving && !r.result;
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
  for (let x = cx % 8; x < W; x += 8) p(pink, x, f + 6, 4, 1);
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
  const x = X(-36) + far * (tx - 24 - X(-36)), step = going ? whole(abs(sin(b * PI * 2)) * 2) : 0;
  mascot(p, x, f + 2, {
    look: won ? "joy" : lost ? "wow" : w === 1 ? "sleep" : w ? "wow" : "open",
    lift: 3 + step + (won ? whole(abs(sin(after(r) * PI)) * 4) : 0), wave: b * 2, arms: won ? 1 : 0, squash: going ? 0 : w === 1 ? 1 : 0,
  });
  if (won) cookie(p, x + 11, f - 25 - whole(abs(sin(after(r) * PI)) * 4));
  if (going && step) p([255, 255, 255, 120], x - 8, f + 2, 2, 1); // Dust off the boards.
  shower(st, x, f - 16, after(r), won);
  frame(st, r, w === 0.5 ? "let go!" : w ? "shh..." : going ? "tiptoe..." : "hold to tiptoe");
}

function act({ event: e }) {
  if (press(r, e)) moving = true;
  else if (up(e)) moving = false;
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  const b = r.beat;
  for (const at of looks) {
    // A mew as it stirs, a chime as it looks, a low note as it dozes off.
    cue(r, sound, at - 1, { type: "triangle", tone: "a5", slide: "d6", duration: 0.16, vibrato: 0.4, volume: 0.34 });
    cue(r, sound, at - 0.5, { type: "triangle", tone: "a5", slide: "d6", duration: 0.12, vibrato: 0.4, volume: 0.24 });
    cue(r, sound, at, { type: "sine", tone: "d6", duration: 0.3, attack: 0.005, decay: 0.8, volume: 0.3 });
    cue(r, sound, at + 1, { type: "sine", tone: "f4", duration: 0.2, attack: 0.01, decay: 0.7, volume: 0.22 });
    if (moving && b >= at + grace && b < at + 0.9) { // Seen.
      sound.synth({ type: "triangle", tone: 880, slide: 520, duration: 0.3, vibrato: 0.6, volume: 0.34 });
      return end(r, false, sound);
    }
  }
  if (moving) {
    far += (r.dt * 2) / need;
    if (crossed(r, floor(b * 2) / 2)) sound.synth({ type: "harp", tone: floor(b * 2) % 2 ? "f4" : "d4", duration: 0.14, volume: 0.34 });
    if (far >= 1) {
      sound.synth({ type: "harp", tone: "a5", duration: 0.3, volume: 0.4 });
      return end(r, true, sound);
    }
  }
  if (b >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Creak", desc: "One button. Tiptoe to the cookie jar while the cat sleeps.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
