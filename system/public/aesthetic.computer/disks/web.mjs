// Web, 26.12.28
// One button. The spider comes down its thread by itself, faster and
// faster: hold to slow it, and bring it to the fly's shelf gently. Too fast
// and the thread twangs it back up, once; held all the way, it never arrives.

import { after, again, crossed, end, leave, press, round, tick, up } from "../lib/onebut.mjs?v=952222028181";
import { frame, gold, oval, pink, plum, rose, shower, stage, white } from "../lib/onebut-art.mjs?v=557ecc282c6f";
import { candle, cobweb, gable, mascot, pane, room, spider } from "../lib/onebut-spooky.mjs?v=811bbb4dafa2";

const { abs, floor, max, min, round: whole, sin, PI } = Math;
const low = 0.4, high = 0.75; // The box over the shelf, as shares of the way down: where to be slowing.
const mark = high; // The shelf.
const soft = 0.13; // The most speed, in shares of the way a beat, the shelf can be met at.
const brake = 0.32, crawl = 0.06; // What a hold takes off the speed a beat, and the least there is.
const scale = ["d6", "c6", "a5", "g5", "f5", "d5", "c5", "a4", "g4", "f4"];
let r, drop, speed, braking, twang;

function start($) {
  r = round($, 11, { set: "spooky", call: "web", hud: ["white", "silver"] });
  drop = speed = 0;
  braking = false;
  twang = -9; // The beat the thread snapped it back up.
}

const pull = () => min(0.15, 0.1 + r.level * 0.012); // The fall: speed gained a beat.
const slow = () => speed <= soft;

function boot($) {
  start($);
}

function fly(p, x, y, flap, glad) {
  for (const d of [-1, 1]) oval(p, [255, 255, 255, 170], x + d * 6, y - 4 - flap * 2, 4, 3 - flap);
  gable(p, plum, x, y - 4, 4, 7);
  gable(p, gold, x, y - 4, 3, 5);
  p(pink, x - 1, y - 12, 2, 2);
  oval(p, plum, x, y, 6, 5);
  oval(p, [92, 184, 200], x, y, 5, 4);
  oval(p, [150, 226, 226], x - 1, y - 1, 3, 2);
  for (const d of [-1, 1]) {
    p(white, x + d * 3 - 1, y - 2, 3, 3);
    p(plum, x + d * 3 - 1, y - (glad ? 2 : 1), glad ? 3 : 1, glad ? 1 : 2);
    p(plum, x + d * 3 - (d < 0 ? 1 : 0), y + 5, 1, 1);
  }
  p(plum, x - 1, y + 2, 2);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose", t = after(r);
  const X = (d) => cx + whole(d * min(1.2, W / 86));
  const ceil = max(6, f - 56), y0 = ceil + 10, y1 = f - 6, at = (d) => whole(y0 + d * (y1 - y0));
  room(st, b, { wall: [126, 96, 150], stripe: [136, 106, 160], panel: [102, 76, 132], ceil });
  pane(p, X(-37), f - 46, b);
  cobweb(p, W - 1, ceil + 3, -1, 16);
  for (let i = 0; ceil > 16 && i < 3; i++) { // Eyes up in the dark of the roof.
    const ex = X(-30 + i * 27), ey = ceil - 8 - (i % 2) * 6;
    if (floor(b / 2 + i * 1.3) % 4) p(gold, ex, ey, 2, 2), p(gold, ex + 4, ey, 2, 2);
  }
  p(plum, 0, ceil - 1, W, 5);
  p([168, 118, 138], 0, ceil, W, 3);
  p([200, 150, 164], 0, ceil, W, 1);
  // The shelf where the fly waits with a gift, and the box over it: where
  // the spider should be slowing.
  const tx = cx + 2, top = at(low) - 7, shelf = at(high) + 7, fx = X(20), snug = slow() && drop >= low && !lost;
  p([255, 244, 180, snug ? 130 : 50], tx - 10, top, fx - tx + 2, shelf - top);
  for (const y of [top, shelf - 1]) for (let x = tx - 10; x < fx - 9; x += 4) p(gold, x, y, 2, 1);
  p(plum, fx - 9, shelf, W, 3);
  p([200, 150, 164], fx - 8, shelf, W, 1);
  p(plum, fx - 6, shelf + 3, 2, 4);
  candle(p, fx + 19, shelf, b, 4);
  const gx = fx + 11;
  p(plum, gx - 4, shelf - 7, 9, 7);
  p(rose, gx - 3, shelf - 6, 7, 6);
  p(gold, gx, shelf - 6, 1, 6);
  p(gold, gx - 3, shelf - 4, 7, 1);
  p(gold, gx - 2, shelf - 9, 2, 2);
  p(gold, gx + 1, shelf - 9, 2, 2);
  const hop = won ? whole(abs(sin(t * PI)) * 3) : 0;
  fly(p, fx, shelf - 6 - hop, floor(b * 2) % 2, won || snug);
  // The spider on its thread. Met too fast twice, it slides the rest of the way.
  const d = lost ? min(1, drop + t * 0.6) : drop, sy = at(d);
  p([255, 255, 255, 200], tx, ceil + 3, 1, sy - ceil - 8);
  if (!slow() && !r.result) for (const dx of [-6, 6]) p([255, 255, 255, 150], tx + dx, sy - 16 + (floor(b * 8) % 2) * 2, 1, 5); // It is coming down fast.
  spider(p, tx, sy, { look: won ? "joy" : lost || b - twang < 1 ? "dizzy" : snug ? "wow" : "open", step: braking ? floor(b) : floor(b * 4) });
  mascot(p, X(-24), f + 2, {
    look: won ? "joy" : lost ? "dizzy" : snug ? "wow" : "open",
    lift: 3 + (won ? whole(abs(sin(t * PI)) * 4) : whole(0.5 + 0.5 * sin(b * PI))), wave: b, arms: won || snug ? 1 : 0,
  });
  shower(st, tx + 8, sy - 4, t, won);
  frame(st, r, b - twang < 1 ? "too fast!" : braking ? (slow() ? "gently..." : "slowing...") : drop >= low ? "hold to slow down!" : b < 0.5 ? "land softly" : "hold to slow the fall");
}

function act({ event: e }) {
  if (press(r, e)) braking = true;
  else if (up(e)) braking = false;
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result || r.beat < 0.5) return; // A breath, then it lets go of the roof.
  const beats = min(0.2, r.beat - r.was);
  speed = braking ? max(crawl, speed - brake * beats) : speed + pull() * beats;
  drop += speed * beats;
  // Every half beat a step down the scale, and a twinkle once it is slow enough to land.
  if (crossed(r, floor(r.beat * 2) / 2)) {
    sound.synth({ type: "harp", tone: scale[min(9, floor(drop * 10))], duration: 0.2, volume: braking ? 0.2 : 0.3 });
    if (slow() && drop >= low) sound.synth({ type: "sine", tone: "a6", duration: 0.08, attack: 0.002, decay: 0.6, volume: 0.2 });
  }
  if (drop >= mark) {
    if (slow()) {
      sound.synth({ type: "harp", tone: "d6", duration: 0.3, volume: 0.4 });
      return end(r, true, sound);
    }
    sound.synth({ type: "square", tone: 180, slide: 90, duration: 0.2, volume: 0.22 });
    if (twang > 0) return end(r, false, sound); // The thread only saves it once.
    twang = r.beat;
    drop = mark - 0.3;
    speed = 0;
    sound.synth({ type: "sawtooth", tone: 220, slide: 440, duration: 0.2, vibrato: 0.8, volume: 0.16 });
  }
  if (r.beat >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Web", desc: "One button. The spider falls: hold to slow it and land softly on the shelf.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
