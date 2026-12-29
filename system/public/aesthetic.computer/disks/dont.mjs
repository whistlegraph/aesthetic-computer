// Dont, 26.12.28
// One button, and this time it is left alone: the bun is asleep. A press
// wakes it. Wait the night out to win.

import { after, again, end, leave, press, round, tick } from "../lib/onebut.mjs?v=e4227191ea16";
import { bun, candy, cream, dusk, frame, glint, gold, heart, hills, land, moon, pixel, plum, rose, shower, sky, stage, stars } from "../lib/onebut-art.mjs?v=0c3806a49cd8";

const { floor, min, round: whole, sin, cos, PI } = Math;
let r, nights;

function start($) {
  nights = min(8, 6 + ($.system?.merry?.cycleCount || 0));
  r = round($, nights, { call: "dont", hud: ["red", "silver"] });
}

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose";
  sky(st, [34, 30, 92], [126, 96, 190]);
  stars(st, b);
  moon(p, W - 16, 15);
  hills(st, [74, 70, 150], 4);
  land(st, [112, 126, 200], [70, 76, 156], 0, false);
  const breath = lost ? 0 : whole(0.5 + 0.5 * sin(b * PI * 0.5));
  bun(p, cx, f + 1, { look: lost ? "wow" : won ? "joy" : "sleep", squash: lost ? -1 : 2 + breath, ears: lost ? 0 : 3 });
  // The quilt over its feet.
  if (!lost) {
    p(plum, cx - 15, f - 5, 30, 7);
    for (let i = 0; i < 7; i++) p(i % 2 ? rose : dusk, cx - 14 + i * 4, f - 4, 4, 5);
    p(cream, cx - 14, f - 4, 28, 1);
  }
  if (!r.result) for (let i = 0; i < 3; i++) {
    const t = (b * 0.5 + i / 3) % 1;
    p([255, 255, 255, 255 * (1 - t)], cx + 12 + t * 10 + i * 2, f - 20 - t * 16, 2 + i, 1);
    p([255, 255, 255, 255 * (1 - t)], cx + 12 + t * 10 + i * 2, f - 18 - t * 16 + i, 2 + i, 1);
  }
  // A firefly that would love to be pressed.
  const fx = cx + cos(b * 0.9) * 24, fy = f - 30 + sin(b * 1.7) * 8;
  glint(p, fx, fy, floor(b * 2) % 2, gold);
  if (won) pixel(p, heart, candy, cx - 2, f - 30 - whole(after(r) * 3));
  if (lost) shower(st, cx, f - 14, after(r), false);
  frame(st, r, "shh... do not press");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  sound.synth({ type: "triangle", tone: 520, slide: 880, duration: 0.18, vibrato: 0.5, volume: 0.3 });
  end(r, false, sound);
}

function sim($) {
  tick(r);
  if (again(r)) return start($);
  if (!r.result && r.beat >= r.beats) end(r, true, $.sound);
}

function meta() {
  return { title: "Dont", desc: "One button. The bun is asleep: do not press it.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
