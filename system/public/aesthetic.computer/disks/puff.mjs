// Puff, 26.12.28
// One button. Every press is a puff of air: fill the balloon before the
// beats run out and it carries the bun off.

import { after, again, end, leave, press, round, tick } from "../lib/onebut.mjs?v=b6f5cb604416";
import { bun, clouds, frame, hills, land, leaf, moss, oval, pink, plum, rose, shower, sky, stage, sun, white } from "../lib/onebut-art.mjs?v=45db1fe3c5e0";

const { min, round: whole, sin, PI } = Math;
const scale = ["c5", "d5", "e5", "g5", "a5", "c6", "d6", "e6", "g6", "a6", "c7", "d7"];
let r, puffs, need, last;

function start($) {
  r = round($, 10, { call: "puff", hud: ["pink", "white"] });
  puffs = 0;
  need = min(12, 7 + r.level);
  last = -9;
}

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose", t = after(r);
  sky(st, [104, 168, 255], [204, 240, 255]);
  sun(p, W - 14, 14, b);
  clouds(st, b);
  hills(st, leaf, 20);
  land(st, [196, 240, 160], moss);
  const lift = won ? whole(t * t * 5) : 0, x = cx - 4, y = f - lift;
  const size = lost ? 3 : 4 + whole((puffs / need) * 9) + (b - last < 0.2 ? 1 : 0);
  const bx = x + 9 + (lost ? 6 : 0), by = y - 24 - size + (lost ? 20 : whole(sin(b * PI) * 1));
  // The string, from the knot to the paw.
  if (!lost) for (let i = by + size + 2; i < y - 8; i++) p(plum, bx - (i % 4 < 2 ? 1 : 0), i);
  oval(p, plum, bx, by, size + 1, size + 2);
  oval(p, rose, bx, by, size, size + 1);
  oval(p, pink, bx - 1, by - 1, size - 1, size);
  p(white, bx - whole(size * 0.5), by - whole(size * 0.6), 2, whole(size * 0.4) + 1);
  p(plum, bx - 1, by + size + 1, 3, 2);
  bun(p, x, y, {
    look: won ? "joy" : lost ? "dizzy" : b - last < 0.25 ? "sleep" : "open",
    squash: b - last < 0.15 ? 1 : 0, puffed: b - last < 0.35,
  });
  shower(st, bx, by, t, won);
  frame(st, r, b < 0 ? "puff it up" : "press press press");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e) || r.beat < 0) return;
  last = r.beat;
  sound.synth({ type: "harp", tone: scale[min(11, puffs)], duration: 0.22, volume: 0.38 });
  sound.synth({ type: "noise-white", tone: 1800, duration: 0.07, attack: 0.01, decay: 0.4, volume: 0.07 });
  if (++puffs >= need) end(r, true, sound);
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result || r.beat < r.beats) return;
  sound.synth({ type: "noise-white", tone: 2600, slide: 500, duration: 0.4, volume: 0.14 });
  end(r, false, sound);
}

function meta() {
  return { title: "Puff", desc: "One button. Press and press to fill the balloon.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
