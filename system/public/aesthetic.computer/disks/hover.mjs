// Hover, 26.12.28
// One button. Every press is a puff under Bolt's saucer, and it sinks by
// itself: keep it in the beam until the beats run out.

import { after, again, crossed, end, leave, press, round, tick } from "../lib/onebut.mjs?v=e4227191ea16";
import { amber, frame, gold, ice, oval, pink, plum, rose, shower, stage, white } from "../lib/onebut-art.mjs?v=0c3806a49cd8";
import { backdrop, chip, glow, mascot, satellite, steel } from "../lib/onebut-space.mjs?v=cd44f5fdf780";

const { abs, floor, max, min, round: whole, sin, PI } = Math;
const lift = 14, pull = 24, sink = 7; // A puff up, the pull down and the fastest fall, in units a beat.
const scale = ["a4", "c5", "d5", "e5", "g5", "a5", "c6"];
let r, high, rise, out, last, half;

function start($) {
  r = round($, 9, { set: "space", call: "hover", hud: ["lime", "aqua"] });
  high = rise = out = 0; // Units above the middle of the beam, and units a beat.
  last = -9;
  half = max(13, 17 - r.level); // The beam is twice this tall.
}

function boot($) {
  start($);
}

// The saucer, its middle on `x, y`: Bolt in an open bowl with lamps round it.
function saucer(p, x, y, look, b, puff, alarm) {
  if (puff) {
    p(gold, x - 2, y + 14, 4, 3);
    p(amber, x - 1, y + 17, 2, 2);
    for (const d of [-1, 1]) oval(p, white, x + d * 7, y + 16, 2, 1);
  }
  mascot(p, x, y + 4, { look, bust: true, lamp: alarm ? rose : gold, blink: b - floor(b) < 0.25 });
  p(plum, x - 4, y + 11, 8, 4);
  p(steel, x - 3, y + 12, 6, 2);
  oval(p, plum, x, y + 7, 18, 5);
  oval(p, alarm ? pink : ice, x, y + 7, 17, 4);
  p(alarm ? [255, 190, 206] : [190, 232, 250], x - 13, y + 4, 26);
  for (let i = -2; i <= 2; i++) p((i + floor(b * 2)) % 2 ? gold : white, x + i * 7 - 1, y + 7, 2, 2);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose", alarm = out > 0 && !r.result;
  const mid = f - 32, lit = alarm ? pink : glow;
  backdrop(st, b, { world: [W - 22, max(11, mid - half - 34), 5] });
  satellite(p, ((b * 3 + 30) % (W + 30)) - 15, max(5, mid - half - 12), b);
  // The beam, and the two masts it runs between.
  p([...lit, alarm && floor(b * 4) % 2 ? 100 : 60], 9, mid - half, W - 18, half * 2);
  for (let x = 9 - (floor(b * 4) % 6); x < W - 9; x += 6) for (const y of [mid - half - 1, mid + half])
    p(lit, max(9, x), y, min(3, W - 9 - x));
  for (const x of [4, W - 9]) {
    p(plum, x + 1, mid - half, 3, f - mid + half);
    p(steel, x + 2, mid - half, 1, f - mid + half);
    for (const y of [mid - half - 3, mid + half - 2]) {
      chip(p, plum, x - 1, y, 7, 5);
      p(floor(b) % 2 ? lit : white, x + 1, y + 1, 3, 3);
    }
    p(plum, x - 1, f - 2, 7, 2);
  }
  const bob = r.result ? 0 : whole(sin(b * PI) * 1), x = cx + 1;
  const y = min(f - 15, mid - whole(high)) + bob - (won ? whole(abs(sin(after(r) * PI)) * 4) : 0);
  saucer(p, x, y, won ? "joy" : lost ? "dizzy" : alarm ? "wow" : b - last < 0.3 ? "joy" : "open", b, b - last < 0.25, alarm || lost);
  shower(st, x, y - 12, after(r), won);
  frame(st, r, alarm ? "back in the beam!" : b < 0 ? "stay in the beam" : "tap to hover");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  last = r.beat;
  rise = lift;
  // The puff sings how high the saucer is.
  sound.synth({ type: "square", tone: scale[max(0, min(6, whole(3 + high / 6)))], duration: 0.09, attack: 0.002, decay: 0.6, volume: 0.16 });
  sound.synth({ type: "noise-white", tone: 1600, duration: 0.07, attack: 0.01, decay: 0.4, volume: 0.07 });
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  const dt = min(0.2, r.beat - r.was);
  if (r.result) {
    if (r.result === "lose") high += (high > 0 ? 16 : -16) * dt; // Off it goes, up or down.
    return;
  }
  if (r.beat < 0) return;
  rise = max(-sink, rise - pull * dt);
  high = max(-half - 10, min(half + 12, high + rise * dt));
  // Out of the beam it beeps on the half beat, and a whole beat out is a loss.
  out = abs(high) > half ? out + dt : 0;
  if (out && (out === dt || crossed(r, floor(r.beat * 2) / 2))) sound.synth({ type: "square", tone: "e6", duration: 0.06, volume: 0.14 });
  if (out >= 1) {
    sound.synth({ type: "square", tone: "a3", slide: "e3", duration: 0.25, volume: 0.2 });
    return end(r, false, sound);
  }
  if (r.beat >= r.beats - 1) {
    sound.synth({ type: "harp", tone: "a6", duration: 0.3, volume: 0.4 });
    end(r, true, sound);
  }
}

function meta() {
  return { title: "Hover", desc: "One button. Puff the saucer up and keep it in the beam.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
