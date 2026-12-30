// Catch, 26.12.28
// One button. Starfish drift down on the left or the right, one every two
// beats: press to hop Ink to the other side. Catch three of the four. Ink
// starts on the wrong side for the first, and more than two hops before a
// starfish lands leave Ink too giddy to hold it: mashing catches nothing.

import { after, again, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=945d0065b90a";
import { cream, frame, gold, hollow, oval, pink, shower, stage, stars } from "../lib/onebut-art.mjs?v=1a32be989e43";
import { backdrop, coral, jelly, kelp, mascot, rock, starfish } from "../lib/onebut-sea.mjs?v=aee447b723c8";

const { abs, floor, max, min, round: whole, sin, PI } = Math;
const lane = 17; // Units from the middle to each side.
const grace = 0.35; // Beats a starfish takes from Ink's reach to the sand.
const hues = [gold, pink, [255, 168, 140], [170, 236, 160]];
// Two to each side in every order, so no one side catches three.
const orders = [[1, 1, -1, -1], [-1, 1, -1, 1], [1, -1, -1, 1], [-1, -1, 1, 1]];
const tones = ["a5", "c6", "f6"];
let r, side, hop, hops, drift, falls, need, caught, missed, last, plays = 0;

function start($) {
  r = round($, 11, { set: "sea", call: "catch", hud: ["coral", "yellow"] });
  hop = last = -9;
  hops = 0; // Since the last starfish landed.
  drift = max(2, 3 - r.level * 0.25); // Beats each one is on its way down.
  falls = orders[(r.level + plays++) % orders.length].map((to, i) => ({ to, at: 3 + i * 2, got: null })).filter((s) => s.at < r.beats);
  side = -(falls[0]?.to || 1); // Away from the first one: standing still catches too few.
  need = max(1, falls.length - 1); // Three of the four, in a full play.
  caught = missed = 0;
  console.log(`🥁 starfish: ${falls.map((s) => (s.to < 0 ? "left" : "right")).join(" ")}`); // The layout, for anything that plays along.
}

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose", t = after(r);
  backdrop(st, b, { top: [58, 80, 176], bottom: [156, 116, 216], far: [92, 100, 200], light: 16, floorTop: [232, 222, 244], floorBody: [182, 166, 222], fizz: 4 });
  stars(st, b, 12);
  jelly(p, cx - 40 + whole(sin(b * 0.4) * 3), f - 36 - whole(sin(b * PI / 2) * 2), b);
  jelly(p, cx + 42, f - 50 + whole(sin(b * PI / 2 + 1) * 2), b + 1, [150, 226, 236]);
  kelp(p, 3, f, 20, b, { stem: [70, 120, 190], blade: [110, 170, 220] });
  kelp(p, W - 4, f, 26, b + 1, { stem: [70, 120, 190], blade: [110, 170, 220] });
  coral(p, W - 14, f + 1, [255, 150, 190]);
  rock(p, 13, f + 1, 6, 4, [130, 124, 200], [176, 170, 232]);
  // A soft light down the side the next one is on.
  const next = falls.find((s) => s.got === null);
  if (next && !r.result && b > next.at - drift) {
    p([255, 255, 255, 20], cx + next.to * lane - 8, 0, 16, f);
    oval(p, [255, 255, 255, 70], cx + next.to * lane, f + 1, 8, 2);
  }
  const k = min(1, (b - hop) / 0.25), to = cx + side * lane;
  const x = to - side * 2 * lane * (1 - k), y = f - whole(sin(k * PI) * 5) - (won ? whole(abs(sin(t * PI)) * 4) : 0);
  for (const s of falls) {
    const sx = cx + s.to * lane, shade = hues[falls.indexOf(s)];
    if (s.got === false) starfish(p, sx, f - 2, hollow.h, hollow.h);
    else if (s.got) b - s.done < 0.7 && starfish(p, x, y - 26, shade);
    else if (b > s.at - drift) {
      const d = (b - s.at + drift) / drift;
      const sy = b < s.at ? -6 + (f - 20) * d : f - 26 + 24 * min(1, (b - s.at) / grace);
      starfish(p, sx + whole(sin(b * PI) * 2 * (1 - min(1, d))), sy + (floor(b * 2) % 2), shade);
    }
  }
  mascot(p, x, y, { look: won || b - last < 0.7 && caught ? "joy" : lost || hops > 2 ? "dizzy" : missed && b - last < 0.7 ? "wow" : "open", arms: 1, wave: b * 2, squash: k < 1 ? -1 : 0 });
  // The count, down the right edge: a hollow for each one still to catch.
  for (let i = 0; i < need; i++) starfish(p, W - 7, 8 + i * 11, i < caught ? hues[i] : [86, 96, 180], i < caught ? cream : [86, 96, 180]);
  shower(st, x, y - 22, t, won);
  frame(st, r, b < 0 ? "catch the starfish" : "press to switch sides");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  side = -side;
  hop = since(r);
  hops++;
  sound.synth({ type: "sine", tone: side > 0 ? "c6" : "g5", duration: 0.08, volume: 0.24 });
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  for (const s of falls) {
    // A note a beat ahead of each one, low for the left and high for the right.
    cue(r, sound, s.at - 1, { type: "sine", tone: s.to > 0 ? "c6" : "f5", duration: 0.1, volume: 0.24 });
    if (s.got !== null || r.beat < s.at) continue;
    if (s.to === side && hops <= 2) {
      hops = 0;
      s.got = true;
      s.done = last = r.beat;
      sound.synth({ type: "harp", tone: tones[min(2, caught)], duration: 0.3, volume: 0.45 });
      if (++caught >= need) return end(r, true, sound);
    } else if (r.beat >= s.at + grace) {
      hops = 0;
      s.got = false;
      last = r.beat;
      sound.synth({ type: "sine", tone: "d4", slide: "a3", duration: 0.14, volume: 0.3 });
      if (++missed > falls.length - need) return end(r, false, sound);
    }
  }
  if (r.beat >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Catch", desc: "One button. Hop from side to side and catch three starfish.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
