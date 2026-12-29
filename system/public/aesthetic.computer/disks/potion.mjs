// Potion, 26.12.28
// One button. Things for the pot slide by on a line, one every two beats.
// The sign shows the one the potion wants: press to drop it in as it passes
// over. It comes round twice. A wrong one spoils the pot.

import { after, again, crossed, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=6b958c1bf03e";
import { amber, bark, cream, frame, gold, ice, leaf, moss, oval, pink, pixel, plum, rose, shower, stage, white } from "../lib/onebut-art.mjs?v=0c3806a49cd8";
import { candle, cobweb, mascot, rind, room, slime, squash } from "../lib/onebut-spooky.mjs?v=715422e6f5c0";

const { abs, floor, max, min, random, round: whole, sin, PI } = Math;
const speed = 13; // Units of line a beat.
const inks = { "#": plum, a: squash, o: rind, m: moss, l: leaf, r: rose, w: white, c: cream, i: ice, k: bark };
const things = [
  ["....m....", "..##m##..", ".#aoaoa#.", "#awoaoao#", "#aaoaoao#", "#aaoaoao#", "#aaoaoao#", ".#aoaoa#.", "..#####.."], // A pumpkin.
  ["...###...", ".##rrr##.", "#rrwrrrr#", "#rrrrrwr#", "#wrrrrrr#", ".###c###.", "..#ccc#..", "..#ccc#..", "...###..."], // A toadstool.
  [".....###.", "...##ll#.", "..#lllm#.", ".#llmll#.", ".#lmlll#.", "#lmlll#..", "#mlll#...", ".#m##....", "#m#......"], // A leaf.
  ["...###...", "...#k#...", "...#i#...", "..#iii#..", ".#iwiii#.", "#iwiiiii#", "#iiiiiii#", "#iiiiiii#", ".#######."], // A bottle of rain.
  [".........", ".#.....#.", "#c#...#c#", "#cc###cc#", "#ccccccc#", "#cc###cc#", "#c#...#c#", ".#.....#.", "........."], // A bone.
];
let r, line, want, took, fell, snip;

function start($) {
  r = round($, 10, { set: "spooky", call: "potion", hud: ["lime", "violet"] });
  want = floor(random() * things.length);
  const first = floor(random() * 2); // The wanted one leads the line or is second in it, and comes again two on: the sign has to be read.
  line = [0, 1, 2, 3].map((i) => (i === first || i === first + 2 ? want : (want + 1 + floor(random() * (things.length - 1))) % things.length));
  took = -1;
  fell = snip = -9;
  console.log(`🥁 wanted at: ${first} ${first + 2}`); // The layout, for anything that plays along.
}

const over = (i) => 2 + i * 2; // The beat on which thing `i` is over the pot.
const reach = () => max(0.45, 0.6 - r.level * 0.03); // How far off that beat a press still takes it.

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose", t = after(r);
  const X = (d) => cx + whole(d * min(1.2, W / 86));
  room(st, b, { wall: [92, 118, 160], stripe: [100, 126, 168], panel: [72, 92, 140], light: [150, 142, 190], dark: [112, 104, 160] });
  cobweb(p, W - 1, 0, -1, 12);
  // The sign: the one thing the potion wants, drawn large.
  const sx = min(X(27), W - 25), sy = f - 29;
  p(plum, sx + 10, sy - 4, 2, 4);
  p(plum, sx - 1, sy - 1, 24, 24);
  p([255, 240, 206], sx, sy, 22, 22);
  p([240, 214, 170], sx, sy + 20, 22, 2);
  pixel((c, x, y) => p(c, sx + 2 + x * 2, sy + 2 + y * 2, 2, 2), things[want], inks, 0, 0);
  // A shelf of jars and a candle on the other wall.
  const jx = X(-38);
  p(plum, jx, f - 26, 20, 3);
  p([190, 140, 160], jx + 1, f - 26, 18, 1);
  for (const [dx, c] of [[2, pink], [8, slime]]) {
    p(plum, jx + dx, f - 33, 5, 7);
    p(c, jx + dx + 1, f - 30, 3, 4);
    p(white, jx + dx + 1, f - 32, 3, 1);
  }
  candle(p, jx + 16, f - 26, b, 4);
  // The line, with a notch over the pot.
  const top = f - 48;
  p(plum, 0, top, W, 2);
  p([190, 140, 160], 0, top, W, 1);
  p([255, 255, 255, b - snip < 0.3 ? 60 : 22], cx - 8, top + 2, 16, 27);
  p(gold, cx - 9, top - 1, 2, 4);
  p(gold, cx + 7, top - 1, 2, 4);
  // The pot on its fire.
  const brew = won ? pink : lost ? [150, 140, 170] : slime, flick = floor(b * 4) % 2;
  for (let i = 0; i < 5; i++) {
    const tall = 3 + ((i + flick) % 2) * 2;
    p(amber, cx - 9 + i * 4, f + 1 - tall, 3, tall);
    p(gold, cx - 8 + i * 4, f + 2 - tall, 1, tall - 1);
  }
  oval(p, brew, cx, f - 21, 10, 2 + (floor(b) % 2));
  if (!r.result || won) for (let i = 0; i < 3; i++) { // Bubbles, one to a beat.
    const up = (b * 0.5 + i / 3) % 1;
    oval(p, brew, cx - 6 + i * 6, f - 23 - whole(up * 9), 2 - (up > 0.6 ? 1 : 0), 2 - (up > 0.6 ? 1 : 0));
  }
  oval(p, plum, cx, f - 11, 14, 10);
  oval(p, [78, 66, 128], cx, f - 11, 13, 9);
  oval(p, [104, 90, 158], cx - 2, f - 12, 10, 7);
  p(white, cx - 9, f - 15, 2, 3);
  p(plum, cx - 14, f - 21, 28, 4);
  p([126, 112, 180], cx - 13, f - 20, 26, 1);
  p(plum, cx - 11, f - 2, 3, 3);
  p(plum, cx + 8, f - 2, 3, 3);
  if (lost) for (let i = 0; i < 3; i++) oval(p, [96, 86, 120, 200], cx - 6 + i * 6, f - 28 - whole(t * 5) - (i % 2) * 4, 5, 4); // Soot.
  // The things on the line. The one taken falls into the pot.
  let near = -1;
  line.forEach((kind, i) => {
    const mine = i === took, x = whole(cx + ((mine ? fell : b) - over(i)) * speed), drop = mine ? (b - fell) * 30 : 0;
    if (!r.result && abs(b - over(i)) <= reach()) near = kind;
    if (x < -8 || x > W + 8 || drop > 15) return;
    if (!mine) p(plum, x, top + 2, 1, 3);
    pixel(p, things[kind], inks, x - 4, top + 5 + whole(drop));
  });
  mascot(p, X(-22), f + 2, {
    look: won ? "joy" : lost ? "dizzy" : near === want ? "wow" : "open",
    lift: 3 + (won ? whole(abs(sin(t * PI)) * 4) : whole(0.5 + 0.5 * sin(b * PI))), wave: b, arms: won || near === want ? 1 : 0,
  });
  shower(st, cx, f - 24, t, won);
  frame(st, r, b - snip < 1 ? "wait for it..." : "drop the one on the sign");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  const b = since(r), i = line.findIndex((_, k) => abs(b - over(k)) <= reach());
  sound.synth({ type: "square", tone: "d5", duration: 0.03, volume: 0.16 });
  if (i < 0) return void (snip = b); // Nothing was over the pot.
  took = i;
  fell = b;
  if (line[i] === want) sound.synth({ type: "sine", tone: "a4", slide: "a5", duration: 0.2, volume: 0.34 });
  else sound.synth({ type: "noise-white", tone: 500, slide: 120, duration: 0.3, volume: 0.2 });
  end(r, line[i] === want, sound);
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  // Each thing rings as it comes over the pot, and the wanted one rings high.
  line.forEach((kind, i) => cue(r, sound, over(i), { type: "harp", tone: kind === want ? "a5" : "d5", duration: 0.24, volume: kind === want ? 0.4 : 0.24 }));
  if (crossed(r, over(line.lastIndexOf(want)) + reach()) || r.beat >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Potion", desc: "One button. Drop the thing on the sign into the pot.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
