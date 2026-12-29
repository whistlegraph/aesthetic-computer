// onebut-tale, 26.12.29
// A run of one-button games that tells a story, the way a whistlegraph
// does: one short verse, a line to a game, and a last line that turns the
// picture. Each game sings its line as it opens and leaves its part of the
// picture behind; how a game went is how its part is drawn from then on.
//
// The verse here is Aesel's:
//   I'm a little donkey / with a mountain on my back /
//   I carry it all morning / I carry it past noon /
//   the sun goes down behind me / it was my shadow all along.
//
// There are two ways to see it. In one picture (`tale`), every part stays
// where its game left it: the day's three suns stand in one sky. In scenes
// (`tale scenes`), each game has the sky of its own hour and only what
// Aesel still carries.

import { cue } from "./onebut.mjs?v=091055598d0a";
import { candy, cloud, cream, frost, glint, gold, hash, heart, hills, hollow, land, oval, pink, plum, sky, stage, stars, white } from "./onebut-art.mjs?v=45db1fe3c5e0";
import { set, type } from "./onebut-type.mjs?v=27888a5863ed";
import { glow } from "./games.mjs?v=986ae73c3678";
import { SIZE, BASELINE, ALPHABET, PALETTE, FRAMES } from "./aesel-guide-sprite.mjs?v=4d1d53915fce";

const { abs, ceil, floor, max, min, round, sin, PI } = Math;

// 📜 The verse: a game to a line, each syllable with its note. A syllable
// that opens a word carries the space before it. A syllable is sung every
// half beat from beat 0. The last line is the tally's.
export const chapters = ["rise", "heap", "trot", "brace", "sunset"];
export const verse = [
  [["I'm", "d5"], [" a", "e5"], [" lit", "f#5"], ["tle", "f#5"], [" don", "a5"], ["key", "f#5"]],
  [["with", "e5"], [" a", "e5"], [" moun", "a5"], ["tain", "b5"], [" on", "a5"], [" my", "f#5"], [" back", "e5"]],
  [["I", "d5"], [" car", "f#5"], ["ry", "f#5"], [" it", "e5"], [" all", "a5"], [" mor", "b5"], ["ning", "a5"]],
  [["I", "d5"], [" car", "f#5"], ["ry", "f#5"], [" it", "e5"], [" past", "b5"], [" noon", "d6"]],
  [["the", "a5"], [" sun", "b5"], [" goes", "a5"], [" down", "f#5"], [" be", "e5"], ["hind", "d5"], [" me", "d5"]],
  [["it", "d5"], [" was", "e5"], [" my", "f#5"], [" sha", "a5"], ["dow", "f#5"], [" all", "e5"], [" a", "e5"], ["long", "d5"]],
];
// The beat a line is over on: a game's own play starts after it.
export const sung = (i) => verse[i].length / 2;

// 🎶 From `sim`: the line's notes, a syllable every half beat.
export function sing(r, sound, i) {
  verse[i].forEach(([, tone], n) => cue(r, sound, n / 2, { type: "harp", tone, duration: 0.34, volume: 0.42 }));
}

// 🧵 What the run has told so far: for each game before `chapter`, whether
// it was won. A game played alone, or a line the run has no word on, is
// told as won. `whole` is which way the picture is kept.
export function told({ system, colon }, chapter) {
  const run = system?.merry?.judged ? system.merry : null, out = run?.outcomes || [];
  const from = chapter ? out.findLastIndex(({ piece }) => String(piece).startsWith(chapters[0])) : out.length;
  const lap = from < 0 ? [] : out.slice(from), was = {};
  chapters.slice(0, chapter).forEach((name) => (was[name] = lap.find(({ piece }) => String(piece).startsWith(name))?.won ?? true));
  return { ...was, whole: !colon?.includes("scenes") };
}

// 🌅 The hours of the day, a sky to a line: before dawn, early, morning,
// noon, dusk, and the last light.
const skies = [
  [[62, 54, 132], [255, 176, 170]], [[112, 160, 236], [255, 214, 196]], [[136, 190, 255], [255, 236, 208]],
  [[86, 176, 255], [204, 238, 255]], [[84, 62, 152], [255, 150, 108]], [[48, 40, 108], [226, 108, 122]],
];
const grounds = [
  [[150, 190, 170], [92, 130, 140]], [[186, 232, 160], [84, 166, 128]], [[196, 240, 160], [70, 168, 124]],
  [[214, 240, 150], [96, 176, 112]], [[214, 170, 150], [150, 100, 120]], [[170, 130, 170], [104, 76, 128]],
];
const far = [[104, 96, 170], [140, 200, 170], [126, 218, 140], [150, 214, 130], [170, 110, 150], [110, 84, 150]];
// Where the day's suns stand, all under the verse: morning low on the left,
// noon over Aesel, and the last sitting on the ground at the right. `high`
// is where the last one comes down from.
export const suns = (st) => ({ morning: [15, st.floor - 30], noon: [st.cx + 14, max(15, st.floor - 48)], dusk: [st.W - 15, st.floor - 8], high: max(15, st.floor - 48) });

function disc(p, [x, y], color = gold, rays = 0, beat = 0) {
  for (let i = 0; i < rays; i++) {
    const a = (i / rays) * 2 * PI + beat * 0.2, out = 11 + (floor(beat) % 2);
    p([255, 240, 170], x + Math.cos(a) * out, y + Math.sin(a) * out, 2, 2);
  }
  oval(p, plum, x, y, 8, 8);
  oval(p, color, x, y, 7, 7);
  p(white, x - 4, y - 4, 2, 2);
}

// The sky, the suns the story has had so far, the hills and the ground.
// `chapter` is the line being played (5 for the tally), `was` what `told`
// said, and `sun` moves this chapter's own sun: { at: [x, y], color }.
export function backdrop(st, chapter, was, b, { sun, shift = 0 } = {}) {
  const { r: p, W, floor: f } = st, place = suns(st), pale = [255, 232, 176];
  sky(st, ...skies[chapter]);
  if (chapter === 0 || chapter >= 4) stars(st, b, chapter === 4 ? 5 : 10);
  // ☀️ In one picture the suns of the lines before stay in the sky, pale. A game lost dims its sun.
  if (was.whole || chapter === 2) if (chapter > 2 || (chapter === 2 && !sun)) disc(p, place.morning, was.trot === false ? frost : pale);
  if (chapter === 2 && sun) disc(p, sun.at, sun.color || gold, 8, b);
  if (chapter === 3) disc(p, sun?.at || place.noon, gold, 8, b);
  else if (chapter > 3 && was.whole) {
    disc(p, place.noon, was.brace === false ? frost : pale);
    if (was.brace === false) cloud(p, place.noon[0] + 2, place.noon[1] + 4, 0.8);
  }
  if (!was.whole && chapter === 1) for (let i = 0; i < 2; i++) cloud(p, ((hash(i + 3) * (W + 40) + b * 0.8) % (W + 40)) - 20, 12 + i * 9, 0.8);
  hills(st, far[chapter], (was.whole ? 0 : chapter * 9) + shift * 0.3);
  // 🌇 The last sun is this side of the hills, and goes down behind the ground.
  if (chapter === 4) disc(p, sun?.at || place.dusk, sun?.color || [255, 150, 90], 0, b);
  if (chapter === 5 && was.sunset !== false) disc(p, place.dusk, [255, 132, 84]);
  land(st, ...grounds[chapter], shift, chapter > 0 && chapter < 4);
}

// 🐾 Hoofprints behind Aesel, out to the left edge: a full trail for a
// morning walked well, a few for one that was not.
export function prints(st, x, count, shift = 0) {
  const { r: p, floor: f } = st;
  for (let i = 0; i < count; i++) {
    const px = x - 6 - i * 9 - shift;
    if (px < 1) break;
    p(plum, round(px), f + 3 + (i % 2) * 2, 2, 1);
    p(plum, round(px) + 3, f + 3 + (i % 2) * 2, 1, 1);
  }
}

// 🫏 Aesel, the pixel donkey (lib/aesel-guide-sprite.mjs), a unit to a
// pixel, its hooves on `y` and its middle at `x`. It faces right.
const hues = PALETTE.map((hex) => [0, 2, 4].map((i) => parseInt(hex.slice(i, i + 2), 16)));
export function aesel(p, x, y, name = "idle") {
  const ox = round(x) - SIZE / 2, oy = round(y) - BASELINE - 1;
  FRAMES[name].forEach((row, j) => {
    for (let i = 0, n; i < SIZE; i += n) { // A run of one colour is one box.
      for (n = 1; i + n < SIZE && row[i + n] === row[i]; n++);
      if (row[i] !== ".") p(hues[ALPHABET.indexOf(row[i]) - 1], ox + i, oy + j, n, 1);
    }
  });
}
// The frame Aesel stands in: its eyes are shut for good if the first line was lost.
export const stance = (was, b) => (was.rise === false || floor(b * 2) % 9 === 8 ? "blink" : "idle");

// ⛰️ The mountain on Aesel's back, its foot on `y` with its middle at `x`:
// `high` units tall, leaning `lean` units at the top, with snow on one tall
// enough. `flat` (0 to 1) lays it down on the ground behind as a shadow.
const ROCK = [150, 122, 214], SHADE = [112, 89, 204];
export const heights = { won: 20, lost: 9 };
export function mountain(st, x, y, high, { lean = 0, flat = 0 } = {}) {
  const { r: p, floor: f } = st, tall = round(high * (1 - flat)), wide = 9;
  for (let j = 0; j < tall; j++) {
    const k = (j + 1) / tall, half = max(1, round(wide * k)), cx = round(x + lean * (1 - k));
    p(plum, cx - half - 1, y - tall + j, half * 2 + 2, 1);
    p(j < 4 && high > 14 ? white : j % 5 === 4 ? SHADE : ROCK, cx - half, y - tall + j, half * 2, 1);
  }
  if (flat <= 0) return;
  // The same shape, lying on the ground and pointing away from the sun.
  const long = round(max(26, high * 2.4) * flat);
  for (let i = 0; i < long; i++) {
    const k = 1 - i / long, half = max(1, round(5 * k));
    p([30, 20, 62], x + 6 - i, f + 6 - half, 1, half * 2);
  }
}
// Where the mountain rides: the middle of Aesel's back, for Aesel at `x`.
export const back = (st, x) => [x - 5, st.floor - 14];

// 🖼️ Everything the story has left so far, for Aesel standing at `x`:
// the trail, the mountain and Aesel. `chapter` is the line being played,
// which draws its own part itself.
export function picture(st, chapter, was, b, x, { name, lean = 0, high, flat = 0, shift = 0 } = {}) {
  if (chapter > 2 && (was.whole || chapter === 5)) prints(st, x, was.trot === false ? 2 : 7, shift);
  aesel(st.r, x, st.floor, name || stance(was, b));
  const tall = high ?? (chapter > 1 ? (was.heap === false ? heights.lost : heights.won) : 0);
  if (tall > 0) mountain(st, ...back(st, x), tall, { lean, flat });
}

// 🎬 Over the scene: the flash of a result, a pip for each beat left, the
// line in the sky and what to do along the bottom. The line's syllables
// light as they are sung; after the result the whole line is gold for a
// win and pale for a loss. There is no other word for a result here: the
// picture says it.
export function frame(st, r, chapter, hint) {
  const { W, H, s, ink, screen, floor: f } = st, b = r.beat, pop = b - floor(b) < 0.25;
  glow(st);
  const left = max(0, ceil(r.beats - max(0, b)));
  if (!r.result) for (let i = 0; i < left; i++) {
    const x = round(W / 2 - left * 2) + i * 4, last = i === left - 1;
    st.r(plum, x, H - 5 - (last && pop), 3, 3);
    st.r(left < 4 ? pink : cream, x + 1, H - 4 - (last && pop));
  }
  line(st, chapter, b, r.result);
  if (r.result || !hint) return;
  const box = (c, x, y, w, h) => ink(c).box(x, y, w, h), wide = screen.width - 6 * s;
  const fit = set(String(hint), wide, max(8, H - 12 - f) * s, s, s);
  type(box, fit, round(screen.width / 2), (H - 9) * s - fit.h, { edge: plum, plain: b < 0 ? gold : white, rim: max(1, s >> 1), lift: (w) => (pop && floor(b) % fit.words === w ? s : 0) });
}
// A line of the verse in the sky, under the corner label. `b` is the beat
// it is sung from 0 on. → the pixel row it ends on.
export function line(st, chapter, b, result) {
  const { s, ink, screen, floor: f } = st, box = (c, x, y, w, h) => ink(c).box(x, y, w, h);
  const top = max(22, round(screen.height * 0.1)), room = max((f - 50) * s - top, round(screen.height * 0.16));
  const said = verse[chapter].map(([syllable], n) => [syllable, n / 4]); // Seconds: a half beat is a quarter second.
  const fit = set(said, screen.width - 6 * s, room, 3 * s, s);
  type(box, fit, round(screen.width / 2), top, result
    ? { edge: plum, plain: result === "win" ? gold : frost, rim: s, t: undefined }
    : { t: b / 2, edge: plum, plain: cream, lit: gold, sung: pink, rim: s });
  return top + fit.h;
}

// 🏁 The tally is the turn (disks/tally.mjs hands over what it knows). The
// last line is sung, the mountain slides off Aesel's back and lies down
// behind it: a shadow. Then a heart for each line, and the count.
export function tally($, { r, row, first, step, landing, good, run }) {
  const st = stage($), { r: p, cx, W, H, s, ink, screen, floor: f } = st, b = r.beat;
  const was = { whole: true };
  row.forEach(({ piece, won }) => chapters.forEach((name) => String(piece).startsWith(name) && (was[name] = won)));
  const flat = min(1, max(0, (b - 2.5) / 3)), light = flat >= 1 && good;
  backdrop(st, 5, was, b);
  const x = cx + 6, hop = light ? round(abs(sin(b * PI)) * 4) : 0;
  prints(st, x, was.trot === false ? 2 : 7);
  mountain(st, ...back(st, x), was.heap === false ? heights.lost : heights.won, { flat });
  aesel(p, x, f - hop, light ? (floor(b * 2) % 2 ? "laugh" : "happy") : stance(was, b));
  glow(st);
  const under = line(st, 5, b, null);
  // A heart for each line, over Aesel's head and under the verse, as they ring in.
  const shown = row.filter((game, i) => b >= first + i * step), wins = shown.filter((game) => game.won).length;
  const dot = row.length * 12 * s <= screen.width - 6 * s ? 2 * s : s, hx = round(screen.width / 2) - round((row.length * 6 - 1) * dot / 2), hy = max((f - 44) * s, under + 3 * s);
  const box = (c, bx, by, w, h) => ink(c).box(bx, by, w, h);
  shown.forEach(({ won }, i) => {
    const fresh = b - first - i * step < 0.25, colors = won ? candy : hollow;
    heart.forEach((bits, j) => [...bits].forEach((bit, k) => colors[bit] && box(colors[bit], hx + (i * 6 + k) * dot, hy + j * dot - (fresh ? dot : 0), dot, dot)));
  });
  // The count: under the shadow, or beside it where the ground is shallow.
  const deep = H - f >= 26, mid = deep ? round(screen.width / 2) : round(screen.width * 0.78);
  const landed = !run || b >= landing, words = !run ? "press for the tale" : shown.length ? `${wins} won` : "";
  if (words) {
    const fit = set(words, (deep ? screen.width : screen.width * 0.4) - 6 * s, max(8, H - 12 - f) * s, 2 * s, s);
    type(box, fit, mid, (deep ? f + 14 : f + 3) * s, { edge: plum, plain: !landed ? white : good ? gold : frost, rim: s, lift: (w) => (landed && good && floor(b * 2) % 2 === w % 2 ? s : 0) });
  }
  if (light) for (let i = 0; i < 4; i++) glint(p, round(hash(i + floor(b)) * W), round(hash(i + 9 + floor(b)) * (f - 30)) + 6, 1, cream);
}
