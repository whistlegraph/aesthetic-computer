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
// Each game draws a scene of its own (a stable before dawn, a sky of
// falling stones, a road, a noon wind, a sun to stand in front of), and
// @jeffrey sings its line (the `tale` reel of lib/onebut-calls.mjs). What
// the scenes share is here: Aesel, the mountain, the line in the sky.

import { cue } from "./onebut.mjs?v=b6f5cb604416";
import { candy, cream, frost, glint, gold, hash, heart, hills, hollow, land, pink, plum, sky, stage, stars, white } from "./onebut-art.mjs?v=45db1fe3c5e0";
import { set, type } from "./onebut-type.mjs?v=27888a5863ed";
import { glow } from "./games.mjs?v=986ae73c3678";
import { SIZE, BASELINE, ALPHABET, PALETTE, FRAMES } from "./aesel-guide-sprite.mjs?v=4d1d53915fce";

const { abs, ceil, floor, max, min, round, sin, sqrt, PI } = Math;

// 📜 The verse: a game to a line, each syllable with its note. A syllable
// that opens a word carries the space before it. A syllable is sung every
// half beat from beat 0. The last line is the tally's.
export const chapters = ["rise", "heap", "trot", "brace", "sunset"];
export const verse = [
  [["I'm", "d5"], [" a", "e5"], [" lit", "f#5"], ["tle", "f#5"], [" don", "a5"], ["key", "f#5"]],
  [["with", "e5"], [" a", "e5"], [" moun", "a5"], ["tain", "b5"], [" on", "a5"], [" my", "f#5"], [" back", "e5"]],
  [["I", "d5"], [" car", "f#5"], ["ry", "f#5"], [" it", "e5"], [" all", "a5"], [" mor", "b5"], ["ning", "a5"]],
  [["I", "d5"], [" car", "f#5"], ["ry", "f#5"], [" it", "e5"], [" past", "a5"], [" noon", "a5"]],
  [["the", "a5"], [" sun", "b5"], [" goes", "a5"], [" down", "f#5"], [" be", "e5"], ["hind", "d5"], [" me", "d5"]],
  [["it", "d5"], [" was", "e5"], [" my", "f#5"], [" sha", "a5"], ["dow", "f#5"], [" all", "e5"], [" a", "e5"], ["long", "d5"]],
];
// The beat a line is over on: a game's own play starts after it.
export const sung = (i) => verse[i].length / 2;

// 🎶 From `sim`: the line's notes on a harp, a syllable every half beat,
// for a game that opened before its singer had loaded.
export function sing(r, sound, i) {
  if (r.voice || r.said) return;
  verse[i].forEach(([, tone], n) => cue(r, sound, n / 2, { type: "harp", tone, duration: 0.34, volume: 0.42 }));
}

// 🧵 What the run has told so far: for each game before `chapter`, whether
// it was won. A game played alone, or a line the run has no word on, is
// told as won.
export function told({ system, colon }, chapter) {
  const run = system?.merry?.judged ? system.merry : null, out = run?.outcomes || [];
  const from = chapter ? out.findLastIndex(({ piece }) => String(piece).startsWith(chapters[0])) : out.length;
  const lap = from < 0 ? [] : out.slice(from), was = {};
  chapters.slice(0, chapter).forEach((name) => (was[name] = lap.find(({ piece }) => String(piece).startsWith(name))?.won ?? true));
  return was;
}

// 🎥 A scene's stage: the ground sits low, so the picture has the screen.
// `k` is how big Aesel is drawn (twice over on a tall screen), and `head`
// is the row the line in the sky ends on. `road` is more ground under the
// floor, for a scene with something lying on it. `lap` is the lap of a
// looping run, for a scene to dress itself by.
export function scene($, chapter, road = 0) {
  const st = stage($);
  st.k = st.H >= 140 ? 2 : 1;
  st.floor = st.H - 20 - road * st.k;
  st.lap = ($.system?.merry?.cycleCount || 0) % 3;
  const { top, fit } = lay(st, verse[chapter].map(([syllable], n) => [syllable, n / 4]));
  st.head = ceil((top + fit.h) / st.s) + 2;
  return st;
}
const lay = ({ s, screen }, said) => ({ top: max(22, round(screen.height * 0.07)), fit: set(said, screen.width - 6 * s, round(screen.height * 0.2), 2 * s, s) });

export const mix = (a, b, t) => a.map((c, i) => round(c + (b[i] - c) * min(1, max(0, t))));
export const NIGHT = [40, 28, 78];

// A disc with its middle at `x`, `y`, cut off where it leaves the rows
// `from` to `till`: a sun behind a window, or behind the ground.
export function orb(p, x, y, rad, color, from = -Infinity, till = Infinity) {
  for (let j = -rad; j < rad; j++) {
    const row = round(y) + j, dx = round(rad * sqrt(1 - ((j + 0.5) / rad) ** 2));
    if (row >= from && row < till) p(color, round(x) - dx, row, dx * 2, 1);
  }
}

// 🫏 Aesel, the pixel donkey (lib/aesel-guide-sprite.mjs), `k` units to a
// pixel, its hooves on `y` and its middle at `x`. It faces right. `mono`
// is one colour for all of it: Aesel against the light.
const hues = PALETTE.map((hex) => [0, 2, 4].map((i) => parseInt(hex.slice(i, i + 2), 16)));
export function aesel(p, x, y, name = "idle", k = 1, mono) {
  const ox = round(x) - (SIZE / 2) * k, oy = round(y) - (BASELINE + 1) * k;
  FRAMES[name].forEach((row, j) => {
    for (let i = 0, n; i < SIZE; i += n) { // A run of one colour is one box.
      for (n = 1; i + n < SIZE && row[i + n] === row[i]; n++);
      if (row[i] !== ".") p(mono || hues[ALPHABET.indexOf(row[i]) - 1], ox + i * k, oy + j * k, n * k, k);
    }
  });
}
// The frame Aesel stands in: its eyes are shut for good if the first line was lost.
export const stance = (was, b) => (was.rise === false || floor(b * 2) % 9 === 8 ? "blink" : "idle");

// ⛰️ The mountain: its foot on `y` with its middle at `x`, `high` units
// tall and near as wide, a lit face and a shaded one, snow on one tall
// enough. `lean` is how far its top is pushed over, `flag` a beat for a
// little flag on the top to fly by, `mono` one colour for all of it.
const ROCK = [158, 130, 222], SHADE = [112, 89, 204], SNOW = [214, 204, 246];
export function peak(st, x, y, high, { lean = 0, flag, mono } = {}) {
  const { r: p, W } = st, tall = round(high);
  if (tall < 2) return;
  const wide = min(tall * 0.46, W * 0.36), snow = tall > 14 ? round(tall * 0.22) : 0, top = round(y) - tall;
  for (let j = 0; j < tall; j++) {
    const t = (j + 1) / tall, half = max(1, round(wide * t)), cx = round(x + lean * (1 - t)), row = top + j;
    if (mono) { p(mono, cx - half, row, half * 2, 1); continue; }
    const ridge = round(half * 0.28 + sin(j * 0.8) * min(2, half * 0.25)), capped = j < snow;
    p(plum, cx - half - 1, row, half * 2 + 2, 1);
    p(capped ? white : j % 7 === 6 ? [140, 112, 214] : ROCK, cx - half, row, half + ridge, 1);
    p(capped ? SNOW : SHADE, cx + ridge, row, half - ridge, 1);
    if (snow && j >= snow && j < snow + 3) for (let c = -half + ((j * 2) % 3); c < half - 1; c += 6) p(c < ridge ? white : SNOW, cx + c, row, max(1, 3 - (j - snow)), 1); // The snow's ragged edge.
  }
  if (mono) return;
  p(plum, round(x + lean) - 1, top - 1, 2, 1);
  if (flag === undefined) return;
  const fx = round(x + lean), wave = floor(flag * 4) % 2;
  p(plum, fx, top - 7, 1, 7);
  p(pink, fx + 1, top - 7 + wave, 4, 2);
  p(pink, fx + 1, top - 6, 3 - wave, 2);
}
// Where the mountain rides: the middle of Aesel's back, for Aesel at `x`.
export const back = (st, x, lift = 0) => [x - 5 * st.k, st.floor - 14 * st.k - lift];
// How tall it is: all the room over Aesel's back, or under half of that if
// the stones were dropped.
// On a wide screen there is no room under the line, and the top goes up behind it.
export const full = (st) => max(12, min(st.floor - (st.k > 1 ? st.head : round(st.head * 0.4)) - 24 * st.k, 40 * st.k));
export const load = (st, was) => round(full(st) * (was.heap === false ? 0.45 : 1));

// 🎬 Over the scene: the flash of a result, a pip for each beat left, the
// line in the sky and what to do along the bottom. There is no other word
// for a result here: the picture says it, and the line turns gold or pale.
export function frame(st, r, chapter, hint) {
  const { W, H, s, ink, screen, floor: f } = st, b = r.beat, pop = b - floor(b) < 0.25;
  glow(st);
  const left = max(0, ceil(r.beats - max(0, b)));
  if (!r.result) for (let i = 0; i < left; i++) {
    const x = round(W / 2 - left * 2) + i * 4, last = i === left - 1;
    st.r(plum, x, H - 5 - (last && pop), 3, 3);
    st.r(left < 4 ? pink : cream, x + 1, H - 4 - (last && pop));
  }
  line(st, chapter, r);
  if (r.result || !hint) return;
  if (hint !== r.called && r.adlib?.(String(hint)) !== false) r.called = hint; // 🎙️ Called out once, in the second voice.
  const box = (c, x, y, w, h) => ink(c).box(x, y, w, h), wide = screen.width - 6 * s;
  const fit = set(String(hint), wide, max(8, H - 12 - f) * s, s, s);
  type(box, fit, round(screen.width / 2), (H - 8) * s - fit.h, { edge: plum, plain: b < 0 ? gold : white, rim: max(1, s >> 1), lift: (w) => (pop && floor(b) % fit.words === w ? s : 0) });
}
// A line of the verse in the sky, under the corner label. Each syllable
// lights as @jeffrey sings it (the reel says when), or on the half beat of
// the harp where the line went unsung.
export function line(st, chapter, r) {
  const { s, ink, screen } = st, box = (c, x, y, w, h) => ink(c).box(x, y, w, h);
  const voiced = r.said?.key === (chapters[chapter] || "tally") && r.said.sung;
  const { top, fit } = lay(st, voiced || verse[chapter].map(([syllable], n) => [syllable, n / 4]));
  const t = voiced ? (r.clock.time().getTime() - r.said.at) / 1000 : r.beat / 2;
  type(box, fit, round(screen.width / 2), top, r.result
    ? { edge: plum, plain: r.result === "win" ? gold : frost, rim: s, t: undefined }
    : { t, edge: plum, plain: cream, lit: gold, sung: pink, rim: s });
}

// 🏁 The tally is the turn (disks/tally.mjs hands over what it knows). The
// last line is sung, and as it is, the mountain sinks off Aesel's back and
// lies down behind it: a shadow. Then a heart for each line, and the count.
export function tally($, { r, row, first, step, landing, good, run, turn, sides }) {
  const st = scene($, 5, 9), { r: p, cx, W, H, s, k, ink, screen, floor: f } = st, b = r.beat;
  const was = {};
  row.forEach(({ piece, won }) => chapters.forEach((name) => String(piece).startsWith(name) && (was[name] = won)));
  const flat = min(1, max(0, (b - 3.5) / 3.5)), light = flat >= 1 && good, high = load(st, was);
  sky(st, [48, 40, 108], [236, 112, 122]);
  stars(st, b, 12);
  hills(st, [104, 78, 146], 0, 13 * k);
  if (was.sunset !== false) orb(p, W - 14 * k, f - 2 * k, 9 * k, [255, 132, 84], 0, f); // The last of the sun.
  land(st, [170, 130, 170], [104, 76, 128], 0, false);
  const x = cx + 8 * k, hop = light ? round(abs(sin(b * PI)) * 3 * k) : 0, [mx, my] = back(st, x);
  // The shadow: the mountain's own shape, laid on the ground away from the sun.
  const long = round(min(mx + 2, high * 1.5) * flat), deep = 5 * k;
  for (let i = 0; i < long; i++) {
    const half = max(1, round(deep * (1 - i / long)));
    p(NIGHT, mx + 8 * k - i, f + 2 + deep - half, 1, half * 2);
  }
  aesel(p, x, f - hop, light ? (floor(b * 2) % 2 ? "laugh" : "happy") : stance(was, b), k);
  peak(st, mx - flat * high * 0.5, my + flat * 12 * k, high * (1 - flat), { lean: -flat * high * 0.3 });
  glow(st);
  line(st, 5, r);
  // A heart for each line, under the verse, as they ring in.
  const shown = row.filter((game, i) => b >= first + i * step), wins = shown.filter((game) => game.won).length;
  const dot = k * s, hx = round(screen.width / 2) - round((row.length * 6 - 1) * dot / 2), hy = (st.head + 1) * s;
  const box = (c, bx, by, w, h) => ink(c).box(bx, by, w, h);
  // 🏆 Then the hearts make way for who plays here, and the way in for a friend.
  const social = run && sides && b >= turn;
  if (social) sides($, { s, floor: f - 22 * k + 25 }, round(screen.width / 2), hy);
  else shown.forEach(({ won }, i) => {
    const fresh = b - first - i * step < 0.25, colors = won ? candy : hollow;
    heart.forEach((bits, j) => [...bits].forEach((bit, n) => colors[bit] && box(colors[bit], hx + (i * 6 + n) * dot, hy + j * dot - (fresh ? dot : 0), dot, dot)));
  });
  // The count, under the shadow.
  const landed = !run || b >= landing, words = !run ? "press for the tale" : shown.length ? `${wins} won` : "", under = f + 5 + deep * 2;
  if (words) {
    if (landed && words !== r.called && r.adlib?.(words) !== false) r.called = words;
    const fit = set(words, screen.width - 6 * s, max(8, H - 4 - under) * s, 2 * s, s);
    type(box, fit, round(screen.width / 2), under * s, { edge: plum, plain: !landed ? white : good ? gold : frost, rim: s, lift: (w) => (landed && good && floor(b * 2) % 2 === w % 2 ? s : 0) });
  }
  if (light) for (let i = 0; i < 4; i++) glint(p, round(hash(i + floor(b)) * W), round(hash(i + 9 + floor(b)) * (f - 30)) + 6, 1, cream);
}
