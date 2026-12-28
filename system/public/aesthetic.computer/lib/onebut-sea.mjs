// onebut-sea, 26.12.28
// The sea set's own art: Ink the octopus, the water it lives in, and what
// lives there with it. All of it is drawn on the grid from `stage()` in
// onebut-art, with the same plum outline.

import { cream, frost, gold, hash, hills, land, leaf, moss, oval, pink, pixel, plum, rose, sky, white } from "./onebut-art.mjs?v=66909d8aa8de";

const { floor, max, min, round, sin, PI } = Math;

export const peach = [255, 178, 170], blush = [238, 126, 152], petal = [255, 214, 206]; // Ink.
export const sand = [255, 236, 186], dune = [238, 204, 148], grit = [214, 172, 124];
export const aqua = [104, 222, 226], lagoon = [58, 150, 222];
export const reef = [84, 168, 220], coralRed = [255, 124, 128], lilac = [196, 168, 255];
export const teal = [62, 190, 172], stone = [150, 152, 196], pale = [204, 206, 236];

const wrap = (x, span) => ((x % span) + span) % span;

// The top half of an oval, standing on row `y`.
export function dome(r, c, x, y, a, b) {
  for (let j = -b; j < 0; j++) {
    const dx = round(a * Math.sqrt(1 - ((j + 0.5) / b) ** 2));
    r(c, x - dx, y + j, dx * 2);
  }
}

// The bottom half of an oval, hanging from row `y`.
export function bowl(r, c, x, y, a, b) {
  for (let j = 0; j < b; j++) {
    const dx = round(a * Math.sqrt(1 - ((j + 0.5) / b) ** 2));
    r(c, x - dx, y + j, dx * 2);
  }
}

function face(r, x, y, look) {
  for (const d of [-1, 1]) {
    const l = d < 0 ? x - 6 : x + 3; // Each eye is three wide.
    if (look === "sleep") r(plum, l, y + 1, 3);
    else if (look === "joy") {
      r(plum, l, y);
      r(plum, l + 1, y - 1);
      r(plum, l + 2, y);
    } else if (look === "dizzy") {
      for (const [i, j] of [[0, -1], [2, -1], [1, 0], [0, 1], [2, 1]]) r(plum, l + i, y + j);
    } else {
      const wow = look === "wow" ? 1 : 0;
      r(plum, l, y - 1 - wow, 3, 3 + wow);
      r(white, l, y - 1 - wow, 1 + wow, 1);
    }
    r(pink, d < 0 ? x - 9 : x + 7, y + 3, 2); // A cheek.
  }
  if (look === "wow" || look === "dizzy") r(plum, x - 1, y + 3, 2, 2);
  else if (look === "joy") {
    r(plum, x - 2, y + 3, 4);
    r(rose, x - 1, y + 4, 2);
  } else if (look === "sleep") r(plum, x - 1, y + 4, 2);
  else {
    r(plum, x - 2, y + 3);
    r(plum, x + 1, y + 3);
    r(plum, x - 1, y + 4, 2);
  }
}

// Ink, the octopus. `x, y` is the point it rests on. `squash` flattens it by
// that many units and a negative one stretches it; `puff` fills it with
// water, 0 to 3; `wave` is a beat for its legs to paddle to; `arms` 1 lifts
// two of them over its head.
export function mascot(r, x, y, { look = "open", squash = 0, puff = 0, wave = 0, arms = 0, skin = peach, shade = blush } = {}) {
  x = round(x);
  y = round(y);
  puff = round(puff);
  const a = 9 + squash + puff, b = 8 - squash + puff, cy = y - 3 - b;
  if (arms) for (const d of [-1, 1]) {
    const ax = d < 0 ? x - a - 3 : x + a, tip = cy - b + 1 - (round(wave * 2) % 2 && d > 0 ? 1 : 0);
    r(plum, ax, tip, 3, cy - tip + 3);
    r(plum, ax - (d < 0 ? 0 : 1), cy, 4, 4);
    r(skin, ax + 1, tip + 1, 1, cy - tip + 1);
    r(skin, ax + (d < 0 ? 1 : -1), cy + 1, 3, 2);
    r(petal, ax + 1, tip + 1);
  }
  // Five legs in a row under the head, every other one lifted.
  for (let i = 0; i < 5; i++) {
    const lx = x + (i - 2) * 4 + (i - 2) * min(1, max(0, squash + puff)), up = round(sin(wave * PI + i * 2.4)) > 0 ? 1 : 0;
    oval(r, plum, lx, y - 2 - up, 2, 3);
    oval(r, i % 2 ? skin : shade, lx, y - 2 - up, 1, 2);
    r(petal, lx - 1, y - 1 - up, 2);
  }
  oval(r, plum, x, cy, a + 1, b + 1);
  oval(r, shade, x, cy, a, b);
  oval(r, skin, x, cy - 1, a - 1, b - 1);
  r(white, x - a + 3, cy - b + 2, 2);
  r(white, x - a + 2, cy - b + 4);
  r(shade, x + 3, cy - b + 1, 2);
  r(shade, x + 6, cy - b + 3);
  face(r, x, cy + 1, look);
}

// Shafts of light from the top right, dimmer the deeper they go.
export function shafts({ r, W, floor: f }, beat, glow = 34) {
  for (let i = 0; i < 3; i++) {
    const x0 = W * (0.52 + i * 0.22), wide = 5 + i * 3, lit = glow + ((floor(beat / 2) + i) % 2) * 12;
    for (let y = 0; y < f; y += 2) r([255, 255, 255, lit * (1 - y / f)], x0 - y * 0.45, y, wide, 2);
  }
}

export function bubble(r, x, y, size = 1) {
  if (size < 2) return r([255, 255, 255, 180], x, y);
  oval(r, [255, 255, 255, 70], x, y, size, size);
  r([255, 255, 255, 230], x - size + 1, y - size + 1);
}

// Bubbles that rise through the whole scene, each at its own pace.
export function bubbles({ r, W, floor: f }, beat, count = 7, shift = 0) {
  for (let i = 0; i < count; i++) {
    const up = (beat * (3 + hash(i) * 4) + hash(i + 30) * f) % f;
    bubble(r, wrap(hash(i + 60) * W - shift, W) + round(sin(beat * 1.3 + i)), f - up, 1 + (i % 3 === 0));
  }
}

// A stalk of kelp rooted at `x, y`. It sways once every four beats.
export function kelp(r, x, y, tall, beat, { stem = moss, blade = leaf, edge = true } = {}) {
  for (const line of edge ? [plum, null] : [null]) for (let j = 0; j < tall; j++) {
    const sx = x + round(sin(beat * PI / 2 + j * 0.35 + x) * 2.5 * (j / tall)), g = line ? 1 : 0;
    r(line || stem, sx - g, y - j - 1 - g, 2 + 2 * g, 1 + 2 * g);
    if (j % 4 === 2 && j < tall - 1) r(line || blade, sx + (floor(j / 4) % 2 ? 2 : -3) - g, y - j - 2 - g, 3 + 2 * g, 2 + 2 * g);
  }
}

// A branch coral standing on `x, y`. `k` sizes it.
export function coral(r, x, y, color = coralRed, tip = frost, k = 1) {
  const twigs = [[-1, -9, 3, 9], [-5, -6, 4, 2], [-5, -10, 2, 6], [2, -4, 4, 2], [4, -7, 2, 5]];
  for (const g of [1, 0]) for (const [tx, ty, w, h] of twigs)
    r(g ? plum : color, x + tx * k - g, y + ty * k - g, w * k + 2 * g, h * k + 2 * g);
  for (const [tx, ty, w] of [twigs[0], twigs[2], twigs[4]]) r(tip, x + tx * k, y + ty * k, w * k, 1);
}

// A round rock on `x, y`, `a` to each side and `b` tall.
export function rock(r, x, y, a, b, color = stone, light = pale) {
  dome(r, plum, x, y, a + 1, b + 1);
  dome(r, color, x, y, a, b);
  dome(r, light, x - 1, y - round(b / 2), max(1, a - 3), max(1, round(b / 2) - 1));
  r(color, x - a + 2, y - 2, 2);
}

const fishy = [
  "....####..",
  "##.#oooo#.",
  "#o#ooow#o#",
  "#oooooooo#",
  "#o#llllll#",
  "##.#llll#.",
  "....####..",
];

// A little fish with its middle at `x, y`, swimming `dir`-ward.
export function fish(r, x, y, color = gold, dir = 1, belly = cream) {
  pixel(r, fishy, { "#": plum, o: color, l: belly, w: white }, round(x) - 5, round(y) - 3, dir);
}

// A far school of small fish crossing the water, no outline.
export function school({ r, W }, beat, y, color = [255, 255, 255, 120], dir = 1, count = 5) {
  const span = W + 30, lead = wrap(beat * 5 * dir + 20, span) - 15;
  for (let i = 0; i < count; i++) {
    const x = lead - dir * (i * 5 + (i % 2) * 2), fy = y + (i % 3) * 3 + round(sin(beat * PI + i));
    r(color, x, fy, 3, 2);
    r(color, x - dir * 2, fy + (floor(beat * 2 + i) % 2), 1);
  }
}

const starry = [
  "....#....",
  "...#y#...",
  "...#c#...",
  "####y####",
  "#yy#y#yy#",
  ".#yyyyy#.",
  "..#yyy#..",
  ".#yy#yy#.",
  ".###.###.",
];

// A starfish with its middle at `x, y`. It has two eyes and not much else.
export function starfish(r, x, y, color = gold, light = cream) {
  pixel(r, starry, { "#": plum, y: color, c: light }, round(x) - 4, round(y) - 4);
}

const scallop = [".####.", "#chch#", "#chch#", ".#cc#.", "..##.."];

export function shell(r, x, y, color = pink) {
  pixel(r, scallop, { "#": plum, c: cream, h: color }, round(x) - 3, round(y) - 4);
}

export function pearl(r, x, y) {
  x = round(x);
  y = round(y);
  oval(r, plum, x, y, 3, 3);
  oval(r, frost, x, y, 2, 2);
  r(white, x - 1, y - 2, 2, 2);
  r([232, 206, 232], x, y + 1);
}

// A small jellyfish with the rim of its bell at `x, y`. It pulses on the beat.
export function jelly(r, x, y, beat, color = lilac, light = frost) {
  x = round(x);
  y = round(y);
  const fat = floor(beat) % 2;
  for (let i = -1; i <= 1; i++) for (let j = 0; j < 5 - fat; j++)
    r([...color, 170], x + i * 2 - (round(sin(beat * PI + j + i)) > 0 ? 0 : 1), y + j);
  dome(r, plum, x, y + 1, 5 + fat, 6 - fat);
  dome(r, color, x, y, 4 + fat, 5 - fat);
  r(light, x - 2, y - 4 + fat, 2);
}

// A sunken ship far off, its keel on row `y`: a shape in the water, no outline.
export function wreck(r, x, y, color = [48, 100, 184], light = [82, 140, 212]) {
  bowl(r, color, x, y - 10, 24, 10);
  r(color, x - 25, y - 12, 50, 2);
  r(color, x + 11, y - 19, 14, 7);
  r(color, x - 32, y - 13, 9, 1);
  r(color, x - 4, y - 42, 2, 30);
  r(color, x - 11, y - 36, 16, 1);
  r(color, x - 6, y - 44, 6, 2);
  r(color, x + 6, y - 24, 2, 12);
  for (let j = 0; j < 9; j++) r(light, x - 10 + (j > 5 ? j - 5 : 0), y - 35 + j, 9 - j);
  for (const px of [-13, -5, 3]) r(light, x + px, y - 7, 2, 2);
  r(light, x + 15, y - 16, 2, 2);
  r(light, x + 20, y - 16, 2, 2);
}

// The set's scene: water from `top` to `bottom`, light, a far reef, a sand
// floor at `st.floor`, shells, and bubbles. `shift` scrolls it to the left.
// A game adds its own kelp, coral and creatures on top.
export function backdrop(st, beat, { top = aqua, bottom = lagoon, far = reef, light = 34, shift = 0, floorTop = sand, floorBody = dune, shells = true, fizz = 7 } = {}) {
  const { r, W, H, floor: f } = st;
  sky(st, top, bottom);
  if (light) shafts(st, beat, light);
  hills(st, far, shift * 0.3 + 9, 11);
  land(st, floorTop, floorBody, shift, false);
  const span = W + 24;
  if (shells) for (let i = 0; i < 4 + floor((H - f) / 9); i++) { // More of them on a deep floor.
    const x = wrap(hash(i + 3) * span - shift, span) - 12, y = f + 10 + round(hash(i + 50) * max(1, H - f - 26));
    if (y > H - 16) continue; // The words go there.
    if (i % 3 === 1) shell(r, x, y, i % 2 ? pink : lilac);
    else r(grit, x, y, 2 + (i % 2), 1);
  }
  bubbles(st, beat, fizz, shift * 0.5);
}
