// onebut-space, 26.12.28
// The space set's own art: Bolt, the little robot who plays every game, the
// moon it lives on, and the things that fly past. It draws on the same fat
// pixels as onebut-art.

import { amber, cream, glint, gold, hash, hills, ice, leaf, oval, pink, pixel, plum, rose, sky, white } from "./onebut-art.mjs?v=557ecc282c6f";

const { max, round, floor, sqrt } = Math;

export const night = [20, 16, 58], violet = [104, 62, 158]; // The sky, top and bottom.
export const dust = [214, 206, 240], rock = [128, 118, 188], pit = [100, 90, 162]; // The moon.
export const far = [64, 46, 128], ridge = [100, 86, 168]; // Its hills, far and near.
export const shell = [240, 245, 255], steel = [186, 200, 240], visor = [42, 36, 96], glow = [150, 242, 255]; // Bolt.
export const stone = [214, 168, 160], chalk = [240, 206, 192], slate = [176, 126, 132]; // A space rock.

// A box with its corners off.
export function chip(r, c, x, y, w, h) {
  r(c, x + 1, y, w - 2, h);
  r(c, x, y + 1, w, h - 2);
}

// Half an oval: `up` 1 is the half that stands on `y`, -1 the half that
// hangs from it.
export function half(r, c, x, y, a, b, up = 1) {
  for (let j = 0; j < b; j++) {
    const dx = round(a * sqrt(1 - ((j + 0.5) / b) ** 2));
    r(c, x - dx, up > 0 ? y - 1 - j : y + j, dx * 2);
  }
}

// Bolt's face, lit on its screen. `x, y` is between the eyes.
function face(r, x, y, look) {
  for (const d of [-1, 1]) {
    const ex = x + d * 4;
    if (look === "sleep") {
      r(glow, ex - 2, y);
      r(glow, ex + 1, y);
      r(glow, ex - 1, y + 1, 2);
    } else if (look === "joy") {
      r(glow, ex - 1, y - 1, 2);
      r(glow, ex - 2, y);
      r(glow, ex + 1, y);
    } else if (look === "dizzy") {
      for (const k of [-1, 1]) {
        r(pink, ex - 2, y + k);
        r(pink, ex + 1, y + k);
      }
      r(pink, ex - 1, y, 2);
    } else if (look === "wow") {
      chip(r, glow, ex - 2, y - 2, 4, 4);
      r(visor, ex - 1, y - 1, 2, 2);
    } else {
      r(glow, ex - 1, y - 1, 2, 3);
      r(white, ex - 1, y - 1);
    }
  }
  if (look !== "dizzy") for (const d of [-6, 5]) r(pink, x + d, y + 2);
  if (look === "wow" || look === "dizzy") r(glow, x - 1, y + 3, 2, 2);
  else if (look === "joy") {
    r(glow, x - 2, y + 3, 4);
    r(pink, x - 1, y + 4, 2);
  } else if (look === "sleep") r(glow, x - 1, y + 4, 2);
  else {
    r(glow, x - 2, y + 3);
    r(glow, x + 1, y + 3);
    r(glow, x - 1, y + 4, 2);
  }
}

// Bolt. `x, y` is the ground between its feet. `squash` flattens it by that
// many units and a negative one stretches it. `arms` 1 throws them up,
// `step` -1 or 1 lifts that foot, `lamp` colors its lights and `blink`
// flashes the one on its antenna. A `bust` is the head alone, sat on `y`.
export function mascot(r, x, y, { look = "open", squash = 0, arms = 0, step = 0, lamp = gold, blink = false, bust = false } = {}) {
  x = round(x);
  y = round(y);
  const hw = 9 + max(0, squash), bh = 6 - squash;
  const neck = bust ? y - 1 : y - 3 - bh, top = neck - 11;
  if (!bust) {
    for (const d of [-1, 1]) {
      const ax = (d < 0 ? x - 9 : x + 6) + (arms ? d * 2 : 0), ay = neck + (arms ? -3 : 2);
      r(plum, ax, ay, 3, 5);
      r(steel, ax + 1, ay + 1, 1, 3);
      r(pink, ax + 1, arms ? ay + 1 : ay + 3);
      if (arms) r(plum, d < 0 ? x - 9 : x + 6, neck + 2, 3, 2); // The shoulder.
      const fx = d < 0 ? x - 6 : x + 1, lift = step === d ? 1 : 0;
      r(plum, fx, y - 2 - lift, 5, 3);
      r(steel, fx + 1, y - 1 - lift, 3);
    }
    r(plum, x - 6, neck, 12, bh + 2);
    r(shell, x - 5, neck + 1, 10, bh);
    r(steel, x - 5, neck + bh, 10);
    r(lamp, x - 1, neck + 2, 2, 2);
    r(steel, x + 2, neck + 2, 2);
  }
  r(plum, x - 1, top - 3, 2, 3);
  chip(r, plum, x - 2, top - 7, 4, 4);
  r(blink ? white : lamp, x - 1, top - 6, 2, 2);
  if (blink) for (const [dx, dy] of [[-4, -6], [3, -6], [-1, -9]]) r(lamp, x + dx, top + dy, dy < -6 ? 2 : 1, dy < -6 ? 1 : 2);
  for (const d of [-1, 1]) {
    r(plum, d < 0 ? x - hw - 2 : x + hw, top + 4, 2, 4);
    r(lamp, d < 0 ? x - hw - 1 : x + hw, top + 5, 1, 2);
  }
  chip(r, plum, x - hw, top, hw * 2, 12);
  chip(r, shell, x - hw + 1, top + 1, hw * 2 - 2, 10);
  r(steel, x - hw + 2, top + 10, hw * 2 - 4);
  r(white, x - hw + 2, top + 1, 3);
  chip(r, visor, x - hw + 3, top + 3, hw * 2 - 6, 7);
  face(r, x, top + 5, look);
}

// Stars that twinkle on the half beat, some near and some far. `drift`
// slides them down the screen, the near ones faster.
export function starfield({ r, W, H }, beat, count = 28, drift = 0) {
  for (let i = 0; i < count; i++) {
    const x = round(hash(i) * W), y = round((hash(i + 40) * H + drift * (0.3 + hash(i + 5) * 0.7)) % H);
    if (i % 4 === 0) glint(r, x, y, (floor(beat * 2) + i) % 6 === 0 ? 1 : 0, i % 3 ? white : cream);
    else r(i % 3 ? [142, 130, 214] : [255, 190, 224], x, y);
  }
}

// A striped planet with a ring through it.
export function planet(r, x, y, size = 8, body = pink, band = [255, 190, 206], ring = gold) {
  const wide = (j) => round(size * sqrt(1 - ((j + 0.5) / size) ** 2));
  oval(r, plum, x, y, size + 1, size + 1);
  oval(r, body, x, y, size, size);
  for (const j of [-round(size * 0.55), round(size * 0.4)]) r(band, x - wide(j), y + j, wide(j) * 2, max(1, round(size / 5)));
  r(white, x - round(size * 0.5), y - round(size * 0.6), 2, 2);
  if (!ring) return;
  r(plum, x - size - 5, y - 1, size * 2 + 10, 3);
  r(ring, x - size - 4, y, size * 2 + 8);
}

// The moon from the floor down: a lit edge, craters and pebbles.
export function ground({ r, W, H, floor: f }, shift = 0) {
  r(rock, 0, f, W, H - f);
  r(dust, 0, f, W, 2);
  const span = W + 30, off = round(shift);
  for (let i = 0; i < 16; i++) {
    const x = ((((hash(i) * span - off) % span) + span) % span) - 15;
    const y = f + 5 + round(hash(i + 90) * max(1, H - f - 12)), a = 3 + (i % 4);
    if (i % 3) r(dust, x, y, 2 + (i % 2));
    else {
      oval(r, pit, x, y, a, 2);
      r(dust, x - a + 2, y + 2, a * 2 - 4);
    }
  }
}

// The set's place: deep space, stars, a planet, far ridges and the moon.
// `world` is the planet's [x, y, size] or false; `land` false leaves the
// moon out, for a game out in the open.
export function backdrop(st, beat, { top = night, bottom = violet, world = [st.W - 15, 17, 8], land = true, shift = 0, drift = 0, count } = {}) {
  sky(st, top, bottom);
  starfield(st, beat, count, drift);
  if (world) planet(st.r, ...world);
  if (!land) return;
  hills(st, far, shift * 0.2 + 6, 12);
  hills(st, ridge, shift * 0.4 + 21, 6);
  ground(st, shift);
}

const ship = [
  ".........#.........",
  "........#h#........",
  ".......#hhr#.......",
  "......#hwhrr#......",
  ".....#hhwhrrr#.....",
  "....#hhhhhrrrr#....",
  "...#hhhhhhrrrrr#...",
  "...#############...",
  "...#swssssssssd#...",
  "...#s#########d#...",
  "...#s#vvvvvvv#d#...",
  "...#s#vvvvvvv#d#...",
  "...#s#vvvvvvv#d#...",
  "...#s#vvvvvvv#d#...",
  "...#s#vvvvvvv#d#...",
  "...#s#########d#...",
  "...#sssssssssdd#...",
  "...#iiiiiiiiiii#...",
  "..##sssssssssdd##..",
  ".#h#sssssssssdd#r#.",
  "#hr#sssssssssdd#rr#",
  "#rr#############rr#",
  "####..#ddddd#..####",
  "......#######......",
];
const paint = { "#": plum, h: pink, r: rose, w: white, s: shell, d: steel, v: visor, i: ice, y: gold };

// Bolt's rocket, nose up, its fins on `x, y`, with Bolt at the window.
// `fire` is how long the flame is, in units.
export function rocket(r, x, y, { look = "open", fire = 0, beat = 0 } = {}) {
  x = round(x);
  y = round(y);
  if (fire) {
    const lick = fire + (floor(beat * 8) % 2);
    r(amber, x - 3, y, 6, lick);
    r(gold, x - 2, y, 4, max(1, lick - 2));
    r(white, x - 1, y, 2, max(1, lick - 4));
    r(amber, x - 1, y + lick, 2, 2);
  }
  pixel(r, ship, paint, x - 9, y - ship.length);
  const eye = look === "dizzy" ? pink : glow, squint = look === "joy" ? 1 : 2;
  for (const ex of [x - 3, x + 2]) r(eye, ex, y - 14, 2, squint);
  if (look === "joy") r(pink, x - 1, y - 12, 3, 2);
  else if (look === "dizzy") r(glow, x, y - 11, 1, 2);
  else {
    r(glow, x - 1, y - 11);
    r(glow, x + 1, y - 11);
    r(glow, x, y - 10);
  }
}

// A space rock with a scowl, about `size` units from its middle to its edge.
export function asteroid(r, x, y, size = 7, turn = 0) {
  x = round(x);
  y = round(y);
  const lumps = [[0, 0, 1, 0.85], [-0.45, -0.3, 0.62, 0.62], [0.5, 0.3, 0.55, 0.6]];
  for (const [grow, color] of [[1, plum], [0, stone]])
    for (const [dx, dy, a, b] of lumps)
      oval(r, color, x + round(dx * size), y + round(dy * size), round(a * size) + grow, round(b * size) + grow);
  oval(r, chalk, x - round(size * 0.4), y - round(size * 0.45), round(size * 0.45), max(1, round(size * 0.3)));
  r(slate, x + round(size * 0.45), y - round(size * 0.5) + turn, 2);
  r(slate, x - round(size * 0.7), y + round(size * 0.4) - turn, 2);
  r(slate, x + round(size * 0.3), y + round(size * 0.6), 3);
  for (const d of [-1, 1]) {
    r(plum, d < 0 ? x - 4 : x + 2, y - 1, 2, 2);
    r(plum, d < 0 ? x - 5 : x + 3, y - 3, 2);
    r(plum, d < 0 ? x - 3 : x + 2, y - 2);
  }
  r(plum, x - 2, y + 3, 4);
  r(plum, x - 3, y + 4);
  r(plum, x + 2, y + 4);
}

const craft = [
  ".......y.......",
  ".......#.......",
  "####.#####.####",
  "#iw#.#sws#.#iw#",
  "#ii###sss###ii#",
  "#ii#.#sds#.#ii#",
  "####.#####.####",
];

// A satellite, its lamp lit on the beat.
export function satellite(r, x, y, beat) {
  pixel(r, craft, { ...paint, y: beat - floor(beat) < 0.3 ? white : gold }, round(x) - 7, round(y) - 3);
}

// A battery standing on `x, y`: 0 is empty, 1 charged, 2 too full.
export function battery(r, x, y, charge = 0) {
  r(plum, x - 2, y - 14, 4, 2);
  chip(r, plum, x - 4, y - 12, 8, 12);
  r(charge === 2 ? rose : charge ? leaf : [64, 54, 124], x - 3, y - 11, 6, 10);
  if (!charge) return r([104, 92, 170], x - 1, y - 7, 2, 2);
  r(charge === 2 ? pink : [190, 246, 180], x - 3, y - 11, 6, 2);
  r(white, x - 2, y - 10, 1, 5);
  r(gold, x, y - 8, 2, 2);
  r(gold, x - 1, y - 6, 2, 2);
  r(gold, x, y - 4, 1, 2);
}

// The moon base: a glass dome on the ground at `x, y`, with a lamp on its
// mast that blinks on the beat. `lit` turns its lights on.
export function base(r, x, y, beat, lit = false) {
  r(plum, x + 8, y - 20, 1, 12);
  glint(r, x + 8, y - 21, floor(beat) % 2 ? 1 : 0, lit ? gold : pink);
  half(r, plum, x, y, 14, 12);
  half(r, [156, 214, 246], x, y, 13, 11);
  half(r, [196, 236, 252], x - 2, y - 3, 8, 6);
  r(white, x - 9, y - 6, 2, 3);
  r(plum, x - 3, y - 7, 6, 7);
  r(lit ? gold : steel, x - 2, y - 6, 4, 6);
  for (const d of [-9, 6]) {
    r(plum, x + d, y - 5, 4, 4);
    r(lit ? gold : visor, x + d + 1, y - 4, 2, 2);
  }
  r(plum, x - 15, y - 1, 30, 2);
  r(steel, x - 14, y - 1, 28);
}
