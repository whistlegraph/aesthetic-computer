// ✏️ Fungushead's room: the first world read out of one of Jeffrey's drawings
// (2026-12-20, @jeffrey: "my illustrations with characters and worlds etc",
// "i think those should be interpreted more"; "lets try building it"). The
// drawing is Fungushead, 2014 (3046 in the archive at
// drawings-rey-sc.jas.life: papers/jeffrey-platter). The head in it is the
// boss (enemies.mjs DRAWN_ENEMIES); this is where the head is: what stands
// round it in the picture, stood up on a floor to be walked among.
//
// It is a partition (partitions.mjs): the cube `0,0,12`, twelve cubes north of
// the origin (192 m: from home a mark on the horizon), reached by its numbers
// (`rax.ac/~0,0,12`), its words (`~fungushead`, `~fungus`, `~drawings`), or
// the picture stone in the north bank of the bowl (fungus-stone.mjs). The way
// home is the paper door in its south wall, behind the arrivals: the white of
// the sheet the picture is on.
//
// The picture is stood up as it is seen from the arrivals: they face north
// (+z), and what is on the picture's left is on their left. Everything below
// is measured in the picture's own x (left is less), and is turned over into
// the room's on the way out (`mirror`, `about`): a body that faces +z has +x
// on its left hand.
//
// What is in the picture, and where it stands here:
//   the green box the head lies on     the crate, north of the middle
//   the teal pole with rings up it     beside the crate, eleven metres tall
//   the brown lattice down the left    two scaffold towers along the left wall
//   the blue dish, upper right         on its striped stand, far right
//   the purple frames, yellow signs    three along the right wall, a moon on one
//   the spiral of beads, lower right   a snail on a purple mound, near right
//   the pink wedge under the grin      a ramp right of the crate
//   the trumpets growing from the head six mushrooms about the floor
//   the two green beads in a capsule   a lamp left of the crate
//   the blue scribble, lower left      low plants in the near left corner
// The floor takes the picture's grounds: acid lime down the left, green in
// the middle, turquoise near right and purple far right, with the
// black hatching over it. Bodies arrive along the south wall, facing the
// crate; the guns lie in front of them; the cast comes from the north.
//
// This file is the room's key, measurements, solids and drawing, for the
// server and the page alike.

import { FUNGUS_PARTITION } from './partitions.mjs';

const PART = FUNGUS_PARTITION;
export const FUNGUS_ROOM = PART.key; // `c0x0y0z12`
export const FUNGUS_WORDS = PART.words, FUNGUS_ADDRESS = PART.address;

// 📐 In the room's metres: the floor is y 0, and the room is 36 m square.
const WALL = Object.freeze({ tall: 3.2, deep: 0.6 });
export const FUNGUS = Object.freeze({ half: 18, wall: WALL });
const H = FUNGUS.half;

export const CRATE = Object.freeze({ x: 0, z: 8, wide: 4.4, tall: 1.8, deep: 3.4 });
const POLE = Object.freeze({ x: 2.9, z: 6.6, r: 0.18, tall: 11 });
const SCAFFOLDS = Object.freeze([[-13.5, 5, 2.4, 9], [-14, -5.5, 2, 5.4]].map(([x, z, wide, tall]) => Object.freeze({ x, z, wide, tall })));
const DISH = Object.freeze({ x: 10.5, z: 11, rx: 2.5, ry: 3.3, y: 5.6, stand: Object.freeze({ wide: 2.2, tall: 2.4, deep: 1.2 }) });
const FRAMES = Object.freeze([[-9, false], [-2.5, true], [4, false]].map(([z, moon]) => Object.freeze({ x: 15, z, wide: 3.2, tall: 6, post: 0.36, moon })));
const SNAIL = Object.freeze({ x: 9, z: -6.5, wide: 3.4, tall: 1.3, deep: 3 });
const WEDGE = Object.freeze({ x: 5.6, z: 3.4, wide: 2.6, tall: 1.5, deep: 1.8 });
const MUSHROOMS = Object.freeze([[-3.6, -4.2, 2.6], [3.9, -1.4, 2.0], [-8.2, 5.4, 3.4], [7.2, 14, 2.8], [-9.2, -11, 2.2], [12, -12.4, 3.0]]
  .map(([x, z, tall]) => Object.freeze({ x, z, tall, r: 0.24, cap: 0.75 })));
const LAMP = Object.freeze({ x: -4.2, z: 9.4, r: 0.2, tall: 3.4 });

// 🚪 The paper door: a white opening in the middle of the south wall. A body that walks into it is home.
export const FUNGUS_DOOR = Object.freeze({ x: 0, wide: 2.6, tall: 2.7, reach: 0.75 });
export const inFungusDoor = (p) => !!p?.alive && Math.abs(p.x - FUNGUS_DOOR.x) < FUNGUS_DOOR.wide / 2 - 0.15 &&
  p.z < -H + WALL.deep + FUNGUS_DOOR.reach && p.y < FUNGUS_DOOR.tall + 0.6;

// 🧍 Bodies arrive in rows along the south wall, facing north to the crate.
export const fungusSpawn = (seat) => ({
  x: (seat % 2 ? 1 : -1) * (0.8 + Math.floor((seat % 8) / 2) * 1.3),
  z: -14.5 + Math.floor(seat / 8) * 1.1, yaw: 0,
});

// 🔫 The guns lent here, on the floor north of the arrivals (armory.mjs rackFor).
export const FUNGUS_GUNS = Object.freeze([-1.8, -0.6, 0.6, 1.8].map((x, i) => Object.freeze({ id: 'house-fungus-smg-' + i, x, z: -11 })));

// 🎯 The mission (match.mjs startMission), as the jungle keeps its own: the
// ladder and boss are enemies.mjs DRAWN_MISSION's; here is only where they
// come from (from the north, over the crate, and not from all round).
export const FUNGUS_ARRIVALS = Object.freeze({ ahead: 14, wide: 9 });

const hash2 = (x, y, seed = 0) => {
  let n = Math.imul(x | 0, 374761393) ^ Math.imul(y | 0, 668265263) ^ Math.imul(seed | 0, 2147483647);
  n = Math.imul(n ^ (n >>> 13), 1274126177);
  return ((n ^ (n >>> 16)) >>> 0) / 4294967296;
};

// 🧱 The room's solids: its four walls, and each thing that stands on the
// floor as the box a body meets (a mushroom is its stalk, the dish its stand).
const box = (xMin, xMax, yMin, yMax, zMin, zMax, fungus, extra) => ({ type: 'box', xMin, xMax, yMin, yMax, zMin, zMax, fungus, ...extra });
const about = (x, z, wide, tall, deep, fungus, extra) => box(-x - wide / 2, -x + wide / 2, 0, tall, z - deep / 2, z + deep / 2, fungus, extra); // (x is the picture's: turned over here)
let solids = null;
export function fungusBoxes() {
  if (solids) return solids;
  const list = [], d = WALL.deep;
  list.push(box(-H, H, 0, WALL.tall, H - d, H, 'wall'), box(-H, H, 0, WALL.tall, -H, -H + d, 'wall'));
  list.push(box(H - d, H, 0, WALL.tall, -H, H, 'wall'), box(-H, -H + d, 0, WALL.tall, -H, H, 'wall'));
  list.push(about(CRATE.x, CRATE.z, CRATE.wide, CRATE.tall, CRATE.deep, 'crate'));
  list.push(about(POLE.x, POLE.z, 2 * POLE.r, POLE.tall, 2 * POLE.r, 'pole'));
  for (const s of SCAFFOLDS) list.push(about(s.x, s.z, s.wide, s.tall, s.wide, 'scaffold'));
  list.push(about(DISH.x, DISH.z, DISH.stand.wide, DISH.stand.tall, DISH.stand.deep, 'dish'));
  for (const f of FRAMES) for (const side of [-1, 1]) list.push(about(f.x, f.z + side * f.wide / 2, f.post, f.tall, f.post, 'frame'));
  list.push(about(SNAIL.x, SNAIL.z, SNAIL.wide, SNAIL.tall, SNAIL.deep, 'snail'));
  list.push(about(WEDGE.x, WEDGE.z, WEDGE.wide, WEDGE.tall, WEDGE.deep, 'wedge'));
  for (const m of MUSHROOMS) list.push(about(m.x, m.z, 2 * m.r, m.tall, 2 * m.r, 'mushroom'));
  list.push(about(LAMP.x, LAMP.z, 2 * LAMP.r, LAMP.tall, 2 * LAMP.r, 'lamp'));
  return (solids = Object.freeze(list.map(Object.freeze)));
}

// 🎨 The drawing (view.mjs). The picture's own colours, flat, a shade to a face.
const INK = 0x16131c;
const LIME = [0xb8ff2e, 0xa6f228, 0xc8ff4a, 0x9fe61f], GREEN = [0x3fbf4a, 0x55cf58, 0x33a840], TURQUOISE = [0x2ec4b0, 0x3ad6c2, 0x27b0a0], PURPLE = [0x5a4a86, 0x6a5896, 0x4e4078];
const OLIVE = 0xb0c428, OLIVE_DARK = 0x7e8c1a, OLIVE_TOP = 0xc8dc3a, STRIPE = 0xf4b8c8;
const TEAL = 0x5ec8b8, TEAL_DARK = 0x3f9a8c, RING = 0x6fd24a;
const BROWN = 0xb8742a, BROWN_DARK = 0x8a5418, BROWN_LIGHT = 0xd8963c;
const DISH_RIM = 0x2aa6c8, DISH_IN = 0xa4e2ee, DISH_SLIT = 0x2c2f8a, DISH_LEG = 0x3b6cd8, ORANGE = 0xf2742a;
const FRAME = 0x4a3a6e, FRAME_DARK = 0x35284f, SIGN = 0xf2e23a, MOON = 0xf6d62e;
const MOUND = 0x6a4a96, MOUND_DARK = 0x4c3470, BEAD = 0x9a8a4a, BEAD_RIM = 0xd8c040;
const CORAL = 0xf06a5a, CORAL_DARK = 0xc24a48, CORAL_TOP = 0xf89a84;
const STALK = 0xdcd6cc, STALK_DARK = 0xa49e96, CAP = 0xc8a4dc, CAP_DARK = 0x8a66a8, CAP_IN = 0x6a4a86;
const PAPER_WHITE = 0xfbfaf4, PAPER_SHADE = 0xe4e2d8;
const WHITE = 0xf2f2ea, BEAD_GREEN = 0x6fd24a, BEAD_GREEN_DARK = 0x3f9a2c, SCRIBBLE = 0x3b8ad8, SCRIBBLE_2 = 0x2ec4b0;
const SKIN = 0xf2cece, EYE_YELLOW = 0xfade2c, EYE_RED = 0xd43e3e;

// Which of the picture's grounds a floor tile is in.
const ground = (x, z) => (x < -5 ? LIME : x > 4 && z > 1 ? PURPLE : x > 2 ? TURQUOISE : GREEN);

// The picture's x turned over into the room's (and each flat face wound the other way, so it still faces out).
const turned = ([x, y, z]) => [-x, y, z];
const mirror = (mesh) => ({
  box: (x, ...rest) => mesh.box(-x, ...rest),
  quad: (a, b, c, d, color) => mesh.quad(turned(d), turned(c), turned(b), turned(a), color),
  tri: (a, b, c, color) => mesh.tri(turned(c), turned(b), turned(a), color),
});

export function paintFungusRoom(target) {
  const mesh = mirror(target), { box: draw, quad } = mesh;
  draw(0, -1.6, 0, 2 * H, 3, 2 * H, GREEN[2], 0x24702c, GREEN[2]); // (the block it all stands on, in place of a roof's slab)

  // The floor, in tiles of two metres, each a shade of the ground it lies in.
  const step = 2;
  for (let x = -H; x < H; x += step) for (let z = -H; z < H; z += step) {
    const shades = ground(x + 1, z + 1), color = shades[Math.floor(hash2(x, z, 7) * shades.length)];
    quad([x, 0.01, z], [x, 0.01, z + step], [x + step, 0.01, z + step], [x + step, 0.01, z], color);
  }
  // The hatching: runs of short black strokes lying on the floor, each run turned its own way.
  for (let k = 0; k < 46; k++) {
    const cx = (hash2(k, 1, 13) - 0.5) * (2 * H - 4), cz = (hash2(k, 2, 13) - 0.5) * (2 * H - 4);
    const turn = hash2(k, 3, 13) * Math.PI, long = 0.9 + 1.4 * hash2(k, 4, 13), ax = Math.cos(turn), az = Math.sin(turn);
    for (let s = 0; s < 5; s++) {
      const ox = cx - az * s * 0.24, oz = cz + ax * s * 0.24, w = 0.035;
      quad([ox - ax * long / 2 + az * w, 0.02, oz - az * long / 2 - ax * w], [ox - ax * long / 2 - az * w, 0.02, oz - az * long / 2 + ax * w],
        [ox + ax * long / 2 - az * w, 0.02, oz + az * long / 2 + ax * w], [ox + ax * long / 2 + az * w, 0.02, oz + az * long / 2 - ax * w], INK);
    }
  }

  // The walls: the picture's edges. Lime with the brown lattice down the left, purple with yellow blocks at the
  // far end and a green arch over its middle, dark purple down the right, green running to turquoise behind.
  const d = WALL.deep, T = WALL.tall;
  for (let k = -H; k < H; k += 2) {
    const n = hash2(k, 5, 19);
    draw(-H + d / 2, T / 2, k + 1, d, T, 2, LIME[k & 2 ? 0 : 1], LIME[3], LIME[2]);
    draw(-H + d + 0.04, T / 2, k + 1, 0.08, T, 0.14, BROWN, BROWN_DARK, BROWN_LIGHT);
    draw(k + 1, T / 2, H - d / 2, 2, T, d, PURPLE[k & 2 ? 0 : 1], PURPLE[2], PURPLE[1]);
    if (n > 0.55) draw(k + 1, 1 + 1.4 * hash2(k, 6, 19), H - d - 0.04, 1.1, 0.7, 0.08, SIGN, SIGN, SIGN);
    draw(H - d / 2, T / 2, k + 1, d, T, 2, k & 2 ? FRAME : FRAME_DARK, FRAME_DARK, FRAME);
    const south = k < 2 ? GREEN : TURQUOISE;
    draw(k + 1, T / 2, -H + d / 2, 2, T, d, south[k & 2 ? 0 : 1], south[2], south[1]);
  }
  for (const y of [0.7, 1.6, 2.5]) draw(-H + d + 0.04, y, 0, 0.08, 0.12, 2 * H - 2 * d, BROWN, BROWN_DARK, BROWN_LIGHT);
  for (const side of [-1, 1]) draw(side * 2.2, T + 0.9, H - d / 2, 0.5, 1.8, d, GREEN[0], GREEN[2], GREEN[1]);
  draw(0, T + 2, H - d / 2, 4.9, 0.5, d, GREEN[1], GREEN[2], GREEN[1]);

  // The paper door in the south wall: the white of the sheet, an ink line round it, and a strip of the sheet run in over the floor.
  const P = FUNGUS_DOOR, pz = -H + d + 0.04;
  draw(P.x, P.tall / 2, pz, P.wide, P.tall, 0.06, PAPER_WHITE, PAPER_SHADE, PAPER_WHITE);
  for (const side of [-1, 1]) draw(P.x + side * (P.wide / 2 + 0.07), P.tall / 2, pz, 0.14, P.tall + 0.14, 0.1, INK, INK, INK);
  draw(P.x, P.tall + 0.07, pz, P.wide + 0.28, 0.14, 0.1, INK, INK, INK);
  quad([P.x - P.wide / 2, 0.025, -H + d], [P.x - P.wide / 2 + 0.3, 0.025, -H + d + 1.5], [P.x + P.wide / 2 - 0.3, 0.025, -H + d + 1.5], [P.x + P.wide / 2, 0.025, -H + d], PAPER_WHITE);

  // The crate: olive, its sides hatched in black over pink stripes, and on its south face the white tag with its blue mark.
  const c = CRATE;
  draw(c.x, c.tall / 2, c.z, c.wide, c.tall, c.deep, OLIVE, OLIVE_DARK, OLIVE_TOP);
  for (let k = 0; k < 7; k++) {
    const x = c.x - c.wide / 2 + 0.35 + k * (c.wide - 0.7) / 6;
    draw(x, c.tall * 0.42, c.z - c.deep / 2 - 0.03, 0.26, c.tall * 0.7, 0.05, k % 2 ? STRIPE : INK, INK, STRIPE);
  }
  for (let k = 0; k < 5; k++) for (const side of [-1, 1])
    draw(c.x + side * (c.wide / 2 + 0.03), c.tall * 0.5, c.z - c.deep / 2 + 0.4 + k * (c.deep - 0.8) / 4, 0.05, c.tall * 0.8, 0.12, INK, INK, INK);
  draw(c.x + 1.2, 0.5, c.z - c.deep / 2 - 0.07, 0.7, 0.55, 0.04, WHITE, WHITE, WHITE);
  for (const [x, y, w, h] of [[-0.14, 0, 0.08, 0.36], [0.02, -0.14, 0.4, 0.08], [0.12, 0.06, 0.08, 0.22], [0.2, 0.14, 0.24, 0.08]])
    draw(c.x + 1.2 + x, 0.5 + y, c.z - c.deep / 2 - 0.1, w, h, 0.03, DISH_LEG, DISH_LEG, DISH_LEG);
  // What lies on it when the head is away: its print, a ring of the head's blue outline.
  for (let k = 0; k < 10; k++) {
    const a = k * Math.PI / 5;
    draw(c.x + Math.cos(a) * 1.2, c.tall + 0.03, c.z + Math.sin(a) * 1.0, 0.5, 0.06, 0.5, k % 2 ? 0x3c6ed0 : SKIN, 0x3c6ed0, k % 2 ? 0x3c6ed0 : SKIN);
  }

  // The pole: teal, a green ring round it every metre or so, a yellow tie near its foot.
  draw(POLE.x, POLE.tall / 2, POLE.z, 2 * POLE.r, POLE.tall, 2 * POLE.r, TEAL, TEAL_DARK, TEAL);
  for (let y = 0.9; y < POLE.tall; y += 1.15) draw(POLE.x, y, POLE.z, 2 * POLE.r + 0.14, 0.09, 2 * POLE.r + 0.14, RING, RING, RING);
  draw(POLE.x, 0.5, POLE.z, 2 * POLE.r + 0.3, 0.12, 2 * POLE.r + 0.3, OLIVE_TOP, OLIVE_DARK, OLIVE_TOP);

  // The scaffolds: four posts, rails, and a cross of braces to each stage.
  for (const s of SCAFFOLDS) {
    const r = s.wide / 2;
    for (const [sx, sz] of [[-1, -1], [1, -1], [-1, 1], [1, 1]]) draw(s.x + sx * r, s.tall / 2, s.z + sz * r, 0.2, s.tall, 0.2, BROWN, BROWN_DARK, BROWN_LIGHT);
    for (let y = 0.1; y <= s.tall; y += 1.8) {
      for (const side of [-1, 1]) {
        draw(s.x, y, s.z + side * r, s.wide, 0.14, 0.14, BROWN_LIGHT, BROWN_DARK, BROWN_LIGHT);
        draw(s.x + side * r, y, s.z, 0.14, 0.14, s.wide, BROWN_LIGHT, BROWN_DARK, BROWN_LIGHT);
      }
      if (y + 1.8 > s.tall) continue;
      for (const [sx, sz] of [[1, 0], [-1, 0], [0, 1], [0, -1]]) { // (a cross on each side: two thin faces, corner to corner)
        const px = s.x + sx * r, pz = s.z + sz * r, ax = sz ? r : 0, az = sx ? r : 0, w = 0.07;
        for (const flip of [-1, 1]) quad([px - ax, y + (flip > 0 ? 0 : 1.8), pz - az], [px - ax, y + (flip > 0 ? 0 : 1.8) + w, pz - az],
          [px + ax, y + (flip > 0 ? 1.8 : 0) + w, pz + az], [px + ax, y + (flip > 0 ? 1.8 : 0), pz + az], BROWN);
      }
    }
  }

  // The dish: an oval of pale blue in a teal rim, a dark slit down it with dots beside, facing the arrivals, on a stand of blue bars.
  const D = DISH, st = D.stand;
  draw(D.x, 0.15, D.z, st.wide, 0.3, st.deep, DISH_LEG, DISH_SLIT, DISH_LEG);
  for (let k = 0; k < 5; k++) draw(D.x - st.wide / 2 + 0.2 + k * (st.wide - 0.4) / 4, st.tall / 2, D.z, 0.14, st.tall, 0.14, DISH_LEG, DISH_SLIT, DISH_LEG);
  for (const side of [-1, 1]) draw(D.x + side * 1.5, st.tall - 0.3, D.z + 0.1, 0.5, 0.4, 0.4, ORANGE, 0xc8541a, ORANGE);
  const oval = (rx, ry, z, color, ox = 0) => {
    const at = (k) => [D.x + ox + Math.cos(k * Math.PI / 8) * rx, D.y + Math.sin(k * Math.PI / 8) * ry, z];
    for (let k = 0; k < 16; k++) mesh.tri([D.x + ox, D.y, z], at(k), at(k + 1), color);
  };
  oval(D.rx, D.ry, D.z, DISH_RIM);
  oval(D.rx, D.ry, D.z + 0.12, TEAL_DARK);
  oval(D.rx * 0.84, D.ry * 0.86, D.z - 0.03, DISH_IN);
  oval(D.rx * 0.2, D.ry * 0.62, D.z - 0.06, DISH_SLIT, -0.5);
  for (let k = 0; k < 6; k++) draw(D.x - 1.15, D.y - 1.5 + k * 0.6, D.z - 0.08, 0.12, 0.12, 0.04, k % 2 ? INK : BEAD, INK, INK);
  for (let k = 0; k < 9; k++) draw(D.x + D.rx + 0.14 + (k % 2) * 0.26, D.y - 1.2 + k * 0.3, D.z, 0.3, 0.06, 0.06, DISH_RIM, DISH_RIM, DISH_RIM); // (the spring at its edge)

  // The frames: two posts and a beam in dark purple, a yellow sign hung in each with an orange zigzag on it, and a moon on the middle one.
  for (const f of FRAMES) {
    for (const side of [-1, 1]) draw(f.x, f.tall / 2, f.z + side * f.wide / 2, f.post, f.tall, f.post, FRAME, FRAME_DARK, FRAME);
    draw(f.x, f.tall + f.post / 2, f.z, f.post, f.post, f.wide + f.post + 0.4, FRAME, FRAME_DARK, FRAME);
    draw(f.x, f.tall * 0.42, f.z, f.post * 0.7, f.post * 0.7, f.wide, FRAME_DARK, FRAME_DARK, FRAME);
    draw(f.x - 0.06, f.tall * 0.72, f.z, 0.1, 1.7, 2.3, SIGN, 0xc8ba24, SIGN);
    for (let k = 0; k < 5; k++) draw(f.x - 0.13, f.tall * 0.72 + (k % 2 ? 0.22 : -0.22), f.z - 0.8 + k * 0.4, 0.05, 0.6, 0.14, ORANGE, ORANGE, ORANGE);
    if (f.moon) for (let k = 0; k < 7; k++) { // (a crescent: short bars along an arc)
      const a = -1.2 + k * 0.4;
      draw(f.x - 0.3, f.tall * 0.24 + Math.sin(a) * 0.6, f.z + 0.5 - Math.cos(a) * 0.6, 0.12, 0.3 - Math.abs(k - 3) * 0.05, 0.3 - Math.abs(k - 3) * 0.05, MOON, 0xc8a818, MOON);
    }
  }

  // The snail: a purple mound, and on it a spiral of ochre beads, each ringed in yellow.
  const S = SNAIL;
  draw(S.x, S.tall / 2, S.z, S.wide, S.tall, S.deep, MOUND, MOUND_DARK, MOUND);
  draw(S.x + 0.3, S.tall + 0.25, S.z + 0.2, S.wide * 0.6, 0.5, S.deep * 0.6, MOUND, MOUND_DARK, PURPLE[1]);
  for (let k = 0; k < 11; k++) {
    const a = k * 0.72, r = 0.25 + k * 0.1, size = 0.3 + k * 0.035;
    const bx = S.x - 0.2 + Math.cos(a) * r, by = S.tall + 1.4 + Math.sin(a) * r;
    draw(bx, by, S.z - S.deep / 2 - 0.05, size + 0.1, size + 0.1, 0.08, BEAD_RIM, BEAD_RIM, BEAD_RIM);
    draw(bx, by, S.z - S.deep / 2 - 0.11, size, size, 0.08, BEAD, BEAD, BEAD);
  }
  draw(S.x - 0.2, S.tall + 0.5, S.z - S.deep / 2 - 0.02, 0.16, 1.0, 0.1, BEAD_RIM, BEAD, BEAD_RIM); // (the stem the spiral stands on)

  // The wedge: coral, low on its left and rising to the right, with the black spike beside it.
  const W = WEDGE, x0 = W.x - W.wide / 2, x1 = W.x + W.wide / 2, z0 = W.z - W.deep / 2, z1 = W.z + W.deep / 2;
  quad([x0, 0.02, z0], [x1, W.tall, z0], [x1, W.tall, z1], [x0, 0.02, z1], CORAL_TOP);
  mesh.tri([x0, 0.02, z0], [x1, 0.02, z0], [x1, W.tall, z0], CORAL);
  mesh.tri([x0, 0.02, z1], [x1, W.tall, z1], [x1, 0.02, z1], CORAL_DARK);
  quad([x1, 0.02, z0], [x1, 0.02, z1], [x1, W.tall, z1], [x1, W.tall, z0], CORAL_DARK);
  mesh.tri([x1 + 0.2, 0.02, z0 - 0.3], [x1 + 1.5, 0.02, z0 + 0.5], [x1 + 0.7, 2.4, z0], INK);
  mesh.tri([x1 + 0.2, 0.02, z0 - 0.3], [x1 + 0.7, 2.4, z0], [x1 + 0.5, 0.02, z0 + 0.9], 0x2a2434);

  // The mushrooms: a pale stalk that widens, a lilac cap flared open like a trumpet's bell, dark inside, spokes across it.
  for (const m of MUSHROOMS) {
    draw(m.x, m.tall / 2, m.z, 2 * m.r, m.tall, 2 * m.r, STALK, STALK_DARK, STALK);
    draw(m.x, m.tall - 0.3, m.z, 2 * m.r + 0.3, 0.5, 2 * m.r + 0.3, STALK, STALK_DARK, STALK);
    draw(m.x, m.tall + 0.12, m.z, 2 * m.cap, 0.24, 2 * m.cap, CAP, CAP_DARK, CAP);
    draw(m.x, m.tall + 0.26, m.z, 2 * m.cap - 0.36, 0.06, 2 * m.cap - 0.36, CAP_IN, CAP_IN, CAP_IN);
    for (const turn of [0, 1]) draw(m.x, m.tall + 0.3, m.z, turn ? 0.06 : 2 * m.cap - 0.4, 0.03, turn ? 2 * m.cap - 0.4 : 0.06, INK, INK, INK);
  }

  // The lamp: a white capsule on a post, two green beads in it, one over the other.
  const L = LAMP;
  draw(L.x, L.tall / 2, L.z, 2 * L.r, L.tall, 2 * L.r, STALK_DARK, INK, STALK);
  draw(L.x, L.tall + 0.75, L.z, 0.9, 1.6, 0.9, WHITE, 0xc8c8c0, WHITE);
  for (const y of [0.4, 1.1]) draw(L.x, L.tall + y, L.z - 0.42, 0.56, 0.56, 0.12, BEAD_GREEN, BEAD_GREEN_DARK, BEAD_GREEN);

  // The scribble in the near left corner: low arcs of blue and turquoise, a plant drawn in three strokes.
  for (let p = 0; p < 5; p++) {
    const px = -15 + hash2(p, 1, 23) * 6, pz = -15.5 + hash2(p, 2, 23) * 5, tall = 0.7 + hash2(p, 3, 23) * 0.9;
    for (let k = 0; k < 6; k++) {
      const a = k / 5 * Math.PI;
      draw(px + Math.cos(a) * tall * 0.8, 0.1 + Math.sin(a) * tall, pz, 0.34, 0.14, 0.14, p % 2 ? SCRIBBLE : SCRIBBLE_2, SCRIBBLE, p % 2 ? SCRIBBLE : SCRIBBLE_2);
    }
  }

  // And over the north wall, so it is seen from the arrivals: the two ringed eyes, as the picture has them, one over the other.
  for (const [y, rim] of [[T + 4.4, EYE_RED], [T + 6.5, 0x3c6ed0]]) {
    draw(-6, y, H - d / 2, 1.9, 1.9, d * 0.5, rim, rim, rim);
    draw(-6, y, H - d / 2 - 0.2, 1.35, 1.35, 0.12, EYE_YELLOW, EYE_YELLOW, EYE_YELLOW);
    draw(-6 + 0.2, y, H - d / 2 - 0.3, 0.5, 0.5, 0.1, INK, INK, INK);
  }
  draw(-6, T + 1.7, H - d / 2, 0.3, 3.4, 0.3, FRAME, FRAME_DARK, FRAME);
}
