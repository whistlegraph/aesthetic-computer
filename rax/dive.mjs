// 🤿 Dive: a cliff over deep water, to leap from (2026-12-08, @jeffrey, after
// clips of a kid backflipping off a rock into a dam's basin: "the jump / leap
// down a cliff into a dive into water … partition a space in rax by the
// origin with a big cliff so we can try this"). It is a partition
// (partitions.mjs): a cube of the lattice that is a room of its own, `-4,0,0`,
// the first cube of the neighbourhood west of the origin's (laklok is east),
// reached by its numbers (`rax.ac/~-4,0,0`) or its words (`~dive`, `~cliff`).
//
// Bodies arrive on a rock ledge along the south side, facing north over the
// edge. Under it is a basin walled in concrete, its water DROP metres down and
// deep enough to go into head first. A body in the water swims as in the
// inner sea (basement.mjs floatInPool, world.mjs: any water among a room's
// solids). Steps cut into the east wall climb from under the water back to
// the ledge.
//
// This file is the room's key, measurements, solids and drawing, for the
// server and the page alike.

import { partition } from './partitions.mjs';

const PART = partition('dive');
export const DIVE_ROOM = PART.key; // `c0xm4y0z0`
export const DIVE_CUBE = PART.cube, DIVE_WORDS = PART.words, DIVE_ADDRESS = PART.address;

// 📐 In the room's metres: the ledge's top is y 0, the room's block is 16 m
// square (x and z from -8 to 8). The ledge runs along the south side to LIP;
// north of it, the basin.
export const CLIFF = Object.freeze({
  half: 8,
  lip: -4, // the ledge's north edge (z)
  top: 0.4, // the ledge's walkable top is this thick: under it the face is a wall
  water: Object.freeze({ water: true, level: -15, bottom: -21 }),
  steps: Object.freeze({ x0: 6.6, x1: 8, rise: 0.3, run: 0.2, landing: 1 }),
});
export const DIVE_WATER = CLIFF.water;

// 🧍 Bodies arrive on the ledge in rows, facing north over the edge: the first in the middle, the next to either side.
export const diveSpawn = (seat) => ({ x: (seat % 2 ? 1 : -1) * (0.6 + Math.floor((seat % 8) / 2) * 1.2), z: -6.2 - Math.floor(seat / 8) * 1.1, yaw: 0 });

const box = (xMin, xMax, yMin, yMax, zMin, zMax, extra) => ({ type: 'box', xMin, xMax, yMin, yMax, zMin, zMax, ...extra });
let boxes = null;
// 🧱 What a body meets (world.mjs roofBoxes): the water, the ledge's top (a
// platform: stood on), the cliff's face under it and the basin's four walls
// (solid), and the steps (stood on). The room's own walls stand from y 0 up.
export function diveBoxes() {
  if (boxes) return boxes;
  const { half: h, lip, top, water: W, steps: S } = CLIFF, deep = W.bottom;
  const list = [W];
  list.push(box(-h, h, -top, 0, -h, lip, { platform: true, dive: 'ledge' }));
  list.push(box(-h, h, deep, -top - 0.05, -h, lip, { dive: 'face' }));
  list.push(box(-h - 1, -h, deep, 0, -h, h, { dive: 'wall' }), box(h, h + 1, deep, 0, -h, h, { dive: 'wall' }));
  list.push(box(-h, h, deep, 0, h, h + 1, { dive: 'wall' }));
  // The steps: a landing level with the ledge (so the last step up is onto flat ground, over the face's top), then north along the east wall, each one a rise lower, down under the water.
  list.push(box(S.x0, S.x1, -0.14, 0, lip, lip + S.landing, { stair: true, dive: 'step' }));
  const count = Math.ceil((-W.level + 1.5) / S.rise);
  for (let k = 0; k < count; k++) {
    const z0 = lip + S.landing + k * S.run, t = -(k + 1) * S.rise;
    if (z0 + S.run > h) break;
    list.push(box(S.x0, S.x1, t - 0.14, t, z0, z0 + S.run, { stair: true, dive: 'step' }));
  }
  return (boxes = Object.freeze(list.map(Object.freeze)));
}

// 🎨 The cliff as it is drawn (view.mjs): `box(cx, cy, cz, w, h, d, sides, darker sides, top)`, `quad(a, b, c, d, color)`.
const ROCK = 0xc9c2b4, ROCK_DARK = 0x9c9586, ROCK_LIT = 0xe4ded0, CONCRETE = 0xb8b2a3, CONCRETE_DARK = 0x8e897c, STAIN = 0x6f6b60,
  WATER = 0x1f4a55, WATER_DEEP = 0x123038, GLINT = 0x3d7480, MARK = 0x2c3440, BUOY = 0xd94a3a, BUOY_LIT = 0xf2efe6;
export function paintDive({ box: draw, quad }) {
  const stand = (b, color, dark, top = color) => draw((b.xMin + b.xMax) / 2, (b.yMin + b.yMax) / 2, (b.zMin + b.zMax) / 2, b.xMax - b.xMin, b.yMax - b.yMin, b.zMax - b.zMin, color, dark, top);
  const { half: h, lip, water: W } = CLIFF;
  for (const b of diveBoxes()) {
    if (b.water) continue;
    if (b.dive === 'ledge') stand(b, ROCK, ROCK_DARK, ROCK_LIT);
    else if (b.dive === 'face') stand(b, ROCK_DARK, STAIN);
    else if (b.dive === 'wall') stand(b, CONCRETE, CONCRETE_DARK);
    else if (b.dive === 'step') stand(b, CONCRETE, CONCRETE_DARK, ROCK_LIT);
  }
  // A few rocks on the ledge, and a lip of rock out over the edge to leap from.
  draw(-5.4, 0.35, -7.1, 1.6, 0.7, 1.2, ROCK, ROCK_DARK, ROCK_LIT);
  draw(5.2, 0.22, -7.4, 1.1, 0.44, 0.9, ROCK, ROCK_DARK, ROCK_LIT);
  draw(-1.2, -0.2, lip + 0.35, 2.6, 0.4, 0.7, ROCK, ROCK_DARK, ROCK_LIT);
  // The basin walls stand above the ledge too, as the dam does: the room's own walls, drawn.
  for (const [cx, cz, w, d] of [[-h - 0.5, 0, 1, h * 2], [h + 0.5, 0, 1, h * 2], [0, h + 0.5, h * 2 + 2, 1]])
    draw(cx, 3, cz, w, 6, d, CONCRETE, CONCRETE_DARK, CONCRETE);
  // Gauge marks down the far wall, and a ring buoy sign on each side wall, as on the dam.
  for (let y = 4; y > W.level; y -= 2.5) draw(-2.5 + (y % 5 ? 0.6 : 0), y, h - 0.02, 0.5, 1.1, 0.04, MARK);
  for (const sx of [-1, 1]) {
    draw(sx * (h - 0.02), -3, 2, 0.04, 0.9, 0.9, BUOY_LIT);
    draw(sx * (h - 0.04), -3, 2, 0.04, 0.5, 0.5, BUOY);
  }
  // Damp stains where the water has stood higher.
  for (const sx of [-1, 1]) draw(sx * (h - 0.01), W.level + 1.2, 1, 0.02, 2.4, 13, STAIN);
  draw(0, W.level + 1.2, h - 0.01, 15.9, 2.4, 0.02, STAIN);
  // The water: dark, a tile at a time, with glints; and under it, deeper still.
  const y = W.level, step = 2;
  for (let x = -h; x < h; x += step) for (let z = lip; z < h; z += step) {
    const shade = (x / step + z / step) % 2 ? WATER : 0x22505c;
    quad([x, y, z], [x, y, z + step], [x + step, y, z + step], [x + step, y, z], shade);
  }
  for (let i = 0; i < 14; i++) {
    const x = -h + 1 + ((i * 5.3) % (2 * h - 2)), z = lip + 1 + ((i * 3.7) % (h - lip - 2));
    quad([x, y + 0.02, z], [x + 0.25, y + 0.02, z + 0.08], [x + 1, y + 0.02, z + 0.04], [x + 0.7, y + 0.02, z], GLINT);
  }
  quad([-h, W.bottom, lip], [-h, W.bottom, h], [h, W.bottom, h], [h, W.bottom, lip], WATER_DEEP);
}
