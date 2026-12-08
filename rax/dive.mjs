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
  far: 24, // the basin's north wall (z): past the room's block, so a forty-metre fall with a run at it lands in water and not on a wall (below y 0 the basin's walls are the only ones)
  top: 0.4, // the ledge's walkable top is this thick: under it the face is a wall
  // (Way down, @jeffrey 2026-12-08: "can the cliff / water be wayyyyy higher": forty metres, a dam's height.)
  water: Object.freeze({ water: true, level: -40, bottom: -47 }),
  steps: Object.freeze({ wide: 1.3, rise: 0.3, run: 0.24, rail: 0.9 }),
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
  const { half: h, lip, far, top, water: W, steps: S } = CLIFF, deep = W.bottom;
  const list = [W];
  list.push(box(-h, h, -top, 0, -h, lip, { platform: true, dive: 'ledge' }));
  list.push(box(-h, h, deep, -top - 0.05, -h, lip, { dive: 'face' }));
  list.push(box(-h - 1, -h, deep, 0, -h, far, { dive: 'wall' }), box(h, h + 1, deep, 0, -h, far, { dive: 'wall' }));
  list.push(box(-h, h, deep, 0, far, far + 1, { dive: 'wall' }));
  // The steps: switchback flights down the cliff's face, under the ledge and behind whoever leaps (a body flies out a dozen metres; one that only steps off lands on the top flight). A landing level with the ledge at the east end, a flight west along the face, a landing, a flight back east beside it, and so on down, the last steps under the water.
  const w = S.wide, A = [lip, lip + w], B = [lip + w, lip + 2 * w];
  const flights = [{ from: h - w, to: -h + w, across: A }, { from: -h + w, to: h - w, across: B }, { from: h - w, to: -h + w, across: A }];
  const corners = [[-h, -h + w, lip, lip + 2 * w], [h - w, h, lip, lip + 2 * w]]; // (x0, x1, z0, z1)
  const count = Math.ceil((-W.level + 1.5) / S.rise), run = S.run;
  const tread = (x0, x1, z0, z1, t) => list.push(box(x0, x1, t - 0.14, t, z0, z1, { stair: true, dive: 'step' }));
  const rail = (x0, x1, z, t) => list.push(box(x0, x1, t, t + S.rail, z - 0.03, z + 0.03, { dive: 'rail' }));
  tread(h - w, h, ...A, 0);
  rail(h - w, h, A[1], 0);
  let k = 0;
  flights.forEach((f, i) => {
    const way = Math.sign(f.to - f.from), n = Math.round(Math.abs(f.to - f.from) / run);
    for (let j = 0; j < n && k < count; j++, k++) {
      const a = f.from + way * j * run, b = a + way * run;
      const x0 = Math.min(a, b), x1 = Math.max(a, b), t = -(k + 1) * S.rise;
      tread(x0, x1, ...f.across, t);
      // A rail on each open side of the flight (the face is the inner one's other side): nobody walks off a stair a dozen metres over the next.
      for (const z of f.across === A ? [A[1]] : B) rail(x0, x1, z, t);
    }
    if (corners[i] && k < count) { // (a landing at the turn, level with the step before it, railed on its open side)
      const [x0, x1, , z1] = corners[i];
      tread(...corners[i], -k * S.rise);
      rail(x0, x1, z1, -k * S.rise);
    }
  });
  return (boxes = Object.freeze(list.map(Object.freeze)));
}

// 🎨 The cliff as it is drawn (view.mjs): `box(cx, cy, cz, w, h, d, sides, darker sides, top)`, `quad(a, b, c, d, color)`.
const ROCK = 0xc9c2b4, ROCK_DARK = 0x9c9586, ROCK_LIT = 0xe4ded0, CONCRETE = 0xb8b2a3, CONCRETE_DARK = 0x8e897c, STAIN = 0x6f6b60,
  RAIL = 0xd9a441, RAIL_DARK = 0x9c7424, WATER = 0x1f4a55, WATER_DEEP = 0x123038, GLINT = 0x3d7480, MARK = 0x2c3440, BUOY = 0xd94a3a, BUOY_LIT = 0xf2efe6;
export function paintDive({ box: draw, quad }) {
  const stand = (b, color, dark, top = color) => draw((b.xMin + b.xMax) / 2, (b.yMin + b.yMax) / 2, (b.zMin + b.zMax) / 2, b.xMax - b.xMin, b.yMax - b.yMin, b.zMax - b.zMin, color, dark, top);
  const { half: h, lip, far, water: W } = CLIFF;
  for (const b of diveBoxes()) {
    if (b.water) continue;
    if (b.dive === 'ledge') stand(b, ROCK, ROCK_DARK, ROCK_LIT);
    else if (b.dive === 'face') stand(b, ROCK_DARK, STAIN);
    else if (b.dive === 'wall') stand(b, CONCRETE, CONCRETE_DARK);
    else if (b.dive === 'step') stand(b, CONCRETE, CONCRETE_DARK, ROCK_LIT);
    else if (b.dive === 'rail') stand(b, RAIL, RAIL_DARK);
  }
  // A few rocks on the ledge, and a lip of rock out over the edge to leap from.
  draw(-5.4, 0.35, -7.1, 1.6, 0.7, 1.2, ROCK, ROCK_DARK, ROCK_LIT);
  draw(5.2, 0.22, -7.4, 1.1, 0.44, 0.9, ROCK, ROCK_DARK, ROCK_LIT);
  draw(-1.2, -0.2, lip + 0.35, 2.6, 0.4, 0.7, ROCK, ROCK_DARK, ROCK_LIT);
  // The basin walls stand above the ledge too, as the dam does: the room's own walls, drawn.
  for (const [cx, cz, w, d] of [[-h - 0.5, (far - h) / 2, 1, far + h], [h + 0.5, (far - h) / 2, 1, far + h], [0, far + 0.5, h * 2 + 2, 1]])
    draw(cx, 3, cz, w, 6, d, CONCRETE, CONCRETE_DARK, CONCRETE);
  // Gauge marks down the far wall, and a ring buoy sign on each side wall, as on the dam.
  for (let y = 4; y > W.level; y -= 2.5) draw(-2.5 + (y % 5 ? 0.6 : 0), y, far - 0.02, 0.5, 1.1, 0.04, MARK);
  for (const sx of [-1, 1]) {
    draw(sx * (h - 0.02), -3, 6, 0.04, 0.9, 0.9, BUOY_LIT);
    draw(sx * (h - 0.04), -3, 6, 0.04, 0.5, 0.5, BUOY);
  }
  // Damp stains where the water has stood higher.
  for (const sx of [-1, 1]) draw(sx * (h - 0.01), W.level + 1.2, (lip + far) / 2, 0.02, 2.4, far - lip - 0.1, STAIN);
  draw(0, W.level + 1.2, far - 0.01, 15.9, 2.4, 0.02, STAIN);
  // The water: dark, a tile at a time, with glints; and under it, deeper still.
  const y = W.level, step = 2;
  for (let x = -h; x < h; x += step) for (let z = lip; z < far; z += step) {
    const shade = (x / step + z / step) % 2 ? WATER : 0x22505c;
    quad([x, y, z], [x, y, z + step], [x + step, y, z + step], [x + step, y, z], shade);
  }
  for (let i = 0; i < 30; i++) {
    const x = -h + 1 + ((i * 5.3) % (2 * h - 2)), z = lip + 1 + ((i * 3.7) % (far - lip - 2));
    quad([x, y + 0.02, z], [x + 0.25, y + 0.02, z + 0.08], [x + 1, y + 0.02, z + 0.04], [x + 0.7, y + 0.02, z], GLINT);
  }
  quad([-h, W.bottom, lip], [-h, W.bottom, far], [h, W.bottom, far], [h, W.bottom, lip], WATER_DEEP);
}
