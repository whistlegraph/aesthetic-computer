// 🔔 Laklok in rax: the Laer Klokken chat ("learn the clock": the `laklok`
// piece, laklok.com) as a place, the top of a clock tower. It is a partition
// (partitions.mjs): a cube of the lattice that is a room of its own, `4,0,0`,
// the first cube of the neighbourhood east of the origin's, reached by its
// numbers (`rax.ac/~4,0,0`) or its words (`rax.ac/~laklok`, `~laer-klokken`,
// `~klokken`). Bodies arrive on the tower's top, in the belfry: the deck is
// the room's block (16 m square, the tower under it as under any room made
// by name), four pillars at its corners carry the clock's housing over it,
// with a dial on each side, and a spire over that.
// A bell hangs in the middle. Whoever goes over the rail falls and is stood
// on the top again. It is the structure only, for now: the dials have their
// marks and no hands, and nothing of the chat is shown here.
//
// This file is the room's key, measurements, solids and drawing, for the
// server and the page alike.

import { partition } from './partitions.mjs';

const PART = partition('laklok');
export const LAKLOK = PART.key; // the room's key is its cube's: `c0x4y0z0`
export const LAKLOK_CUBE = PART.cube, LAKLOK_WORDS = PART.words, LAKLOK_ADDRESS = PART.address;

// 🧍 Bodies arrive on the tower's top, in rows south of the bell, facing north: the first in the middle, the next to either side of it.
export const laklokSpawn = (seat) => ({ x: (seat % 2 ? 1 : -1) * (0.55 + Math.floor((seat % 8) / 2) * 1.1), z: -2.2 - Math.floor(seat / 8) * 1.2, yaw: 0 });

// 🏛️ The belfry, in the room's metres (the deck's top is y 0). Pillars at
// the corners, a rail between them, the housing over them, the spire's
// steps over that. The pillars, the rail and the housing are solid.
export const BELFRY = Object.freeze({
  half: 8, // the deck: the room's block
  pillar: { at: 7.3, wide: 1, tall: 7 },
  rail: { at: 7.65, thick: 0.3, tall: 0.8 },
  housing: { half: 8, y0: 7, y1: 12 },
  spire: [[7, 1.3], [5.6, 1.3], [4.2, 1.4], [2.8, 1.5], [1.5, 1.7], [0.6, 2]], // [half-width, height] of each step up
  mast: 2.4,
  bell: { y: 5.5, wide: 1.5, tall: 1.5 },
});
// 🕰️ The dials: one on each side of the housing, drawn on it. `side` is the
// axis the dial faces along, `sign` which way.
const H = BELFRY.housing;
export const LAKLOK_DIALS = Object.freeze([['z', -1], ['x', -1], ['z', 1], ['x', 1]].map(([side, sign]) => Object.freeze({ side, sign, y: (H.y0 + H.y1) / 2, across: 4.4 })));

// 🧱 What a body meets on the deck, besides the deck (world.mjs roofBoxes):
// the same list on the server and on every page.
const solid = (xMin, xMax, yMin, yMax, zMin, zMax, belfry) => ({ type: 'box', xMin, xMax, yMin, yMax, zMin, zMax, belfry });
let boxes = null;
export function laklokBoxes() {
  if (boxes) return boxes;
  const { pillar: P, rail: R, housing: G } = BELFRY, list = [];
  for (const sx of [-1, 1]) for (const sz of [-1, 1])
    list.push(solid(sx * P.at - P.wide / 2, sx * P.at + P.wide / 2, 0, P.tall, sz * P.at - P.wide / 2, sz * P.at + P.wide / 2, 'pillar'));
  const run = P.at - P.wide / 2; // a rail runs from pillar to pillar
  for (const s of [-1, 1]) {
    list.push(solid(-run, run, 0, R.tall, s * R.at - R.thick / 2, s * R.at + R.thick / 2, 'rail'));
    list.push(solid(s * R.at - R.thick / 2, s * R.at + R.thick / 2, 0, R.tall, -run, run, 'rail'));
  }
  list.push(solid(-G.half, G.half, G.y0, G.y1, -G.half, G.half, 'housing'));
  return (boxes = Object.freeze(list.map(Object.freeze)));
}

// 🎨 The belfry as it is drawn (view.mjs, over the room's own roof and
// tower): `box(cx, cy, cz, w, h, d, sides, darker sides, top)`.
const STONE = 0xb9ae98, STONE_DARK = 0x8f8572, STONE_LIT = 0xd6ccb6, COPPER = 0x4f9a86, COPPER_DARK = 0x3a7566, COPPER_LIT = 0x6fbfa8, BRONZE = 0xb8862b, BRONZE_DARK = 0x7d5a1a, TIMBER = 0x4a3526, DIAL = 0xf3ecd8, INK = 0x2a2118;
export function paintLaklok({ box }) {
  const { pillar: P, rail: R, housing: G, spire, mast, bell: B } = BELFRY;
  const stand = (b, color, dark, top = color) => box((b.xMin + b.xMax) / 2, (b.yMin + b.yMax) / 2, (b.zMin + b.zMax) / 2, b.xMax - b.xMin, b.yMax - b.yMin, b.zMax - b.zMin, color, dark, top);
  for (const b of laklokBoxes()) {
    if (b.belfry === 'pillar') {
      stand(b, STONE, STONE_DARK, STONE_LIT);
      // (a foot and a head to each pillar)
      const cx = (b.xMin + b.xMax) / 2, cz = (b.zMin + b.zMax) / 2;
      box(cx, 0.2, cz, P.wide + 0.3, 0.4, P.wide + 0.3, STONE_LIT, STONE, STONE_LIT);
      box(cx, P.tall - 0.25, cz, P.wide + 0.3, 0.5, P.wide + 0.3, STONE_LIT, STONE, STONE_LIT);
    } else if (b.belfry === 'rail') {
      // (a rail is a coping on balusters: the solid is the whole of it)
      const along = b.xMax - b.xMin > b.zMax - b.zMin, mid = along ? (b.zMin + b.zMax) / 2 : (b.xMin + b.xMax) / 2;
      const from = along ? b.xMin : b.zMin, to = along ? b.xMax : b.zMax;
      if (along) box((from + to) / 2, R.tall - 0.07, mid, to - from, 0.14, R.thick + 0.1, STONE_LIT, STONE, STONE_LIT);
      else box(mid, R.tall - 0.07, (from + to) / 2, R.thick + 0.1, 0.14, to - from, STONE_LIT, STONE, STONE_LIT);
      for (let at = from + 0.3; at < to; at += 0.6)
        box(along ? at : mid, (R.tall - 0.14) / 2, along ? mid : at, 0.16, R.tall - 0.14, 0.16, STONE, STONE_DARK);
    } else stand(b, STONE, STONE_DARK, COPPER_DARK); // the housing
  }
  // A cornice under the housing and over it, and a dial on each side: a bronze frame, a pale face, twelve marks.
  box(0, G.y0 + 0.15, 0, G.half * 2 + 0.5, 0.3, G.half * 2 + 0.5, STONE_LIT, STONE, STONE_LIT);
  box(0, G.y1 - 0.15, 0, G.half * 2 + 0.5, 0.3, G.half * 2 + 0.5, STONE_LIT, STONE, COPPER_DARK);
  for (const d of LAKLOK_DIALS) {
    // (a plate on the housing: `out` metres proud of it, `u` along the wall, `v` up)
    const plate = (out, u, v, w, h, thick, color, dark = color) => {
      const at = d.sign * (G.half + out);
      if (d.side === 'x') box(at, d.y + v, u, thick, h, w, color, dark, color); else box(u, d.y + v, at, w, h, thick, color, dark, color);
    };
    plate(0.03, 0, 0, d.across + 0.5, d.across + 0.5, 0.06, BRONZE, BRONZE_DARK);
    plate(0.07, 0, 0, d.across, d.across, 0.06, DIAL);
    for (let k = 0; k < 12; k++) {
      const a = (k / 12) * 2 * Math.PI, r = d.across / 2 - 0.4, size = k % 3 ? 0.16 : 0.3;
      plate(0.1, Math.sin(a) * r, Math.cos(a) * r, size, size, 0.04, INK);
    }
    plate(0.1, 0, 0, 0.26, 0.26, 0.04, INK);
  }
  // The spire: copper steps, a mast, a ball.
  let y = G.y1;
  for (const [half, tall] of spire) { box(0, y + tall / 2, 0, half * 2, tall, half * 2, COPPER, COPPER_DARK, COPPER_LIT); y += tall; }
  box(0, y + mast / 2, 0, 0.14, mast, 0.14, BRONZE_DARK, BRONZE_DARK);
  box(0, y + mast + 0.2, 0, 0.5, 0.5, 0.5, BRONZE, BRONZE_DARK, BRONZE);
  // The bell: a beam across under the housing, a yoke, the bell in three rings, its clapper.
  box(0, G.y0 - 0.2, 0, G.half * 2 - 1.2, 0.4, 0.4, TIMBER, TIMBER, TIMBER);
  box(0, B.y + B.tall / 2 + 0.35, 0, 0.3, G.y0 - 0.4 - (B.y + B.tall / 2), 0.3, TIMBER, TIMBER);
  box(0, B.y + B.tall * 0.3, 0, B.wide * 0.55, B.tall * 0.4, B.wide * 0.55, BRONZE, BRONZE_DARK, BRONZE);
  box(0, B.y - B.tall * 0.1, 0, B.wide * 0.8, B.tall * 0.4, B.wide * 0.8, BRONZE, BRONZE_DARK, BRONZE);
  box(0, B.y - B.tall * 0.42, 0, B.wide, B.tall * 0.24, B.wide, BRONZE, BRONZE_DARK, BRONZE);
  box(0, B.y - B.tall * 0.62, 0, 0.2, 0.3, 0.2, BRONZE_DARK, BRONZE_DARK);
}
