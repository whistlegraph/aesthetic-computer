// 🌴 Jungle: a mission behind a door in the wall of the bowl (2026-12-19,
// @jeffrey: "we push the stone it stones open up and we have like 8 seconds
// to enter the doorway then it closes and we are teleported… go through
// enemies reach boss at end then return through the hole and pop through the
// door in rax bowl again"). The stone and the door it opens are
// jungle-door.mjs. Through it is `jungle`, a room of its own: one trail north
// through thicket, a gun at its start, a gate of stone posts before each
// stretch, and what lives in that stretch comes when a body passes the gate
// (match.mjs stepHeads). The ruin is at the far end, and the idol. When it
// falls the hole behind the ruin opens, and a body that goes down it comes
// out of the wall of the bowl. The arch behind the arrivals leads back too.
//
// This file is the room's key, measurements, solids and drawing, for the
// server and the page alike (as dive.mjs is the cliff's). It imports nothing.

export const JUNGLE_ROOM = 'jungle';
export const isJungleRoom = (room) => room === JUNGLE_ROOM;

// 📐 In the room's metres: the ground is y 0. The room's block is 64 m square
// and all of it thicket but the trail, 12 m wide, up its middle. North is +z.
// Bodies arrive at the south end with the arch home behind them.
const GATES = Object.freeze([-14, 0, 13]);
export const JUNGLE = Object.freeze({
  half: 32,
  trail: 6, // (half its width)
  thicket: Object.freeze({ deep: 1.3, tall: 3.4 }),
  // 🎯 The mission (match.mjs startMission): a stretch of trail to a wave, and the boss that closes the last.
  // (`gates`: the z a body passes to wake each wave. `ladder`: who comes in each, in order, and `boss`: who closes the last; all of them records in enemies.mjs JUNGLE_ENEMIES. `ahead`: they come from this far up the trail.)
  mission: Object.freeze({ name: 'jungle', waves: 3, boss: 'moss-idol', gates: GATES, ahead: 16, wide: 5,
    ladder: Object.freeze([['mosquito', 'mosquito', 'mosquito'], ['mosquito', 'macaw', 'mosquito', 'macaw'], ['macaw', 'beetle', 'mosquito', 'beetle', 'macaw']].map(Object.freeze)) }),
});

// 🚪 The arch home. `wide` and `tall` are the opening; `deep` is the stone's
// thickness; `out` is the way a body walks to go through (+1 north, -1 south).
const arch = (x, z, out, tall = 2.3) => Object.freeze({ x, z, out, wide: 1.5, tall, deep: 0.5, jamb: 0.34 });
export const JUNGLE_DOOR = arch(0, -29.4, -1); // at the trail's south end

// Whether a body (its eye at p) stands in an arch's opening.
export const inDoor = (door, p) => !!p && Math.abs(p.x - door.x) < door.wide / 2 - 0.1 &&
  Math.abs(p.z - door.z) < 0.3 && p.y > 0.4 && p.y < door.tall + 0.6;

// 🕳️ The hole behind the ruin: shut by a slab until the idol has fallen, and then the way out.
export const JUNGLE_HOLE = Object.freeze({ x: 0, z: 28.2, r: 1.3 });
export const inHole = (p) => !!p && Math.hypot(p.x - JUNGLE_HOLE.x, p.z - JUNGLE_HOLE.z) < JUNGLE_HOLE.r - 0.25;

// 🧍 Bodies arrive in rows north of the arch, facing north into the clearing.
export const jungleSpawn = (seat) => ({
  x: (seat % 2 ? 1 : -1) * (0.7 + Math.floor((seat % 8) / 2) * 1.2),
  z: -27 + Math.floor(seat / 8) * 1.1, yaw: 0,
});

// 🔫 The guns lent here, on the flagstones north of the arrivals (armory.mjs rackFor).
export const JUNGLE_GUNS = Object.freeze([-1.8, -0.6, 0.6, 1.8].map((x, i) => Object.freeze({ id: 'house-jungle-smg-' + i, x, z: -23.5 })));

const hash2 = (x, y, seed = 0) => {
  let n = Math.imul(x | 0, 374761393) ^ Math.imul(y | 0, 668265263) ^ Math.imul(seed | 0, 2147483647);
  n = Math.imul(n ^ (n >>> 13), 1274126177);
  return ((n ^ (n >>> 16)) >>> 0) / 4294967296;
};

// 🏛️ The ruin at the north end: a dais, and pillars round it, some of them broken.
const RUIN = Object.freeze({ x: 0, z: 22, wide: 7, deep: 5, rise: 0.3 });
const PILLARS = Object.freeze([[-3, 20, 3.6], [3, 20, 1.4], [-3, 24, 2.2], [3, 24, 3.6], [-4.6, 22, 0.9], [4.6, 22, 2.9]]
  .map(([x, z, tall]) => Object.freeze({ x, z, tall, r: 0.34 })));
// 🪨 Stones to stand behind, by turns left and right of the trail.
const STONES = Object.freeze([[-2.6, -17, 1.6, 1.1, 1.2], [2.8, -10, 1.3, 0.9, 1.5], [-3, -4, 1.2, 1.3, 1.0], [2.4, 3, 1.8, 1.0, 1.1], [-2.8, 9, 1.4, 1.2, 1.3], [3, 16, 1.2, 1.4, 1.2]]
  .map(([x, z, w, h, d]) => Object.freeze({ x, z, w, h, d })));
// 🚧 A pair of posts to a gate, at the trail's edges.
const POSTS = Object.freeze(GATES.flatMap((z) => [-1, 1].map((side) => Object.freeze({ x: side * 5.2, z, tall: 3, r: 0.3 }))));

// 🌳 The trees: down both sides of the trail, each shaken, some missing, and
// none on the ruin. The same every time, on the server and the page.
let grove = null;
export function jungleTrees() {
  if (grove) return grove;
  const list = [];
  for (let j = 0; j < 14; j++) for (const side of [-1, 1]) {
    if (hash2(j, side, 21) < 0.2) continue;
    const x = side * (3.6 + 1.6 * hash2(j, side, 22)), z = -26 + j * 3.6 + (hash2(j, side, 23) - 0.5) * 2;
    if (z < -21 && Math.abs(x) < 4.2) continue; // (the way in, and the guns)
    if (z > RUIN.z - RUIN.deep / 2 - 2) continue;
    if (STONES.some((s) => Math.hypot(s.x - x, s.z - z) < 1.8) || POSTS.some((q) => Math.hypot(q.x - x, q.z - z) < 1.4)) continue;
    list.push(Object.freeze({ x, z, r: 0.24 + 0.2 * hash2(j, side, 24), tall: 5 + 3.5 * hash2(j, side, 25), seed: list.length }));
  }
  return (grove = Object.freeze(list));
}

const box = (xMin, xMax, yMin, yMax, zMin, zMax, extra) => ({ type: 'box', xMin, xMax, yMin, yMax, zMin, zMax, ...extra });
const jambs = (d) => [-1, 1].map((side) => {
  const x = d.x + side * (d.wide / 2 + d.jamb / 2);
  return box(x - d.jamb / 2, x + d.jamb / 2, 0, d.tall + d.jamb, d.z - d.deep / 2, d.z + d.deep / 2, { jungle: 'arch' });
});

// 🧱 What a body meets here besides the room's block (world.mjs roofBoxes puts
// the block under these): the thicket round the edge, so nobody walks off it;
// the trunks; the stones; the ruin's dais (stood on) and pillars; the arch's jambs.
let solids = null;
export function jungleBoxes() {
  if (solids) return solids;
  const { half: h, thicket: T } = JUNGLE, list = [];
  const W = JUNGLE.trail;
  list.push(box(-h, h, 0, T.tall, h - T.deep, h, { jungle: 'thicket' }), box(-h, h, 0, T.tall, -h, -h + T.deep, { jungle: 'thicket' }));
  list.push(box(W, h, 0, T.tall, -h, h, { jungle: 'thicket' }), box(-h, -W, 0, T.tall, -h, h, { jungle: 'thicket' }));
  for (const q of POSTS) list.push(box(q.x - q.r, q.x + q.r, 0, q.tall, q.z - q.r, q.z + q.r, { jungle: 'post' }));
  for (const t of jungleTrees()) list.push(box(t.x - t.r, t.x + t.r, 0, t.tall, t.z - t.r, t.z + t.r, { jungle: 'trunk' }));
  for (const s of STONES) list.push(box(s.x - s.w / 2, s.x + s.w / 2, 0, s.h, s.z - s.d / 2, s.z + s.d / 2, { jungle: 'stone' }));
  list.push(box(RUIN.x - RUIN.wide / 2, RUIN.x + RUIN.wide / 2, 0, RUIN.rise, RUIN.z - RUIN.deep / 2, RUIN.z + RUIN.deep / 2, { stair: true, jungle: 'dais' }));
  for (const p of PILLARS) list.push(box(p.x - p.r, p.x + p.r, 0, p.tall, p.z - p.r, p.z + p.r, { jungle: 'pillar' }));
  list.push(...jambs(JUNGLE_DOOR));
  return (solids = Object.freeze(list.map(Object.freeze)));
}

// 🎨 The drawing (view.mjs). Flat colours, a shade to a face, as the rest of rax.
const STONE = 0x8c8a7a, STONE_DARK = 0x626052, STONE_TOP = 0xa3a08c, MOSS = 0x5f7d3f, MOSS_DARK = 0x45602c;
const BARK = 0x5c3f28, BARK_DARK = 0x3f2a1a, VINE = 0x4f8f2e, EARTH = 0x4a3a26, EARTH_DARK = 0x33271a, PATH = 0x7a6644;
const GRASS = [0x2f6b34, 0x357538, 0x2a6030, 0x3b7d3c, 0x316f3f];
const LEAVES = [[0x1f5a2a, 0x17431f, 0x2c7a36], [0x27682f, 0x1b4a22, 0x39903f], [0x1b5230, 0x133b22, 0x2a7444]];
const POOL_GLOW = 0x58d6e6;

// An arch: two jambs and a lintel of mossed stone, a sill, vines down one
// side, and in the opening a thin sheet of light the colour of where it leads.
function paintArch({ box: draw }, d, glow) {
  const { x, z, wide, tall, deep, jamb } = d;
  for (const side of [-1, 1]) {
    const jx = x + side * (wide / 2 + jamb / 2);
    draw(jx, (tall + jamb) / 2, z, jamb, tall + jamb, deep, STONE, STONE_DARK, STONE_TOP);
    draw(jx, 0.09, z, jamb + 0.16, 0.18, deep + 0.16, STONE_DARK, STONE_DARK, STONE);
  }
  draw(x, tall + jamb / 2, z, wide + 2 * jamb + 0.24, jamb, deep + 0.1, STONE, STONE_DARK, MOSS);
  draw(x, tall + jamb + 0.07, z, wide * 0.6, 0.14, deep * 0.7, MOSS, MOSS_DARK, MOSS);
  draw(x, 0.03, z, wide, 0.06, deep + 0.5, STONE_DARK, STONE_DARK, STONE_TOP);
  draw(x, tall / 2, z, wide, tall, 0.05, glow, glow, glow);
  for (let k = 0; k < 5; k++) { // (vines over the lintel and down the west jamb, to both faces)
    const long = 0.5 + 1.3 * hash2(k, 3, 31), vx = x - wide / 2 - jamb + 0.08 + k * 0.17;
    for (const face of [-1, 1]) draw(vx, tall + jamb - long / 2, z + face * (deep / 2 + 0.03), 0.07, long, 0.05, k % 2 ? VINE : MOSS, MOSS_DARK, VINE);
  }
}
// 🌴 The clearing: its earth and grass, the way in, the thicket, the trees, the stones, the ruin and the arch home.
export function paintJungle(mesh) {
  const { box: draw, quad } = mesh, { half: h, thicket: T } = JUNGLE;
  draw(0, -1.6, 0, 2 * h, 3, 2 * h, EARTH, EARTH_DARK, EARTH); // (the block of earth it all stands on, in place of a roof's slab)
  const step = 2, W = JUNGLE.trail;
  for (let x = -W - 2; x < W + 2; x += step) for (let z = -h; z < h; z += step) {
    const way = Math.abs(x + step / 2) < 1.6 + 0.6 * hash2(x, z, 2); // (trodden earth, the length of it)
    const color = way ? PATH : GRASS[Math.floor(hash2(x, z, 1) * GRASS.length)];
    quad([x, 0.01, z], [x, 0.01, z + step], [x + step, 0.01, z + step], [x + step, 0.01, z], color);
  }
  // Ferns: low crossed blades, scattered off the path.
  for (let k = 0; k < 110; k++) {
    const x = (hash2(k, 1, 41) - 0.5) * (2 * W - 1), z = (hash2(k, 2, 41) - 0.5) * (2 * h - 4);
    if (Math.abs(x) < 2) continue;
    const tall = 0.25 + 0.4 * hash2(k, 3, 41), wide = 0.5 + 0.5 * hash2(k, 4, 41), leaf = LEAVES[k % 3];
    draw(x, tall / 2, z, wide, tall, 0.05, leaf[2], leaf[1], leaf[2]);
    draw(x, tall / 2, z, 0.05, tall, wide, leaf[0], leaf[1], leaf[2]);
  }
  // The thicket: a hedge of stacked leaf down both sides and across both ends, taller and shorter by turns, and the mass of the forest behind it.
  for (let k = -h; k < h; k += 2) for (const side of [1, -1]) {
    const tall = T.tall + 1.6 * hash2(k, side, 51), leaf = LEAVES[Math.floor(hash2(k, side, 52) * 3)];
    draw(side * (W + 1), tall / 2, k + 1, 2, tall, 2, ...leaf);
    draw(side * (W + 0.6), tall + 0.4, k + 1, 1.6, 1.1, 1.6, leaf[2], leaf[0], leaf[2]);
    const far = LEAVES[Math.floor(hash2(k, side, 53) * 3)], back = T.tall + 2.5 + 3 * hash2(k, side, 54);
    draw(side * (W + 2 + (h - W - 2) / 2), back / 2, k + 1, h - W - 2, back, 2, far[1], far[1], far[0]);
  }
  for (let k = -W; k < W; k += 2) for (const side of [1, -1]) {
    const tall = T.tall + 1.6 * hash2(k, side, 55), leaf = LEAVES[Math.floor(hash2(k, side, 56) * 3)];
    draw(k + 1, tall / 2, side * (h - T.deep / 2), 2, tall, T.deep, ...leaf);
  }
  // The gates: two mossed posts and a vine slung between them.
  for (const q of POSTS) {
    draw(q.x, q.tall / 2, q.z, 2 * q.r, q.tall, 2 * q.r, STONE, STONE_DARK, MOSS);
    draw(q.x, q.tall + 0.12, q.z, 2 * q.r + 0.2, 0.24, 2 * q.r + 0.2, STONE_TOP, STONE_DARK, MOSS);
  }
  for (const z of GATES) for (let k = -5; k < 5; k++) {
    const sag = 0.5 * (1 - Math.abs(k + 0.5) / 5.5);
    draw(k + 0.5, 3 - sag * 1.2, z, 1.02, 0.07, 0.07, VINE, MOSS_DARK, VINE);
  }
  for (const t of jungleTrees()) {
    const leaf = LEAVES[t.seed % 3], wide = 2 * t.r;
    draw(t.x, t.tall / 2, t.z, wide, t.tall, wide, BARK, BARK_DARK, BARK);
    draw(t.x, 0.2, t.z, wide + 0.4, 0.4, wide + 0.4, BARK_DARK, BARK_DARK, BARK); // (its foot)
    // A crown in three tiers, each turned off the last by its own shake.
    for (let k = 0; k < 3; k++) {
      const span = (3.6 - k * 0.9) * (0.8 + 0.5 * hash2(t.seed, k, 61));
      const ox = (hash2(t.seed, k, 62) - 0.5) * 1.2, oz = (hash2(t.seed, k, 63) - 0.5) * 1.2;
      draw(t.x + ox, t.tall - 0.6 + k * 0.9, t.z + oz, span, 1.0, span, ...leaf);
    }
    // Vines let down from the crown.
    for (let k = 0; k < 3; k++) {
      const a = hash2(t.seed, k, 64) * Math.PI * 2, far = 0.9 + 0.7 * hash2(t.seed, k, 65), long = 1.2 + 2.4 * hash2(t.seed, k, 66);
      draw(t.x + Math.cos(a) * far, t.tall - 0.9 - long / 2, t.z + Math.sin(a) * far, 0.06, long, 0.06, VINE, MOSS_DARK, VINE);
    }
  }
  for (const s of STONES) {
    draw(s.x, s.h / 2, s.z, s.w, s.h, s.d, STONE, STONE_DARK, MOSS);
    draw(s.x + s.w * 0.3, s.h * 0.3, s.z + s.d * 0.45, s.w * 0.5, s.h * 0.6, 0.2, STONE_DARK, STONE_DARK, STONE_TOP);
  }
  draw(RUIN.x, RUIN.rise / 2, RUIN.z, RUIN.wide, RUIN.rise, RUIN.deep, STONE, STONE_DARK, STONE_TOP);
  draw(RUIN.x, RUIN.rise + 0.02, RUIN.z, RUIN.wide * 0.5, 0.04, RUIN.deep * 0.5, MOSS, MOSS_DARK, MOSS);
  for (const p of PILLARS) {
    draw(p.x, p.tall / 2, p.z, 2 * p.r, p.tall, 2 * p.r, STONE, STONE_DARK, p.tall < 3 ? MOSS : STONE_TOP);
    draw(p.x, 0.12, p.z, 2 * p.r + 0.24, 0.24, 2 * p.r + 0.24, STONE_DARK, STONE_DARK, STONE);
    if (p.tall >= 3) draw(p.x, p.tall + 0.1, p.z, 2 * p.r + 0.3, 0.2, 2 * p.r + 0.3, STONE_TOP, STONE_DARK, MOSS);
  }
  // The flagstones the guns lie on.
  for (const g of JUNGLE_GUNS) draw(g.x, 0.03, g.z, 0.9, 0.06, 0.9, STONE, STONE_DARK, STONE_TOP);
  paintArch(mesh, JUNGLE_DOOR, POOL_GLOW);
  // The hole's kerb, behind the ruin.
  for (let k = 0; k < 10; k++) {
    const a = (k / 10) * Math.PI * 2;
    draw(JUNGLE_HOLE.x + Math.cos(a) * (JUNGLE_HOLE.r + 0.2), 0.12, JUNGLE_HOLE.z + Math.sin(a) * (JUNGLE_HOLE.r + 0.2), 0.6, 0.24, 0.6, k % 3 ? STONE : STONE_DARK, STONE_DARK, k % 2 ? MOSS : STONE_TOP);
  }
}

// 🕳️ The hole, shut (a slab over it) and open (dark, with the pool's light at the bottom of it).
export function paintHole(open) {
  return ({ box: draw }) => {
    const { x, z, r } = JUNGLE_HOLE;
    if (!open) { draw(x, 0.1, z, 2 * r, 0.2, 2 * r, STONE, STONE_DARK, STONE_TOP); draw(x, 0.21, z, r, 0.03, r, MOSS, MOSS_DARK, MOSS); return; }
    draw(x, 0.02, z, 2 * r, 0.03, 2 * r, 0x06100c, 0x06100c, 0x06100c);
    draw(x, 0.04, z, r, 0.03, r, POOL_GLOW, POOL_GLOW, POOL_GLOW);
  };
}
