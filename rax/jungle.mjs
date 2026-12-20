// 🌴 Jungle: a mission behind a door in the pool (2026-12-19, @jeffrey: "a rax
// scheme that makes like a doorway in the pool and you walk through and then
// you go into a jungle mission"). A stone arch stands on the bowl's court,
// against the north bank. A body that walks through it is in `jungle`, a room
// of its own: a clearing walled by thicket, trees to fight among, a ruin at
// the far end. Take a gun from the flagstones and the heads come in waves
// (match.mjs stepHeads); the boss that closes the last wave ends the mission.
// The arch behind the arrivals leads back to the pool, at any time.
//
// This file is the room's key, measurements, solids and drawing, for the
// server and the page alike (as dive.mjs is the cliff's). It imports nothing.

export const JUNGLE_ROOM = 'jungle';
export const isJungleRoom = (room) => room === JUNGLE_ROOM;

// 📐 In the room's metres: the ground is y 0 and the clearing is 32 m square.
// North is +z. Bodies arrive at the south end with the arch home behind them.
export const JUNGLE = Object.freeze({
  half: 16,
  thicket: Object.freeze({ deep: 1.3, tall: 3.4 }),
  // 🎯 The mission (match.mjs startMission): this many waves, and the boss that closes the last of them.
  // (`ladder`: who comes in each wave, in order, and `boss`: who closes the last; all of them records in enemies.mjs JUNGLE_ENEMIES. `again`: seconds after it is cleared before it may be run again.)
  mission: Object.freeze({ name: 'jungle', waves: 3, again: 12, boss: 'moss-idol',
    ladder: Object.freeze([['mosquito', 'mosquito'], ['mosquito', 'macaw', 'mosquito', 'macaw'], ['macaw', 'mosquito', 'beetle', 'macaw', 'mosquito', 'beetle']].map(Object.freeze)) }),
});

// 🚪 The two arches. `wide` and `tall` are the opening; `deep` is the stone's
// thickness; `out` is the way a body walks to go through (+1 north, -1 south).
const arch = (x, z, out, tall = 2.3) => Object.freeze({ x, z, out, wide: 1.5, tall, deep: 0.5, jamb: 0.34 });
// (The pool's is the taller: the bowl fills with water, and a body swimming at the top of it goes through under the lintel too.)
export const POOL_DOOR = arch(0, 9.5, 1, 3.1); // on the bowl's court (skate-bowl.mjs BOWL_COURT is 10.3), at the foot of the north bank
export const JUNGLE_DOOR = arch(0, -13.4, -1); // at the clearing's south end

// Whether a body (its eye at p) stands in an arch's opening.
export const inDoor = (door, p) => !!p && Math.abs(p.x - door.x) < door.wide / 2 - 0.1 &&
  Math.abs(p.z - door.z) < 0.3 && p.y > 0.4 && p.y < door.tall + 0.6;

// 🧍 Bodies arrive in rows north of the arch, facing north into the clearing.
export const jungleSpawn = (seat) => ({
  x: (seat % 2 ? 1 : -1) * (0.7 + Math.floor((seat % 8) / 2) * 1.2),
  z: -11 + Math.floor(seat / 8) * 1.1, yaw: 0,
});

// 🔫 The guns lent here, on the flagstones north of the arrivals (armory.mjs rackFor).
export const JUNGLE_GUNS = Object.freeze([-1.8, -0.6, 0.6, 1.8].map((x, i) => Object.freeze({ id: 'house-jungle-smg-' + i, x, z: -7.5 })));

const hash2 = (x, y, seed = 0) => {
  let n = Math.imul(x | 0, 374761393) ^ Math.imul(y | 0, 668265263) ^ Math.imul(seed | 0, 2147483647);
  n = Math.imul(n ^ (n >>> 13), 1274126177);
  return ((n ^ (n >>> 16)) >>> 0) / 4294967296;
};

// 🏛️ The ruin at the north end: a dais, and pillars round it, some of them broken.
const RUIN = Object.freeze({ x: 0, z: 10, wide: 7, deep: 5, rise: 0.3 });
const PILLARS = Object.freeze([[-3, 8, 3.6], [3, 8, 1.4], [-3, 12, 2.2], [3, 12, 3.6], [-1, 12.2, 0.9], [1, 12.2, 2.9]]
  .map(([x, z, tall]) => Object.freeze({ x, z, tall, r: 0.34 })));
// 🪨 Stones to stand behind, about the clearing.
const STONES = Object.freeze([[-6.5, -2.5, 1.6, 1.1, 1.2], [6, -3.5, 1.3, 0.9, 1.5], [-4, 3.5, 1.2, 1.3, 1.0], [5.5, 4, 1.8, 1.0, 1.1], [-10, 7, 1.4, 1.2, 1.3], [10.5, 8.5, 1.2, 1.4, 1.2]]
  .map(([x, z, w, h, d]) => Object.freeze({ x, z, w, h, d })));

// 🌳 The trees: where a grid of cells, each shaken, leaves one, and not on the
// way in, the flagstones or the ruin. The same every time, on the server and the page.
let grove = null;
export function jungleTrees() {
  if (grove) return grove;
  const list = [], edge = JUNGLE.half - JUNGLE.thicket.deep - 1.2;
  for (let i = -3; i <= 3; i++) for (let j = -3; j <= 3; j++) {
    if (hash2(i, j, 21) < 0.3) continue;
    const x = i * 4.2 + (hash2(i, j, 22) - 0.5) * 2.6, z = j * 4.2 + (hash2(i, j, 23) - 0.5) * 2.6;
    if (Math.abs(x) > edge || Math.abs(z) > edge) continue;
    if (Math.abs(x) < 3.4 && z < -4.5) continue; // (the way in, and the guns)
    if (Math.abs(x - RUIN.x) < RUIN.wide / 2 + 1.4 && Math.abs(z - RUIN.z) < RUIN.deep / 2 + 1.6) continue;
    if (STONES.some((s) => Math.hypot(s.x - x, s.z - z) < 1.8)) continue;
    list.push(Object.freeze({ x, z, r: 0.24 + 0.2 * hash2(i, j, 24), tall: 5 + 3.5 * hash2(i, j, 25), seed: list.length }));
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
  list.push(box(-h, h, 0, T.tall, h - T.deep, h, { jungle: 'thicket' }), box(-h, h, 0, T.tall, -h, -h + T.deep, { jungle: 'thicket' }));
  list.push(box(h - T.deep, h, 0, T.tall, -h, h, { jungle: 'thicket' }), box(-h, -h + T.deep, 0, T.tall, -h, h, { jungle: 'thicket' }));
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
const POOL_GLOW = 0x58d6e6, JUNGLE_GLOW = 0x7dff9c;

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
// 🚪 The arch on the bowl's court, as the pool's room draws it.
export function paintPoolDoor(mesh) { paintArch(mesh, POOL_DOOR, JUNGLE_GLOW); }

// 🌴 The clearing: its earth and grass, the way in, the thicket, the trees, the stones, the ruin and the arch home.
export function paintJungle(mesh) {
  const { box: draw, quad } = mesh, { half: h, thicket: T } = JUNGLE;
  draw(0, -1.6, 0, 2 * h, 3, 2 * h, EARTH, EARTH_DARK, EARTH); // (the block of earth it all stands on, in place of a roof's slab)
  const step = 2;
  for (let x = -h; x < h; x += step) for (let z = -h; z < h; z += step) {
    const way = Math.abs(x + step / 2) < 1.6 + 0.6 * hash2(x, z, 2) && z < -4; // (trodden earth from the arch to the guns)
    const color = way ? PATH : GRASS[Math.floor(hash2(x, z, 1) * GRASS.length)];
    quad([x, 0.01, z], [x, 0.01, z + step], [x + step, 0.01, z + step], [x + step, 0.01, z], color);
  }
  // Ferns: low crossed blades, scattered.
  for (let k = 0; k < 90; k++) {
    const x = (hash2(k, 1, 41) - 0.5) * (2 * h - 4), z = (hash2(k, 2, 41) - 0.5) * (2 * h - 4);
    if (Math.abs(x) < 2 && z < -4) continue;
    const tall = 0.25 + 0.4 * hash2(k, 3, 41), wide = 0.5 + 0.5 * hash2(k, 4, 41), leaf = LEAVES[k % 3];
    draw(x, tall / 2, z, wide, tall, 0.05, leaf[2], leaf[1], leaf[2]);
    draw(x, tall / 2, z, 0.05, tall, wide, leaf[0], leaf[1], leaf[2]);
  }
  // The thicket: a hedge of stacked leaf, taller and shorter by turns, with trunks showing in it.
  for (let k = -h; k < h; k += 2) for (const [side, along] of [[1, 0], [-1, 0], [1, 1], [-1, 1]]) {
    const tall = T.tall + 1.6 * hash2(k, side + 2 * along, 51), leaf = LEAVES[Math.floor(hash2(k, side + 2 * along, 52) * 3)];
    const mid = side * (h - T.deep / 2), at = k + 1;
    const [x, z, w, d] = along ? [mid, at, T.deep, 2] : [at, mid, 2, T.deep];
    draw(x, tall / 2, z, w, tall, d, ...leaf);
    draw(x - side * (along ? 0.5 : 0), tall + 0.4, z - side * (along ? 0 : 0.5), w * 0.8, 1.1, d * 0.8, leaf[2], leaf[0], leaf[2]);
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
}
