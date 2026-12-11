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

import { BASEMENT, POOL } from './basement.mjs';
import { partition } from './partitions.mjs';
import { keyOf } from './textures.mjs';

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
  water: Object.freeze({ water: true, level: -40, bottom: -96 }),
  steps: Object.freeze({ wide: 1.3, rise: 0.3, run: 0.24, rail: 0.9 }),
});
export const DIVE_WATER = CLIFF.water;
export const waterLevelIn = (room) => room === DIVE_ROOM ? DIVE_WATER.level : room === BASEMENT ? POOL.level : -Infinity;
// The lens and the ears cross the meniscus over the first 35 cm.
export const immersion = (level, y) => Math.max(0, Math.min(1, (level - y) / 0.35));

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

// 🎨 The cliff as it is drawn (view.mjs): a real cliff, not a dam (2026-12-10, @jeffrey: "texture the
// cliff / make it more like a real cliff … a little more photo real"). What a body meets is still
// diveBoxes(), untouched: the drawing only sits on and behind those planes. The face and the basin's
// walls are sheets of rock set back from them by layered noise (bedding that juts and recedes,
// joints, a softer band now and then), each cell its own shade of sandstone, darker where it is set
// in, with a green water line; they wear `fn:cliff` (cliffTexture, below), a tile of the same rock
// up close. The lip is broken, the ledge is a worn slab with boulders on it, and the water is deep
// and green. The steps and rails stay as built: steel bolted to the face.
const RAIL = 0xd9a441, RAIL_DARK = 0x9c7424, STEP = 0x8d8a84, STEP_DARK = 0x67645f, STEP_TOP = 0xa9a59c,
  WATER = 0x1d4c4a, WATER_DEEP = 0x0f2a2b, GLINT = 0x6f9c93, ALGAE = [0x4f, 0x5a, 0x40];
const ROCK_TONES = [[0xe8, 0xd2, 0xae], [0xde, 0xc4, 0x9c], [0xd2, 0xbb, 0x98], [0xe6, 0xcf, 0xb4], [0xc9, 0xb0, 0x8c]];
const TILE = 3.2; // (metres of rock to one width of the texture)
const TAU = Math.PI * 2;
const hash2 = (x, y, seed = 0) => {
  let n = Math.imul(x | 0, 374761393) ^ Math.imul(y | 0, 668265263) ^ Math.imul(seed | 0, 2147483647);
  n = Math.imul(n ^ (n >>> 13), 1274126177);
  return ((n ^ (n >>> 16)) >>> 0) / 4294967296;
};
// Smooth value noise; with `period` it repeats (for a texture that tiles).
function vnoise(x, y, seed = 0, period = 0) {
  const xi = Math.floor(x), yi = Math.floor(y), fx = x - xi, fy = y - yi;
  const wrap = (i) => (period ? ((i % period) + period) % period : i);
  const g = (i, j) => hash2(wrap(i), wrap(j), seed);
  const sx = fx * fx * (3 - 2 * fx), sy = fy * fy * (3 - 2 * fy);
  return (g(xi, yi) * (1 - sx) + g(xi + 1, yi) * sx) * (1 - sy) + (g(xi, yi + 1) * (1 - sx) + g(xi + 1, yi + 1) * sx) * sy;
}
const fbm = (x, y, seed) => 0.55 * vnoise(x, y, seed) + 0.3 * vnoise(x * 2.1, y * 2.1, seed + 1) + 0.15 * vnoise(x * 4.3, y * 4.3, seed + 2);

// 🪨 The rock's own tile, 256 a side, repeating: bedding bands warped a little, thin dark bedding
// planes, a few joints across them, blotches of weathering and a fine grain. Near white on average,
// so a face's own colour (which it multiplies) stays about as it was chosen.
export function cliffTexture(pixels, w, h) {
  for (let y = 0; y < h; y++)
    for (let x = 0; x < w; x++) {
      const u = x / w, v = y / h;
      const warp = 0.05 * (vnoise(u * 4, v * 4, 1, 4) - 0.5) + 0.02 * Math.sin(TAU * (u + 2 * v));
      const band = 0.5 + 0.5 * Math.sin(TAU * 5 * (v + warp));
      const bedding = Math.abs(Math.sin(TAU * 5 * (v + warp) + 1.2)) < 0.07;
      const joint = Math.abs(Math.sin(TAU * (2 * u + 0.12 * vnoise(u * 3, v * 3, 5, 3)))) < 0.035 && vnoise(u * 2, v * 10, 6, 2) > 0.45;
      const blotch = 0.6 * vnoise(u * 4, v * 4, 2, 4) + 0.3 * vnoise(u * 8, v * 8, 3, 8) + 0.1 * vnoise(u * 32, v * 32, 4, 32);
      const grain = hash2(x, y, 9);
      let value = 0.8 + 0.16 * (blotch - 0.5) * 2 + 0.05 * band + 0.1 * (grain - 0.5) + (grain > 0.985 ? 0.08 : 0);
      if (bedding) value *= 0.78;
      if (joint) value *= 0.5;
      const i = 4 * (x + y * w);
      pixels[i] = Math.min(255, value * 255);
      pixels[i + 1] = Math.min(255, value * 247);
      pixels[i + 2] = Math.min(255, value * 236);
      pixels[i + 3] = 255;
    }
}
cliffTexture.still = true;

const shade = ([r, g, b], k) => (Math.min(255, Math.round(r * k)) << 16) | (Math.min(255, Math.round(g * k)) << 8) | Math.min(255, Math.round(b * k));
const mixRGB = (a, b, k) => a.map((v, i) => v + (b[i] - v) * k);

// One sheet of rock over a rectangle of wall: P(u, v) = at + across·u + down·v, pushed `into` the rock
// by up to `deep` metres, cells `cell` metres; `seed` makes each wall its own. Its edges stay on the
// plane (`hold`: which of top, bottom, left, right meet something there and must not open a gap).
function rockSheet(quad, texture, { at, across, down, into, width, height, cell, deep, seed, hold = {}, mask = null }) {
  const nu = Math.max(1, Math.round(width / cell)), nv = Math.max(1, Math.round(height / cell));
  const du = width / nu, dv = height / nv;
  const set = (u, v) => {
    // Bedding: layers that jut out or sit back by turns, their edges blurred by noise.
    const layer = v * 0.85 + 0.35 * fbm(u * 0.15, v * 0.1, seed);
    const ledge = 0.5 + 0.5 * Math.sin(layer * 2.1 + 1.7 * vnoise(u * 0.08, layer * 0.4, seed + 7));
    const joint = Math.pow(Math.abs(Math.sin(u * 0.55 + 0.8 * vnoise(v * 0.12, u * 0.05, seed + 9))), 0.35);
    let d = deep * (0.45 * ledge + 0.35 * fbm(u * 0.5, v * 0.5, seed + 3) + 0.2 * (1 - joint));
    const edge = (k) => Math.min(1, k / 1.2);
    if (hold.top) d *= edge(v);
    if (hold.bottom) d *= edge(height - v);
    if (hold.left) d *= edge(u);
    if (hold.right) d *= edge(width - u);
    if (mask) d *= mask(u, v);
    return d;
  };
  const point = (u, v) => { const d = set(u, v); return [0, 1, 2].map((k) => at[k] + across[k] * u + down[k] * v + into[k] * d); };
  const grid = [];
  for (let j = 0; j <= nv; j++) for (let i = 0; i <= nu; i++) grid.push(point(i * du, j * dv));
  const P = (i, j) => grid[j * (nu + 1) + i];
  for (let j = 0; j < nv; j++)
    for (let i = 0; i < nu; i++) {
      const u = (i + 0.5) * du, v = (j + 0.5) * dv, d = set(u, v), y = at[1] + down[1] * v;
      const layer = Math.floor(v * 0.85 + 0.35 * fbm(u * 0.15, v * 0.1, seed));
      let tone = ROCK_TONES[(layer * 7 + seed * 3) % ROCK_TONES.length];
      // Set in, it is in shadow; jutting, it catches the light. Near the water, the green line.
      const wet = Math.max(0, Math.min(1, (CLIFF.water.level + 3 - y) / 3));
      tone = mixRGB(tone, ALGAE, wet * 0.75);
      const k = (1.0 - 0.32 * (d / Math.max(0.01, deep))) * (0.93 + 0.14 * hash2(i, j, seed));
      const uv = [[i * du, j * dv], [(i + 1) * du, j * dv], [(i + 1) * du, (j + 1) * dv], [i * du, (j + 1) * dv]].map(([a, b]) => [a / TILE, b / TILE]);
      quad(P(i, j), P(i + 1, j), P(i + 1, j + 1), P(i, j + 1), shade(tone, k), { texture, uv });
    }
}

// A boulder: a box with its corners knocked about, so no face is square.
function boulder(quad, texture, [cx, cy, cz], [w, h, d], seed) {
  const c = [];
  for (let k = 0; k < 8; k++) {
    const sx = k & 1 ? 1 : -1, sy = k & 2 ? 1 : -1, sz = k & 4 ? 1 : -1, j = (n) => 0.75 + 0.5 * hash2(k, n, seed);
    c.push([cx + (sx * w * j(1)) / 2, cy + (sy * h * (sy < 0 ? 1 : j(2))) / 2, cz + (sz * d * j(3)) / 2]);
  }
  const tone = ROCK_TONES[seed % ROCK_TONES.length], uv = [[0, 0], [w / TILE, 0], [w / TILE, h / TILE], [0, h / TILE]];
  for (const [f, k] of [[[2, 3, 7, 6], 1.05], [[0, 1, 3, 2], 0.85], [[5, 4, 6, 7], 0.85], [[4, 0, 2, 6], 0.8], [[1, 5, 7, 3], 0.9]])
    quad(...f.map((i) => c[i]), shade(tone, k), { texture, uv });
}

export function paintDive({ box: draw, quad }, surface = true) {
  const texture = keyOf('fn:cliff:256');
  const stand = (b, color, dark, top = color) => draw((b.xMin + b.xMax) / 2, (b.yMin + b.yMax) / 2, (b.zMin + b.zMax) / 2, b.xMax - b.xMin, b.yMax - b.yMin, b.zMax - b.zMin, color, dark, top);
  const { half: h, lip, far, water: W } = CLIFF, deep = W.bottom;
  for (const b of diveBoxes()) {
    if (b.dive === 'step') stand(b, STEP, STEP_DARK, STEP_TOP);
    else if (b.dive === 'rail') stand(b, RAIL, RAIL_DARK);
  }
  // The ledge: a worn slab, each metre its own shade.
  for (let x = -h; x < h; x += 1) for (let z = -h; z < lip; z += 1) {
    const tone = ROCK_TONES[Math.floor(hash2(x + 50, z + 50, 4) * ROCK_TONES.length)];
    quad([x, 0, z], [x, 0, z + 1], [x + 1, 0, z + 1], [x + 1, 0, z], shade(tone, 0.9 + 0.12 * hash2(x, z, 5)),
      { texture, uv: [[x / TILE, z / TILE], [x / TILE, (z + 1) / TILE], [(x + 1) / TILE, (z + 1) / TILE], [(x + 1) / TILE, z / TILE]] });
  }
  // The face under the lip, down to the basin's floor: set back up to half a metre behind the plane
  // bodies meet (so the steps bolted to it stand off it no more than their brackets would).
  rockSheet(quad, texture, { at: [-h, 0, lip], across: [1, 0, 0], down: [0, -1, 0], into: [0, 0, -1], width: 2 * h, height: -deep, cell: 1, deep: 0.45, seed: 1, hold: { top: true, left: true, right: true } });
  // The basin's walls, from the ledge's height to the floor: west, east, and the far one. They are no
  // higher than the walls bodies meet, and flat where they meet the ledge and the face, so no seam opens.
  const past = (z) => Math.max(0, Math.min(1, (z - lip) / 1.5)); // (0 beside the ledge, rock from a metre and a half out)
  const wall = { down: [0, -1, 0], height: -deep, cell: 1.6, deep: 0.8 };
  rockSheet(quad, texture, { ...wall, at: [-h, 0, far], across: [0, 0, -1], into: [-1, 0, 0], width: far + h, seed: 2, hold: { top: true, left: true }, mask: (u) => past(far - u) });
  rockSheet(quad, texture, { ...wall, at: [h, 0, -h], across: [0, 0, 1], into: [1, 0, 0], width: far + h, seed: 3, hold: { top: true, right: true }, mask: (u) => past(-h + u) });
  rockSheet(quad, texture, { ...wall, at: [h, 0, far], across: [-1, 0, 0], into: [0, 0, 1], width: 2 * h, seed: 4, hold: { top: true, left: true, right: true } });
  // The lip, broken: low slabs of rock along the edge, but none where a run-up meets it in the middle.
  for (let i = 0; i < 14; i++) {
    const x = -h + 0.6 + i * ((2 * h - 1.2) / 13);
    if (Math.abs(x) < 1.6) continue;
    boulder(quad, texture, [x, 0.06, lip - 0.35 - 0.3 * hash2(i, 1, 8)], [0.9 + 0.5 * hash2(i, 2, 8), 0.16 + 0.12 * hash2(i, 3, 8), 0.7], i + 10);
  }
  // Boulders back on the ledge, fallen from above.
  boulder(quad, texture, [-5.4, 0.35, -7.1], [1.7, 0.75, 1.3], 2);
  boulder(quad, texture, [-6.6, 0.2, -6.3], [0.8, 0.4, 0.7], 3);
  boulder(quad, texture, [5.2, 0.24, -7.4], [1.2, 0.5, 1.0], 4);
  boulder(quad, texture, [6.4, 0.14, -5.6], [0.6, 0.28, 0.5], 1);
  // The water: deep and green, a metre at a time in two shades so close they read as one, with glints.
  const y = W.level, step = 2;
  if (surface) for (let x = -h; x < h; x += step) for (let z = lip; z < far; z += step) {
    const tint = hash2(x, z, 12) < 0.5 ? WATER : 0x1f504d;
    quad([x, y, z], [x, y, z + step], [x + step, y, z + step], [x + step, y, z], tint);
  }
  if (surface) for (let i = 0; i < 30; i++) {
    const x = -h + 1 + ((i * 5.3) % (2 * h - 2)), z = lip + 1 + ((i * 3.7) % (far - lip - 2));
    quad([x, y + 0.02, z], [x + 0.25, y + 0.02, z + 0.08], [x + 1, y + 0.02, z + 0.04], [x + 0.7, y + 0.02, z], GLINT);
  }
  quad([-h, W.bottom, lip], [-h, W.bottom, far], [h, W.bottom, far], [h, W.bottom, lip], WATER_DEEP);
}
