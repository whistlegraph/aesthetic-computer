// 🪞 Mirrors: a hall of mirrors, after Dan Graham's mirrored pavilions, to try
// reflection in (2026-12-10, @jeffrey: "can we make a dan graham style hall of
// mirrors in rax, off the origin … so we can test reflectivity … a pistol that
// can break / pierce glass so we can test reflectivity of moving shards"). It
// is a partition (partitions.mjs): a cube of the lattice that is a room of its
// own, `0,0,4`, the first cube of the neighbourhood north of the origin's
// (laklok is east, dive west), reached by its numbers (`rax.ac/~0,0,4`) or
// its words (`~mirrors`, `~graham`, `~hall-of-mirrors`).
//
// The hall is a box open to the sky, WIDE by LONG, its four walls lined with
// mirror panes in a steel grid. Bodies arrive inside, facing north, and a
// house pistol lies on a white plinth in the middle.
//
// 🔁 How it reflects. A box with mirrors for walls unfolds: what is seen in a
// wall is the box again on the far side of it, turned over, and what is seen
// in that one's far wall the box once more, and so on. So from inside, the
// view draws each thing in the hall once where it is and again in each cell of
// that unfolded grid (`hallCells`), turned over along x in the odd columns
// and along z in the odd rows, darker by MIRROR for each bounce. This is exact
// for a box, on every renderer, and a pane is then a window into its cell: the
// panes themselves are not drawn from inside.
//
// 🔫 A round that meets an intact pane breaks it (match.mjs: `glass` events,
// and the room's broken panes in its snapshot) and then ricochets off the wall
// behind as off any wall. A broken pane shows the black wall it was fixed to,
// and that shows in every reflection too; its glass falls into the hall as
// shards (`shardsFrom`, `stepShards`), each a small mirror that tumbles and
// catches the sky and the sun as it turns. A pane is whole again HEAL seconds
// after it broke.
//
// This file is the room's key, measurements, solids, panes, drawing and
// shards, for the server and the page alike.

import { partition } from './partitions.mjs';

const PART = partition('mirrors');
export const MIRRORS_ROOM = PART.key; // `c0x0y0z4`
export const MIRRORS_CUBE = PART.cube, MIRRORS_WORDS = PART.words, MIRRORS_ADDRESS = PART.address;

// 📐 In the room's metres (the floor is y 0, the room's block 16 m square).
export const HALL = Object.freeze({
  wide: 6, // x: the walls' mirror faces at x = ±3
  long: 10, // z: and at z = ±5
  tall: 3.2,
  cols: Object.freeze({ x: 8, z: 5 }), // panes along the long walls (planes of x) and the short ones (planes of z)
  rows: Object.freeze([Object.freeze([0.12, 1.62]), Object.freeze([1.62, 3.12])]),
  back: 0.25, // how thick the wall behind the glass is
  frame: 0.05, // the steel between panes: how wide
  deep: 0.03, // and how far it stands out of the glass
  plinth: Object.freeze({ half: 0.25, tall: 0.9 }),
});
export const MIRROR = 0.86; // what a bounce keeps of the light
export const HEAL = 40; // seconds a broken pane stays broken

// 🧍 Bodies arrive in the south half of the hall, facing north (down its length, at the plinth).
export const mirrorsSpawn = (seat) => ({ x: (seat % 2 ? 1 : -1) * (0.6 + Math.floor((seat % 6) / 2) * 0.8), z: -3.4 + Math.floor(seat / 6) * 0.9, yaw: 0 });
// 🔫 The house pistol: on the plinth (armory.mjs rackFor).
export const MIRRORS_PISTOL = Object.freeze({ id: 'house-gun-mirrors', x: 0, z: 0, shelf: HALL.plinth.tall });

const X = HALL.wide / 2, Z = HALL.long / 2;
// 🧱 The four mirror walls: the plane each face lies in, and which way into the hall is.
const WALLS = Object.freeze([
  { axis: 'x', at: -X, inward: 1, span: Z },
  { axis: 'x', at: X, inward: -1, span: Z },
  { axis: 'z', at: -Z, inward: 1, span: X },
  { axis: 'z', at: Z, inward: -1, span: X },
]);
// 🪟 Every pane: its wall's plane, how far along the wall it runs (`a0` … `a1`: z for a wall of x, x for a wall of z) and how high.
export const PANES = Object.freeze(WALLS.flatMap((w, side) => {
  const n = HALL.cols[w.axis], step = (2 * w.span) / n;
  return HALL.rows.flatMap(([y0, y1]) => Array.from({ length: n }, (_, c) =>
    Object.freeze({ side, axis: w.axis, at: w.at, inward: w.inward, a0: -w.span + c * step, a1: -w.span + (c + 1) * step, y0, y1 })));
}));

// Whether (x, z) is inside the hall's walls (with `pad` metres more all round).
export const inHall = (x, z, pad = 0) => Math.abs(x) <= X + pad && Math.abs(z) <= Z + pad;
// The pane a point on a wall's face lies on, by its index, or -1.
export function paneAt(p, slack = 0.1) {
  for (let i = 0; i < PANES.length; i++) {
    const q = PANES[i], along = q.axis === 'x' ? p.z : p.x;
    if (Math.abs(p[q.axis] - q.at) < slack && along >= q.a0 && along <= q.a1 && p.y >= q.y0 && p.y <= q.y1) return i;
  }
  return -1;
}

const box = (xMin, xMax, yMin, yMax, zMin, zMax, extra) => ({ type: 'box', xMin, xMax, yMin, yMax, zMin, zMax, ...extra });
let boxes = null;
// 🧱 What a body and a round meet (world.mjs roofBoxes, with the room's block under them): the four walls behind the glass, and the plinth.
export function hallBoxes() {
  if (boxes) return boxes;
  const { back: b, tall: t, plinth: P } = HALL;
  boxes = [
    box(-X - b, -X, 0, t, -Z - b, Z + b, { hallWall: true }),
    box(X, X + b, 0, t, -Z - b, Z + b, { hallWall: true }),
    box(-X, X, 0, t, -Z - b, -Z, { hallWall: true }),
    box(-X, X, 0, t, Z, Z + b, { hallWall: true }),
    box(-P.half, P.half, 0, P.tall, -P.half, P.half, { hallWall: true, plinth: true }),
  ];
  return (boxes = Object.freeze(boxes.map(Object.freeze)));
}

// 🔁 The cells of the unfolded hall to draw the hall's things in again, nearest first: each is
// `{ ox, oz, sx, sz, dim }`, a point (x, z) of the hall drawn at (ox + sx·x, oz + sz·z), its colours
// times `dim`. Every cell up to `bounces` reflections away (`bounces` 3: 24 cells).
export function hallCells(bounces = 3) {
  const cells = [];
  for (let i = -bounces; i <= bounces; i++)
    for (let j = -(bounces - Math.abs(i)); j <= bounces - Math.abs(i); j++) {
      if (!i && !j) continue;
      cells.push({ ox: i * HALL.wide, oz: j * HALL.long, sx: i % 2 ? -1 : 1, sz: j % 2 ? -1 : 1, dim: MIRROR ** (Math.abs(i) + Math.abs(j)), n: Math.abs(i) + Math.abs(j) });
    }
  return cells.sort((a, b) => a.n - b.n || Math.hypot(a.ox, a.oz) - Math.hypot(b.ox, b.oz));
}

// 🎨 The hall as it is drawn (view.mjs), as dive's cliff is: `box(cx, cy, cz, w, h, d, sides, darker sides, top)`, `quad(a, b, c, d, color)`.
const FLOOR = 0xd8d4cc, FLOOR_JOINT = 0xbdb8ae, STEEL = 0x6d737a, STEEL_DARK = 0x4a4f55, STEEL_LIT = 0x9aa1a8,
  PLINTH = 0xf2f0ea, PLINTH_SIDE = 0xdcd9d1, BACKING = 0x15171a, GLASS_OUT = 0x5d7482, GLASS_OUT_DARK = 0x3f515c, GLASS_SKY = 0x9fb9c8,
  PLAZA = 0xa9a49a, PLAZA_DARK = 0x8f8a80, GRAVEL = 0xb7b2a7;

// The inside: the floor, the plinth and the steel grid over the glass, all within the walls' faces (so a cell of the unfolded hall never reaches into the next).
export function paintHallInside({ box: draw, quad }) {
  const { frame: f, deep: d, rows, tall, plinth: P } = HALL;
  // A floor of pale stone in squares of a metre.
  for (let x = -X; x < X - 1e-6; x += 1) for (let z = -Z; z < Z - 1e-6; z += 1)
    quad([x, 0, z], [x, 0, z + 1], [x + 1, 0, z + 1], [x + 1, 0, z], (Math.round(x + X) + Math.round(z + Z)) % 2 ? FLOOR : FLOOR_JOINT);
  draw(0, P.tall / 2, 0, P.half * 2, P.tall, P.half * 2, PLINTH, PLINTH_SIDE, PLINTH);
  for (const w of WALLS) {
    const n = HALL.cols[w.axis], step = (2 * w.span) / n, c = w.at + (w.inward * d) / 2;
    const bar = (along, y, a, h) => w.axis === 'x' ? draw(c, y, along, d, h, a, STEEL, STEEL_DARK, STEEL_LIT) : draw(along, y, c, a, h, d, STEEL, STEEL_DARK, STEEL_LIT);
    // Upright bars between the panes and at the corners; a rail at the foot, between the rows and along the top.
    for (let k = 0; k <= n; k++) bar(-w.span + k * step, tall / 2, f, tall);
    bar(0, rows[0][0] / 2, 2 * w.span, rows[0][0]);
    bar(0, rows[0][1], 2 * w.span, f);
    bar(0, (rows[1][1] + tall) / 2, 2 * w.span, tall - rows[1][1]);
  }
}
// What a broken pane shows from inside: the black wall it was fixed to, a hair behind its glass, ragged with the glass left in its edges.
export function paintBroken({ quad, tri }, i) {
  const q = PANES[i], at = q.at - q.inward * 0.004;
  const point = (along, y, off = 0) => (q.axis === 'x' ? [at + off, y, along] : [along, y, at + off]);
  quad(point(q.a0, q.y0), point(q.a1, q.y0), point(q.a1, q.y1), point(q.a0, q.y1), BACKING);
  // Teeth of glass still in the frame: a few slivers along each edge, silvered.
  let seed = (i + 1) * 2654435761 >>> 0;
  const roll = () => ((seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0) / 4294967296);
  const lip = q.inward * 0.002, w = q.a1 - q.a0, h = q.y1 - q.y0;
  for (let k = 0; k < 10; k++) {
    const edge = k % 4, t = (Math.floor(k / 4) + 0.2 + roll() * 0.6) / 3, s = 0.05 + roll() * 0.12, l = 0.15 + roll() * 0.25;
    const [a, b, c] = edge === 0 ? [[q.a0 + t * w - s, q.y0], [q.a0 + t * w + s, q.y0], [q.a0 + t * w, q.y0 + l * h]]
      : edge === 1 ? [[q.a0 + t * w - s, q.y1], [q.a0 + t * w + s, q.y1], [q.a0 + t * w, q.y1 - l * h]]
      : edge === 2 ? [[q.a0, q.y0 + t * h - s], [q.a0, q.y0 + t * h + s], [q.a0 + l * w, q.y0 + t * h]]
      : [[q.a1, q.y0 + t * h - s], [q.a1, q.y0 + t * h + s], [q.a1 - l * w, q.y0 + t * h]];
    tri(point(a[0], a[1], lip), point(b[0], b[1], lip), point(c[0], c[1], lip), k % 3 ? GLASS_SKY : 0xcfdde6);
  }
}
// The outside, for an eye that is not in the hall (above it, or looking on from home): the plaza round it, the walls with two-way glass on their outer faces, and the panes seen from over the top as dark glass.
export function paintHallOutside({ box: draw, quad }, broken = []) {
  const { back: b, tall: t } = HALL, half = 8;
  quad([-half, 0, -half], [-half, 0, half], [half, 0, half], [half, 0, -half], GRAVEL);
  draw(0, -0.3, 0, half * 2, 0.6, half * 2, PLAZA, PLAZA_DARK, GRAVEL);
  for (const [cx, cz, w, d] of [[-X - b / 2, 0, b, 2 * Z + 2 * b], [X + b / 2, 0, b, 2 * Z + 2 * b], [0, -Z - b / 2, 2 * X, b], [0, Z + b / 2, 2 * X, b]])
    draw(cx, t / 2, cz, w, t, d, GLASS_OUT, GLASS_OUT_DARK, STEEL_LIT);
  const gone = new Set(broken);
  PANES.forEach((q, i) => {
    const at = q.at + q.inward * 0.002, point = (along, y) => (q.axis === 'x' ? [at, y, along] : [along, y, at]);
    quad(point(q.a0, q.y0), point(q.a1, q.y0), point(q.a1, q.y1), point(q.a0, q.y1), gone.has(i) ? BACKING : (i + q.side) % 2 ? GLASS_SKY : GLASS_OUT);
  });
}

// ✨ Shards: what a broken pane throws into the hall. Each is a triangle of mirror a few centimetres
// to a couple of decimetres across, out of the pane round where the round went in, thrown into the
// hall and along the round's way, tumbling, falling, skittering on the floor and lying there.
const FLOOR_RGB = [0xd8 / 255, 0xd4 / 255, 0xcc / 255];
const SHARD_LIFE = 14, SHARDS_EACH = 22, SHARDS_MOST = 260;
export function shardsFrom(i, at, dir, seed = 1) {
  const q = PANES[i];
  if (!q) return [];
  let h = (seed * 2654435761 + i * 40503) >>> 0;
  const roll = () => ((h = (Math.imul(h, 1664525) + 1013904223) >>> 0) / 4294967296);
  const inward = q.axis === 'x' ? [q.inward, 0, 0] : [0, 0, q.inward];
  const out = [];
  for (let k = 0; k < SHARDS_EACH; k++) {
    const size = 0.04 + roll() ** 2 * 0.2, far = roll() ** 1.5 * 0.45;
    const along = (q.axis === 'x' ? at.z : at.x) + (roll() - 0.5) * 2 * far, y = Math.min(q.y1, Math.max(q.y0, at.y + (roll() - 0.5) * 2 * far));
    const a = Math.min(q.a1, Math.max(q.a0, along)), p = q.axis === 'x' ? [q.at + q.inward * 0.03, y, a] : [a, y, q.at + q.inward * 0.03];
    const out1 = 0.6 + roll() * 2.4, push = 0.4 + roll() * 1.6;
    out.push({
      x: p[0], y: p[1], z: p[2],
      vx: inward[0] * out1 + (dir?.x || 0) * push * 0.3 + (roll() - 0.5) * 1.2,
      vy: (roll() - 0.3) * 1.6,
      vz: inward[2] * out1 + (dir?.z || 0) * push * 0.3 + (roll() - 0.5) * 1.2,
      a: roll() * 6.28, b: roll() * 6.28, c: roll() * 6.28,
      wa: (roll() - 0.5) * 22, wb: (roll() - 0.5) * 22, wc: (roll() - 0.5) * 22,
      // (its corners, in its own plane)
      shape: [[-size * (0.3 + roll() * 0.7), -size * 0.5], [size * (0.3 + roll() * 0.7), -size * (0.2 + roll() * 0.4)], [(roll() - 0.5) * size, size * (0.4 + roll() * 0.6)]],
      age: 0, still: false,
    });
  }
  return out;
}
// Moves the shards on by `dt` seconds, in place; those that have lain long enough are gone.
export function stepShards(list, dt) {
  for (const s of list) {
    s.age += dt;
    if (s.still) continue;
    s.vy -= 9.8 * dt;
    s.x += s.vx * dt; s.y += s.vy * dt; s.z += s.vz * dt;
    s.a += s.wa * dt; s.b += s.wb * dt; s.c += s.wc * dt;
    // The walls: a shard that reaches one comes back off it.
    if (Math.abs(s.x) > X - 0.04) { s.x = Math.sign(s.x) * (X - 0.04); s.vx *= -0.3; }
    if (Math.abs(s.z) > Z - 0.04) { s.z = Math.sign(s.z) * (Z - 0.04); s.vz *= -0.3; }
    // The plinth's top.
    const P = HALL.plinth, ground = Math.abs(s.x) < P.half && Math.abs(s.z) < P.half ? P.tall : 0;
    if (s.y < ground + 0.004) {
      s.y = ground + 0.004;
      if (Math.abs(s.vy) < 0.6) {
        // Down: it falls flat (tipped a quarter turn, its face up or down) and turns only about the up axis.
        const flat = Math.round((s.b - Math.PI / 2) / Math.PI) * Math.PI + Math.PI / 2;
        s.vx *= 0.6; s.vz *= 0.6; s.vy = 0; s.wb = 0; s.wc *= 0.5;
        s.b += (flat - s.b) * Math.min(1, dt * 30);
        if (Math.hypot(s.vx, s.vz) < 0.05) { s.still = true; s.b = flat; }
      } else { s.vy *= -0.3; s.vx *= 0.7; s.vz *= 0.7; s.wa *= 0.7; s.wb *= -0.7; s.wc *= 0.7; }
    }
  }
  for (let i = list.length - 1; i >= 0; i--) if (list[i].age > SHARD_LIFE) list.splice(i, 1);
  if (list.length > SHARDS_MOST) list.splice(0, list.length - SHARDS_MOST);
}
// 🌈 The shards as one mesh in the room's metres (18 numbers a triangle: a corner's place and colour,
// three corners), each lit as a small mirror: the sky it turns to the eye, toward the zenith as it looks
// up, the ground's grey as it looks down, and the sun as a white flash when it lines up. `look` is
// { eye: {x, y, z}, horizon: [r, g, b], zenith: [r, g, b], sun: {x, y, z} | null } (colours 0 … 1).
export function shardMesh(list, look, into = null) {
  const n = list.length * 18, mesh = into && into.length >= n ? into.subarray(0, n) : new Float32Array(n);
  const { eye, horizon, zenith, sun } = look;
  let o = 0;
  for (const s of list) {
    const ca = Math.cos(s.a), sa = Math.sin(s.a), cb = Math.cos(s.b), sb = Math.sin(s.b), cc = Math.cos(s.c), sc = Math.sin(s.c);
    // (Its plane's two axes and its normal: roll c in the plane, tip b about x, turn a about y.)
    const ux0 = cc, uy0 = sc, vx0 = -sc, vy0 = cc;
    const rot = (x, y, z) => { const y1 = y * cb - z * sb, z1 = y * sb + z * cb; return [x * ca + z1 * sa, y1, -x * sa + z1 * ca]; };
    const U = rot(ux0, uy0, 0), V = rot(vx0, vy0, 0), N = rot(0, 0, 1);
    let dx = s.x - eye.x, dy = s.y - eye.y, dz = s.z - eye.z;
    const l = Math.hypot(dx, dy, dz) || 1; dx /= l; dy /= l; dz /= l;
    const dn = dx * N[0] + dy * N[1] + dz * N[2];
    const rx = dx - 2 * dn * N[0], ry = dy - 2 * dn * N[1], rz = dz - 2 * dn * N[2];
    const up = Math.max(0, Math.min(1, ry));
    let r, g, b;
    if (ry >= 0) { r = horizon[0] + (zenith[0] - horizon[0]) * up; g = horizon[1] + (zenith[1] - horizon[1]) * up; b = horizon[2] + (zenith[2] - horizon[2]) * up; }
    else { const k = 0.82 + 0.12 * (1 + ry); r = FLOOR_RGB[0] * k; g = FLOOR_RGB[1] * k; b = FLOOR_RGB[2] * k; } // (looking down it holds the hall's pale floor)
    const flash = sun ? Math.max(0, rx * sun.x + ry * sun.y + rz * sun.z) ** 160 : 0;
    // (Silvered glass: a little green, and its edge's own pale line where it is seen edge on.)
    const edge = 1 - Math.abs(dn);
    r = Math.min(1, r * 0.9 + flash + edge * edge * 0.15); g = Math.min(1, g * 0.96 + flash + edge * edge * 0.18); b = Math.min(1, b * 0.9 + flash + edge * edge * 0.16);
    for (const [px, py] of s.shape) {
      mesh[o++] = s.x + U[0] * px + V[0] * py; mesh[o++] = s.y + U[1] * px + V[1] * py; mesh[o++] = s.z + U[2] * px + V[2] * py;
      mesh[o++] = r; mesh[o++] = g; mesh[o++] = b;
    }
  }
  return mesh;
}
