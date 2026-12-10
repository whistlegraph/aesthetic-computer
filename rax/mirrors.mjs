// 🪞 Mirrors: a hall of mirrors, after Dan Graham's mirrored pavilions, to try
// reflection in (2026-12-10, @jeffrey: "can we make a dan graham style hall of
// mirrors in rax, off the origin … so we can test reflectivity … a pistol that
// can break / pierce glass so we can test reflectivity of moving shards"; then
// "why not put it in main rax?", "why at ~mirrors ?"). It stands in the main
// room, on the pavilion: the white disc in the clouds south of the bowl
// (pavilion.mjs), reached on the butterfly wings or by a drone.
//
// The hall is a box open to the sky, WIDE by LONG, its four walls lined with
// mirror panes in a steel grid. Its door is the middle column of the north
// wall, the one that faces the bowl: two panes of mirror with no wall behind
// them, walked through. A house pistol lies on a white plinth in the middle.
//
// 🔁 How it reflects. A box with mirrors for walls unfolds: what is seen in a
// wall is the box again on the far side of it, turned over, and what is seen
// in that one's far wall the box once more, and so on. So from inside, the
// view draws each thing in the hall once where it is and again in each cell of
// that unfolded grid (`hallCells`), turned over along x in the odd columns
// and along z in the odd rows, darker by MIRROR for each bounce, and draws
// nothing outside the walls but the sky over them. This is exact for a box, on
// every renderer, and a pane is then a window into its cell: the panes
// themselves are not drawn from inside. (The door too is a mirror from inside,
// as a two-way mirror is: the bowl is seen through it from outside only.)
//
// 🔫 A round that meets an intact pane breaks it (match.mjs: `glass` events,
// and the room's broken panes in its snapshot) and is spent in the wall behind.
// A broken pane shows the black wall it was fixed to, and that shows in every
// reflection too; its glass falls into the hall as shards (`shardsFrom`,
// `stepShards`), each a small mirror that tumbles and catches the sky and the
// sun as it turns. A pane is whole again HEAL seconds after it broke. Inside
// the hall a gun's safety is off (the glass is what is shot at).
//
// This file is the hall's place, measurements, solids, panes, drawing and
// shards, for the server and the page alike. Everything is in the main room's
// metres.

import { PAVILION } from './pavilion.mjs';

// 📐 The hall: its floor's middle (the pavilion's), and its size.
export const HALL = Object.freeze({
  x: PAVILION.x, y: PAVILION.y, z: PAVILION.z,
  wide: 6, // x: the walls' mirror faces at x ± 3
  long: 10, // z: and at z ± 5
  tall: 3.2,
  cols: Object.freeze({ x: 8, z: 5 }), // panes along the long walls (planes of x) and the short ones (planes of z)
  rows: Object.freeze([Object.freeze([0.12, 1.62]), Object.freeze([1.62, 3.12])]),
  back: 0.25, // how thick the wall behind the glass is
  frame: 0.05, // the steel between panes: how wide
  deep: 0.03, // and how far it stands out of the glass
  plinth: Object.freeze({ half: 0.25, tall: 0.9 }),
  door: 2, // the north wall's column that is the door (its middle one of five)
});
export const MIRROR = 0.86; // what a bounce keeps of the light
export const HEAL = 40; // seconds a broken pane stays broken

// 🔫 The house pistol: on the plinth (armory.mjs rackFor).
export const MIRRORS_PISTOL = Object.freeze({ id: 'house-gun-mirrors', x: HALL.x, z: HALL.z, shelf: HALL.y + HALL.plinth.tall });

const X = HALL.wide / 2, Z = HALL.long / 2, CX = HALL.x, CY = HALL.y, CZ = HALL.z;
const DOOR = Object.freeze([-X + HALL.door * (HALL.wide / HALL.cols.z), -X + (HALL.door + 1) * (HALL.wide / HALL.cols.z)]); // (its x's, about the hall's middle)
// 🧱 The four mirror walls: the plane each face lies in (in the room's metres), which way into the hall is, and the middle of what it runs along.
const WALLS = Object.freeze([
  { axis: 'x', at: CX - X, inward: 1, span: Z, mid: CZ },
  { axis: 'x', at: CX + X, inward: -1, span: Z, mid: CZ },
  { axis: 'z', at: CZ - Z, inward: 1, span: X, mid: CX },
  { axis: 'z', at: CZ + Z, inward: -1, span: X, mid: CX },
]);
// 🪟 Every pane: its wall's plane, how far along the wall it runs (`a0` … `a1`: z for a wall of x, x for a wall of z), how high, and whether it is the door's (no wall behind it: walked through, never broken).
export const PANES = Object.freeze(WALLS.flatMap((w, side) => {
  const n = HALL.cols[w.axis], step = (2 * w.span) / n;
  return HALL.rows.flatMap(([y0, y1]) => Array.from({ length: n }, (_, c) =>
    Object.freeze({ side, axis: w.axis, at: w.at, inward: w.inward, a0: w.mid - w.span + c * step, a1: w.mid - w.span + (c + 1) * step, y0: CY + y0, y1: CY + y1, door: side === 3 && c === HALL.door })));
}));

// Whether (x, z) is inside the hall's walls (with `pad` metres more all round).
export const inHall = (x, z, pad = 0) => Math.abs(x - CX) <= X + pad && Math.abs(z - CZ) <= Z + pad;
// Whether an eye at `p` is in the hall, under the top of its walls: from there it sees the mirrors and nothing past them.
export const eyeInHall = (p) => !!p && inHall(p.x, p.z, -0.05) && p.y > CY && p.y < CY + HALL.tall - 0.05;
// The pane a point on a wall lies on, by its index, or -1 (the door's are not counted: nothing stops a round there). `slack`: how far from the glass's face, in or out (the whole wall's thickness for a round that meets it from outside).
export function paneAt(p, slack = 0.1) {
  for (let i = 0; i < PANES.length; i++) {
    const q = PANES[i], along = q.axis === 'x' ? p.z : p.x;
    if (!q.door && Math.abs(p[q.axis] - q.at) < slack && along >= q.a0 && along <= q.a1 && p.y >= q.y0 && p.y <= q.y1) return i;
  }
  return -1;
}

const box = (xMin, xMax, yMin, yMax, zMin, zMax, extra) => ({ type: 'box', xMin, xMax, yMin, yMax, zMin, zMax, ...extra });
let boxes = null;
// 🧱 What a body and a round meet (world.mjs roofBoxes, on the pavilion's disc): the four walls behind the glass (the north one either side of the door), and the plinth.
export function hallBoxes() {
  if (boxes) return boxes;
  const { back: b, tall: t, plinth: P } = HALL, y0 = CY, y1 = CY + t;
  boxes = [
    box(CX - X - b, CX - X, y0, y1, CZ - Z - b, CZ + Z + b, { hallWall: true }),
    box(CX + X, CX + X + b, y0, y1, CZ - Z - b, CZ + Z + b, { hallWall: true }),
    box(CX - X, CX + X, y0, y1, CZ - Z - b, CZ - Z, { hallWall: true }),
    box(CX - X, CX + DOOR[0], y0, y1, CZ + Z, CZ + Z + b, { hallWall: true }),
    box(CX + DOOR[1], CX + X, y0, y1, CZ + Z, CZ + Z + b, { hallWall: true }),
    box(CX - P.half, CX + P.half, y0, y0 + P.tall, CZ - P.half, CZ + P.half, { hallWall: true, plinth: true }),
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
      const sx = i % 2 ? -1 : 1, sz = j % 2 ? -1 : 1; // (about the hall's middle: x goes to CX + i·WIDE + sx·(x − CX))
      cells.push({ ox: CX + i * HALL.wide - sx * CX, oz: CZ + j * HALL.long - sz * CZ, sx, sz, dim: MIRROR ** (Math.abs(i) + Math.abs(j)), n: Math.abs(i) + Math.abs(j) });
    }
  return cells.sort((a, b) => a.n - b.n || Math.hypot(a.ox, a.oz) - Math.hypot(b.ox, b.oz));
}

// 🎨 The hall as it is drawn (view.mjs), as dive's cliff is: `box(cx, cy, cz, w, h, d, sides, darker sides, top)`, `quad(a, b, c, d, color)`.
const FLOOR = 0xd8d4cc, FLOOR_JOINT = 0xbdb8ae, STEEL = 0x6d737a, STEEL_DARK = 0x4a4f55, STEEL_LIT = 0x9aa1a8,
  PLINTH = 0xf2f0ea, PLINTH_SIDE = 0xdcd9d1, BACKING = 0x15171a, INSIDE_DIM = 0x8a8780, GLASS_OUT = 0x5d7482, GLASS_OUT_DARK = 0x3f515c, GLASS_SKY = 0x9fb9c8;

// The inside: the floor, the plinth and the steel grid over the glass, all within the walls' faces (so a cell of the unfolded hall never reaches into the next).
export function paintHallInside({ box: draw, quad }) {
  const { frame: f, deep: d, rows, tall, plinth: P } = HALL;
  // A floor of pale stone in squares of a metre.
  for (let x = -X; x < X - 1e-6; x += 1) for (let z = -Z; z < Z - 1e-6; z += 1)
    quad([CX + x, CY, CZ + z], [CX + x, CY, CZ + z + 1], [CX + x + 1, CY, CZ + z + 1], [CX + x + 1, CY, CZ + z], (Math.round(x + X) + Math.round(z + Z)) % 2 ? FLOOR : FLOOR_JOINT);
  draw(CX, CY + P.tall / 2, CZ, P.half * 2, P.tall, P.half * 2, PLINTH, PLINTH_SIDE, PLINTH);
  for (const w of WALLS) {
    const n = HALL.cols[w.axis], step = (2 * w.span) / n, c = w.at + (w.inward * d) / 2;
    const bar = (along, y, a, h) => w.axis === 'x' ? draw(c, CY + y, w.mid + along, d, h, a, STEEL, STEEL_DARK, STEEL_LIT) : draw(w.mid + along, CY + y, c, a, h, d, STEEL, STEEL_DARK, STEEL_LIT);
    // Upright bars between the panes and at the corners; a rail at the foot, between the rows and along the top. (At the door the foot rail is left out: it is a threshold, stepped over.)
    for (let k = 0; k <= n; k++) bar(-w.span + k * step, tall / 2, f, tall);
    if (w === WALLS[3]) { bar((-X + DOOR[0]) / 2, rows[0][0] / 2, DOOR[0] + X, rows[0][0]); bar((DOOR[1] + X) / 2, rows[0][0] / 2, X - DOOR[1], rows[0][0]); }
    else bar(0, rows[0][0] / 2, 2 * w.span, rows[0][0]);
    bar(0, rows[0][1], 2 * w.span, f);
    bar(0, (rows[1][1] + tall) / 2, 2 * w.span, tall - rows[1][1]);
  }
}
// What a broken pane shows from inside: the black wall it was fixed to, a hair behind its glass, ragged with the glass left in its edges.
export function paintBroken({ quad, tri }, i) {
  const q = PANES[i], at = q.at - q.inward * 0.004;
  const point = (along, y, off = 0) => (q.axis === 'x' ? [at + off, y, along] : [along, y, at + off]);
  // (The hole itself is the view's: what is behind it, drawn straight through: view.mjs.)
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
// The outside, for an eye that is not in the hall (round it, over it, or anywhere else in the room): the walls with two-way glass on their outer faces, the door's two panes of it with nothing behind them, and the panes inside seen from over the top as dark glass.
export function paintHallOutside({ box: draw, quad }, broken = []) {
  const { back: b, tall: t } = HALL, y = CY + t / 2;
  for (const [x, z, w, d] of [[CX - X - b / 2, CZ, b, 2 * Z + 2 * b], [CX + X + b / 2, CZ, b, 2 * Z + 2 * b], [CX, CZ - Z - b / 2, 2 * X, b],
    [CX + (DOOR[0] - X) / 2, CZ + Z + b / 2, DOOR[0] + X, b], [CX + (DOOR[1] + X) / 2, CZ + Z + b / 2, X - DOOR[1], b]])
    draw(x, y, z, w, t, d, GLASS_OUT, GLASS_OUT_DARK, STEEL_LIT);
  // The door's frame, and its glass on its outer face.
  for (const x of DOOR) draw(CX + x, y, CZ + Z + b / 2, 0.06, t, b + 0.02, STEEL, STEEL_DARK, STEEL_LIT);
  draw(CX + (DOOR[0] + DOOR[1]) / 2, CY + t - 0.04, CZ + Z + b / 2, DOOR[1] - DOOR[0], 0.08, b + 0.02, STEEL, STEEL_DARK, STEEL_LIT);
  const gone = new Set(broken);
  PANES.forEach((q, i) => {
    const at = q.door ? q.at + 0.004 : q.at + q.inward * 0.002, point = (along, y) => (q.axis === 'x' ? [at, y, along] : [along, y, at]);
    quad(point(q.a0, q.y0), point(q.a1, q.y0), point(q.a1, q.y1), point(q.a0, q.y1), gone.has(i) ? INSIDE_DIM : (i + q.side) % 2 ? GLASS_SKY : GLASS_OUT);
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
    const size = k < 5 ? 0.24 + roll() * 0.24 : 0.05 + roll() ** 2 * 0.22, far = roll() ** 1.5 * 0.45; // (a few big pieces, 2026-12-10, @jeffrey: "we can do larger pieces too")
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
    if (Math.abs(s.x - CX) > X - 0.04) { s.x = CX + Math.sign(s.x - CX) * (X - 0.04); s.vx *= -0.3; }
    if (Math.abs(s.z - CZ) > Z - 0.04) { s.z = CZ + Math.sign(s.z - CZ) * (Z - 0.04); s.vz *= -0.3; }
    // The plinth's top, or the floor.
    const P = HALL.plinth, ground = CY + (Math.abs(s.x - CX) < P.half && Math.abs(s.z - CZ) < P.half ? P.tall : 0);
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

// 🏷️ Whether the hall's walls stand between two points (a label over a thing and the eye that would read it): a label is not seen through a wall, nor through the glass, from either side.
export function hallHides(a, b) {
  for (const w of hallBoxes()) {
    let t0 = 0, t1 = 1;
    for (const [k, lo, hi] of [['x', w.xMin, w.xMax], ['y', w.yMin, w.yMax], ['z', w.zMin, w.zMax]]) {
      const d = b[k] - a[k];
      if (Math.abs(d) < 1e-9) { if (a[k] < lo || a[k] > hi) { t0 = 2; break; } continue; }
      let u = (lo - a[k]) / d, v = (hi - a[k]) / d;
      if (u > v) [u, v] = [v, u];
      t0 = Math.max(t0, u); t1 = Math.min(t1, v);
      if (t0 > t1) break;
    }
    if (t0 <= t1 && t0 < 1) return true;
  }
  return false;
}
