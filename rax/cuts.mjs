// ✂️ Cuts (2026-12-13, @jeffrey: "being able to remove sections of geometry
// like this from rax using the agent here without rebooting all of rax …
// users seeing that geometry being destroyed or like segmented off or getting
// a warning"; of the two ways offered, "Any Region"). A cut is a box of the
// room's own metres. The keeper's agent asks for one (server.mjs /cut,
// bin/cut.mjs); the room is warned for `CUT.warn` seconds while the box stands
// cordoned off, and from its tick `at` whatever of the room's fixed geometry
// is inside it is gone: its solids (carve, here), the floor under it (holeAt:
// world.mjs move) and what is drawn of it (view.mjs buildArena). The match
// holds the list and sends it in every snapshot, so the server and every
// page carve the same room. Nothing is restarted and nothing is kept past a
// restart: a cut that should stay is then taken out of the code.
export const CUT = Object.freeze({ warn: 10, most: 8, least: 0.2, reach: 80 });

const SIDES = [['xMin', 'xMax'], ['yMin', 'yMax'], ['zMin', 'zMax']];
const round = (n) => Math.round(n * 100) / 100;

// A cut as it is kept, from what was asked: `{ x, y, z, w, h, d }` (its middle and its size) or its six sides. null when it is no box of a fair size.
export function cutBox(raw, id, at) {
  if (!raw || typeof raw !== 'object') return null;
  const box = {};
  for (const [k, [lo, hi]] of SIDES.entries()) {
    const mid = raw['xyz'[k]], size = raw['whd'[k]];
    const a = Number.isFinite(mid) && Number.isFinite(size) ? mid - size / 2 : raw[lo], b = Number.isFinite(mid) && Number.isFinite(size) ? mid + size / 2 : raw[hi];
    if (!Number.isFinite(a) || !Number.isFinite(b) || b - a < CUT.least || Math.abs(a) > CUT.reach || Math.abs(b) > CUT.reach) return null;
    box[lo] = round(a); box[hi] = round(b);
  }
  return { id: String(id), at, ...box };
}

// 🧱 An addition is the other way round (2026-12-13, @jeffrey: "and live addition too should be possible via agent this is rax architecture / building"): a box of the same kind, with a colour, that is solid and drawn from its tick. Until then it stands as a pale frame, and the room is warned as it is of a cut. Additions are put in before the cuts are taken out, so a later cut goes through one.
export function addBox(raw, id, at) {
  const box = cutBox(raw, id, at);
  if (!box) return null;
  const color = Number.isInteger(raw.color) && raw.color >= 0 && raw.color <= 0xffffff ? raw.color : 0x8d9098;
  return { ...box, color };
}
// What a body meets of the additions: each a box, and its top a floor to stand on.
const addedTo = new WeakMap();
export function withAdds(boxes, adds) {
  if (!adds?.length) return boxes;
  const kept = addedTo.get(boxes);
  if (kept && (kept.adds === adds || kept.key === cutKey(adds))) return kept.out;
  const out = [...boxes];
  for (const { id, xMin, xMax, yMin, yMax, zMin, zMax } of adds) {
    const b = { type: 'box', added: id, xMin, xMax, yMin, yMax, zMin, zMax };
    out.push(b, { ...b, yMin: yMax - 0.03, platform: true });
  }
  addedTo.set(boxes, { key: cutKey(adds), adds, out });
  return out;
}
// A room's solids as they stand: the additions in, then the cuts out.
export const rebuilt = (boxes, adds, cuts) => carve(withAdds(boxes, adds), cuts);
// 🎨 An addition drawn: a box in its colour, its top a little lighter.
export function drawAdd({ box }, c) {
  const lift = (n) => Math.min(255, n + 26), top = (lift(c.color >> 16 & 255) << 16) | (lift(c.color >> 8 & 255) << 8) | lift(c.color & 255);
  box((c.xMin + c.xMax) / 2, (c.yMin + c.yMax) / 2, (c.zMin + c.zMax) / 2, c.xMax - c.xMin, c.yMax - c.yMin, c.zMax - c.zMin, c.color, c.color, top);
}

// The cuts that have happened by `tick`, and those the room is still warned of.
export const cutsDone = (cuts, tick) => (cuts?.length ? cuts.filter((c) => c.at <= tick) : []);
export const cutsComing = (cuts, tick) => (cuts?.length ? cuts.filter((c) => c.at > tick) : []);
export const cutKey = (cuts) => (cuts?.length ? cuts.map((c) => `${c.id}@${c.at}`).join(',') : '');

export const inCut = (cuts, x, y, z) => !!cuts?.length && cuts.some((c) => x >= c.xMin && x <= c.xMax && y >= c.yMin && y <= c.yMax && z >= c.zMin && z <= c.zMax);
// The floor at (x, z), `y` high, is open: a cut takes that spot of it. (`slab.holes` is put there by carve.)
export const holeAt = (slab, x, z, y) => inCut(slab?.holes, x, y, z);

// What is left of one box with one cut taken out of it: up to six boxes round the cut.
function without(b, c) {
  if (b.xMax <= c.xMin || b.xMin >= c.xMax || b.yMax <= c.yMin || b.yMin >= c.yMax || b.zMax <= c.zMin || b.zMin >= c.zMax) return [b];
  const out = [];
  let rest = b;
  for (const [lo, hi] of SIDES) {
    if (rest[lo] < c[lo]) { out.push({ ...rest, [hi]: c[lo] }); rest = { ...rest, [lo]: c[lo] }; }
    if (rest[hi] > c[hi]) { out.push({ ...rest, [lo]: c[hi] }); rest = { ...rest, [hi]: c[hi] }; }
  }
  return out; // (`rest` is inside the cut)
}

// A room's solids with the cuts taken out. The block itself (a slab: its floor is a height, not a box) keeps its shape and is given the cuts as `holes`; water and hung planets are left as they are.
const carved = new WeakMap();
export function carve(boxes, cuts) {
  if (!cuts?.length) return boxes;
  const kept = carved.get(boxes);
  if (kept && (kept.cuts === cuts || kept.key === cutKey(cuts))) return kept.out;
  const key = cutKey(cuts);
  const out = [];
  for (const b of boxes) {
    if (b.slab) { out.push({ ...b, holes: cuts }); continue; }
    if (b.type !== 'box' || b.water || b.ball) { out.push(b); continue; }
    let parts = [b];
    for (const c of cuts) parts = parts.flatMap((p) => without(p, c));
    out.push(...parts);
  }
  carved.set(boxes, { key, cuts, out });
  return out;
}

// 🎨 What is drawn (view.mjs buildArena): a mesh's own `box`, `quad` and `tri` with the cuts taken out. A box is carved as a solid is; a face goes when its middle is inside a cut. `only`: the other way round, what was inside, for the piece that falls away.
export function cutMesh(mesh, cuts, only = false) {
  const gone = (...points) => {
    let x = 0, y = 0, z = 0;
    for (const p of points) { x += p[0]; y += p[1]; z += p[2]; }
    return inCut(cuts, x / points.length, y / points.length, z / points.length) !== only;
  };
  return {
    ...mesh,
    tri: (a, b, c, ...rest) => gone(a, b, c) ? undefined : mesh.tri(a, b, c, ...rest),
    quad: (a, b, c, d, ...rest) => gone(a, b, c, d) ? undefined : mesh.quad(a, b, c, d, ...rest),
    box: (x, y, z, w, h, d, ...rest) => {
      const whole = { xMin: x - w / 2, xMax: x + w / 2, yMin: y - h / 2, yMax: y + h / 2, zMin: z - d / 2, zMax: z + d / 2 };
      let parts = [whole];
      if (only) parts = cuts.flatMap((c) => (whole.xMax <= c.xMin || whole.xMin >= c.xMax || whole.yMax <= c.yMin || whole.yMin >= c.yMax || whole.zMax <= c.zMin || whole.zMin >= c.zMax) ? []
        : [{ xMin: Math.max(whole.xMin, c.xMin), xMax: Math.min(whole.xMax, c.xMax), yMin: Math.max(whole.yMin, c.yMin), yMax: Math.min(whole.yMax, c.yMax), zMin: Math.max(whole.zMin, c.zMin), zMax: Math.min(whole.zMax, c.zMax) }]);
      else for (const c of cuts) parts = parts.flatMap((p) => without(p, c));
      if (parts.length === 1 && parts[0] === whole) return mesh.box(x, y, z, w, h, d, ...rest);
      for (const p of parts) mesh.box((p.xMin + p.xMax) / 2, (p.yMin + p.yMax) / 2, (p.zMin + p.zMax) / 2, p.xMax - p.xMin, p.yMax - p.yMin, p.zMax - p.zMin, ...rest);
    },
  };
}

// 🚧 The cordon round a cut the room is warned of: bars along the box's twelve edges, in the hazard's two inks.
export function drawCordon({ box }, c, inks = [0xffd23f, 0x16181d]) {
  const t = 0.09, size = [c.xMax - c.xMin, c.yMax - c.yMin, c.zMax - c.zMin], lo = [c.xMin, c.yMin, c.zMin];
  for (let axis = 0; axis < 3; axis++) {
    const n = Math.max(2, Math.round(size[axis] / 0.6)), step = size[axis] / n, [u, v] = [(axis + 1) % 3, (axis + 2) % 3];
    for (const a of [0, 1]) for (const b of [0, 1]) for (let k = 0; k < n; k++) {
      const at = [0, 0, 0], dims = [t, t, t];
      at[axis] = lo[axis] + (k + 0.5) * step; at[u] = lo[u] + a * size[u]; at[v] = lo[v] + b * size[v];
      dims[axis] = step;
      const ink = inks[k % 2];
      box(at[0], at[1], at[2], dims[0], dims[1], dims[2], ink, ink, ink);
    }
  }
}
