// 🧶 Fur in shells (2026-12-22, @jeffrey: "can it be more furry and less boxy
// … soft and fluffffy … airy and soft … hair sim thats more soft shader like
// furr"). A furred body is drawn again a few times, each time further out
// along its rounded surface. Each of those shells is soft and see-through
// (fur-shader.mjs), and less of it is there the further out it is, so the
// body's outline thins away into the air.
//
// The hair has weight. Every place on the body has one tip, and the tip
// follows its root a moment late: it hangs a little, it is swept back when
// the body runs, a leg's fur trails the leg, and it never lies still. The
// shells between the skin and the tips bend along that hair.
//
// Which parts are furred, and how long, is the body's own source:
// `(fur .05 …)` round the parts in KidLisp (object-language.mjs sourceFurs).
// A part grows shells when it is furred and wears a running coat
// (`(material $code)`); its density is for strands (sourceHair), not shells.
// The fur takes its colours from that coat as it runs, one colour a place on
// the body and smooth between them, so the markings go up through it softly.
// Nothing here knows whose fur it is.
import { SKIN_FLOATS, FUR_SURFACE, FUR_SHELLS } from './skin.mjs';

export const FUR = Object.freeze({
  shells: FUR_SHELLS, // how many there can be: fewer are drawn from further off
  tuft: .016, // metres of the body to one tuft
  follow: 13, // how fast a tip comes after its root, a second
  hang: .2, // how much of its length a hair hangs by
  sway: .07, // … and moves by in still air
  shiver: .09, // … and trembles by (a purr)
  long: 1.3, // a hair pulled out behind is no longer than this many of its lengths
  out: .4, // … and its tip is never nearer the skin than this much of its length
});
// The tag of shell `n` (1 nearest the skin): skin.mjs, read by the card.
export const furTag = (n) => FUR_SURFACE - (n - 1);
// Which shells to draw from `distance` metres: all of them close by, none far off.
const ALL = Array.from({ length: FUR_SHELLS }, (_, n) => n + 1);
export const furShells = (distance) => distance < 7 ? ALL : distance < 16 ? [2, 4, 6, 8] : distance < 30 ? [4, 8] : [];

// The colour of a coat's picture round u, v (0 … 1), each 0 … 1; white with no picture.
// (Nine texels a little apart, so a thin marking is a soft patch in the fur and not a speck at one root.)
function coatAt(coat, u, v, out) {
  out[0] = out[1] = out[2] = 1;
  if (!coat?.pixels) return;
  let r = 0, g = 0, b = 0;
  for (let dy = -1; dy <= 1; dy++) for (let dx = -1; dx <= 1; dx++) {
    const x = Math.min(coat.width - 1, Math.max(0, Math.floor((u + dx * .012) * coat.width))), y = Math.min(coat.height - 1, Math.max(0, Math.floor((v + dy * .012) * coat.height)));
    const i = (y * coat.width + x) * 4;
    r += coat.pixels[i]; g += coat.pixels[i + 1]; b += coat.pixels[i + 2];
  }
  out[0] = r / 2295; out[1] = g / 2295; out[2] = b / 2295;
}

// The shells of one body. `rest` is its frame at rest (object-language.mjs
// sourceFrame) and `furs` its fur by part (sourceFurs): a furred part with a
// place on the coat (`wraps`) grows shells out to its fur's length.
// Returns shells(frame, picks, how) → a model of those shells in this
// frame's pose, eighteen numbers a triangle, with its skin (skin.mjs), or
// null for a body with no fur. `how`: time (seconds, for the hair's motion),
// flow (the air past the body in its own space, in hair lengths: x, y, z),
// shiver (0 … 1), coat (the coat's picture: width, height, pixels).
// The buffers are kept and written over.
export function createFurCoat(rest, furs) {
  const v = rest.vertices, parts = [], reach = [], place = [];
  let corners = 0, groups = 0;
  for (const [part, wrap] of rest.wraps || []) {
    const range = rest.ranges[part];
    if (!range || !wrap || !furs?.[part]) continue;
    const [start, end] = range, seen = new Map();
    const group = new Int32Array((end - start) / 6), tufts = new Float32Array((end - start) / 3);
    for (let i = start, k = 0; i < end; i += 18) {
      // (Tufts are counted across the body at rest, on whichever way each face looks most.)
      const ux = v[i + 6] - v[i], uy = v[i + 7] - v[i + 1], uz = v[i + 8] - v[i + 2], wx = v[i + 12] - v[i], wy = v[i + 13] - v[i + 1], wz = v[i + 14] - v[i + 2];
      const nx = Math.abs(uy * wz - uz * wy), ny = Math.abs(uz * wx - ux * wz), nz = Math.abs(ux * wy - uy * wx);
      const [a, b] = nx >= ny && nx >= nz ? [2, 1] : ny >= nz ? [0, 2] : [0, 1];
      for (let c = i; c < i + 18; c += 6, k++) {
        // Corners at one place on a part are one hair's root, so a shell has no gaps where two faces meet.
        const key = Math.round(v[c] * 4e3) + ',' + Math.round(v[c + 1] * 4e3) + ',' + Math.round(v[c + 2] * 4e3);
        if (!seen.has(key)) { seen.set(key, groups++); reach.push(furs[part].length); place.push(wrap[k * 2], wrap[k * 2 + 1]); }
        group[k] = seen.get(key);
        tufts[k * 2] = v[c + a] / FUR.tuft; tufts[k * 2 + 1] = -v[c + b] / FUR.tuft;
      }
    }
    parts.push({ start, end, group, tufts });
    corners += (end - start) / 6;
  }
  if (!corners) return null;
  const tris = corners / 3, made = new Map(), ink = [0, 0, 0];
  const lean = new Float32Array(groups * 3), root = new Float32Array(groups * 3), tip = new Float32Array(groups * 3), bend = new Float32Array(groups * 3);
  const tint = new Float32Array(groups * 3), shared = new Float32Array(groups);
  let last = null;
  return function shells(frame, picks, { time = 0, flow = null, shiver = 0, coat = null } = {}) {
    if (!picks.length) return null;
    const p = frame.vertices, id = picks.join();
    let m = made.get(id);
    if (!m) {
      // (The skin never changes: how far out each shell is, and which tuft each corner is at.)
      m = { vertices: new Float32Array(tris * 18 * picks.length), skin: new Float32Array(tris * SKIN_FLOATS * picks.length) };
      let s = 0;
      for (const n of picks) for (const { tufts } of parts) for (let t = 0; t < tufts.length; t += 6) {
        m.skin[s++] = furTag(n);
        for (let k = 0; k < 6; k++) m.skin[s++] = tufts[t + k];
      }
      made.set(id, m);
    }
    // Each root in this pose: where it is, which way is out (its faces' own ways out, added up), and its colour.
    lean.fill(0); tint.fill(0); shared.fill(0);
    for (const { start, end, group } of parts) {
      let cx = 0, cy = 0, cz = 0;
      for (let i = start; i < end; i += 6) { cx += p[i]; cy += p[i + 1]; cz += p[i + 2]; }
      const count = (end - start) / 6;
      cx /= count; cy /= count; cz /= count;
      for (let i = start, k = 0; i < end; i += 18, k += 3) {
        const ux = p[i + 6] - p[i], uy = p[i + 7] - p[i + 1], uz = p[i + 8] - p[i + 2];
        const wx = p[i + 12] - p[i], wy = p[i + 13] - p[i + 1], wz = p[i + 14] - p[i + 2];
        let nx = uy * wz - uz * wy, ny = uz * wx - ux * wz, nz = ux * wy - uy * wx;
        // (Out is away from the middle of the part, whichever way the face was wound.)
        const mx = (p[i] + p[i + 6] + p[i + 12]) / 3 - cx, my = (p[i + 1] + p[i + 7] + p[i + 13]) / 3 - cy, mz = (p[i + 2] + p[i + 8] + p[i + 14]) / 3 - cz;
        if (nx * mx + ny * my + nz * mz < 0) { nx = -nx; ny = -ny; nz = -nz; }
        for (let c = 0; c < 3; c++) {
          const g = group[k + c] * 3, o = i + c * 6;
          lean[g] += nx; lean[g + 1] += ny; lean[g + 2] += nz;
          root[g] = p[o]; root[g + 1] = p[o + 1]; root[g + 2] = p[o + 2];
          tint[g] += p[o + 3]; tint[g + 1] += p[o + 4]; tint[g + 2] += p[o + 5];
          shared[g / 3]++;
        }
      }
    }
    // The hair: each tip goes after where it would rest, and is held to a hair's length of its root.
    const fresh = last === null || time < last || time - last > .3, pull = fresh ? 1 : 1 - Math.exp(-FUR.follow * Math.min(.1, time - last));
    last = time;
    for (let g = 0, n = 0; g < lean.length; g += 3, n++) {
      const l = Math.hypot(lean[g], lean[g + 1], lean[g + 2]) || 1, r = reach[n];
      const ox = lean[g] /= l, oy = lean[g + 1] /= l, oz = lean[g + 2] /= l;
      coatAt(coat, place[n * 2], place[n * 2 + 1], ink);
      const lit = 1 / (shared[n] || 1);
      tint[g] *= lit * ink[0]; tint[g + 1] *= lit * ink[1]; tint[g + 2] *= lit * ink[2];
      const air = FUR.sway + FUR.shiver * shiver, beat = time * (2.1 + 16 * shiver) + root[g] * 9 + root[g + 2] * 7 + root[g + 1] * 5;
      const tx = (ox + (flow?.[0] || 0) + air * Math.sin(beat)) * r, ty = (oy - FUR.hang + (flow?.[1] || 0) + air * .5 * Math.sin(beat * 1.3 + 2)) * r,
        tz = (oz + (flow?.[2] || 0) + air * Math.cos(beat * .8)) * r;
      let bx = tx, by = ty, bz = tz;
      if (!fresh) {
        bx = tip[g] - root[g]; by = tip[g + 1] - root[g + 1]; bz = tip[g + 2] - root[g + 2];
        bx += (tx - bx) * pull; by += (ty - by) * pull; bz += (tz - bz) * pull;
      }
      const long = Math.hypot(bx, by, bz), most = FUR.long * r;
      if (long > most) { bx *= most / long; by *= most / long; bz *= most / long; }
      const off = bx * ox + by * oy + bz * oz, least = FUR.out * r;
      if (off < least) { bx += ox * (least - off); by += oy * (least - off); bz += oz * (least - off); }
      tip[g] = root[g] + bx; tip[g + 1] = root[g + 1] + by; tip[g + 2] = root[g + 2] + bz;
      // (A hair leaves the skin straight out and bends to its tip.)
      bend[g] = bx - ox * r; bend[g + 1] = by - oy * r; bend[g + 2] = bz - oz * r;
    }
    const out = m.vertices;
    let o = 0;
    for (const n of picks) {
      const far = n / FUR.shells, bent = far * far;
      for (const { start, end, group } of parts) for (let i = start, k = 0; i < end; i += 6, k++) {
        const g = group[k] * 3, straight = reach[group[k]] * far;
        out[o++] = p[i] + lean[g] * straight + bend[g] * bent;
        out[o++] = p[i + 1] + lean[g + 1] * straight + bend[g + 1] * bent;
        out[o++] = p[i + 2] + lean[g + 2] * straight + bend[g + 2] * bent;
        out[o++] = tint[g]; out[o++] = tint[g + 1]; out[o++] = tint[g + 2];
      }
    }
    return m;
  };
}
