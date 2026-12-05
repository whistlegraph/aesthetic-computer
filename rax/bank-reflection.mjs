// Nearby reflections on the curved marble have distinct ray origins at every
// contact. A world-space colour tile lets all three renderers sample the same hits.
import { bowlHeight, bowlGrade, bowlRay, BOWL_COURT } from './skate-bowl.mjs';
import { skinOf, SKIN_FLOATS } from './skin.mjs';
export const BANK_LAYER = 52,
  BANK_SIZE = 256;
const HALF = 14,
  FAR = 55;
const copingHeight = bowlHeight(HALF, 0, HALF);
const models = new WeakMap();
const empty = () => [Infinity, Infinity, Infinity, -Infinity, -Infinity, -Infinity];
function include(b, q) {
  for (let k = 0; k < 3; k++) {
    b[k] = Math.min(b[k], q[k]);
    b[k + 3] = Math.max(b[k + 3], q[k + 3]);
  }
}
function tree(entries, leafSize) {
  const b = empty();
  for (const o of entries) include(b, o.b);
  if (entries.length <= leafSize) return { b, entries };
  let k = 0;
  for (let i = 1; i < 3; i++) if (b[i + 3] - b[i] > b[k + 3] - b[k]) k = i;
  entries.sort((a, z) => a.b[k] + a.b[k + 3] - z.b[k] - z.b[k + 3]);
  const m = entries.length >> 1;
  return { b, left: tree(entries.slice(0, m), leafSize), right: tree(entries.slice(m), leafSize) };
}
function geometry(mesh) {
  let shape = models.get(mesh);
  if (shape) return shape;
  const tris = [];
  for (let i = 0; i + 17 < mesh.length; i += 18) {
    const b = empty();
    for (let j = i; j <= i + 12; j += 6)
      for (let k = 0; k < 3; k++) {
        b[k] = Math.min(b[k], mesh[j + k]);
        b[k + 3] = Math.max(b[k + 3], mesh[j + k]);
      }
    tris.push({ b, i });
  }
  shape = tree(tris, 12);
  models.set(mesh, shape);
  return shape;
}
function enters(b, r, limit) {
  let lo = 0.012,
    hi = limit;
  for (let k = 0; k < 3; k++) {
    if (Math.abs(r[k + 3]) < 1e-9) {
      if (r[k] < b[k] || r[k] > b[k + 3]) return false;
      continue;
    }
    const s = (b[k] - r[k]) * r[k + 6],
      t = (b[k + 3] - r[k]) * r[k + 6];
    lo = Math.max(lo, Math.min(s, t));
    hi = Math.min(hi, Math.max(s, t));
    if (hi < lo) return false;
  }
  return true;
}
function reciprocals(r) {
  for (let k = 0; k < 3; k++) r[k + 6] = 1 / r[k + 3];
}
function triangles(node, r, mesh, hit) {
  if (!enters(node.b, r, hit.t)) return;
  if (node.left) {
    triangles(node.left, r, mesh, hit);
    triangles(node.right, r, mesh, hit);
    return;
  }
  for (const { i } of node.entries) {
    const ax = mesh[i],
      ay = mesh[i + 1],
      az = mesh[i + 2];
    const bx = mesh[i + 6] - ax,
      by = mesh[i + 7] - ay,
      bz = mesh[i + 8] - az;
    const cx = mesh[i + 12] - ax,
      cy = mesh[i + 13] - ay,
      cz = mesh[i + 14] - az;
    const px = r[4] * cz - r[5] * cy,
      py = r[5] * cx - r[3] * cz,
      pz = r[3] * cy - r[4] * cx;
    const det = bx * px + by * py + bz * pz;
    if (Math.abs(det) < 1e-9) continue;
    const x = r[0] - ax,
      y = r[1] - ay,
      z = r[2] - az,
      u = (x * px + y * py + z * pz) / det;
    if (u < 0 || u > 1) continue;
    const qx = y * bz - z * by,
      qy = z * bx - x * bz,
      qz = x * by - y * bx;
    const v = (r[3] * qx + r[4] * qy + r[5] * qz) / det;
    if (v < 0 || u + v > 1) continue;
    const t = (cx * qx + cy * qy + cz * qz) / det;
    if (t <= 0.012 || t >= hit.t) continue;
    const skin = skinOf(mesh),
      skinAt = (i / 18) * SKIN_FLOATS;
    const tex = skin && skin[skinAt] >= 0 && hit.picture?.(skin[skinAt]);
    let texel = 0;
    if (tex?.pixels) {
      let s = (1 - u - v) * skin[skinAt + 1] + u * skin[skinAt + 3] + v * skin[skinAt + 5];
      let t = (1 - u - v) * skin[skinAt + 2] + u * skin[skinAt + 4] + v * skin[skinAt + 6];
      if (s < -0.001 || s > 1.001 || t < -0.001 || t > 1.001) {
        s -= Math.floor(s);
        t -= Math.floor(t);
      }
      const x = Math.min(tex.width - 1, Math.max(0, Math.floor(s * tex.width)));
      const y = Math.min(tex.height - 1, Math.max(0, Math.floor(t * tex.height)));
      texel = 4 * (y * tex.width + x);
      if (tex.pixels[texel + 3] < 128) continue;
    }
    hit.t = t;
    for (let k = 0; k < 3; k++)
      hit.rgb[k] =
        (tex?.pixels?.[texel + k] ?? 255) *
        ((1 - u - v) * mesh[i + 3 + k] + u * mesh[i + 9 + k] + v * mesh[i + 15 + k]);
  }
}
function intersect(node, r, local, hit) {
  if (!enters(node.b, r, hit.t)) return;
  if (node.left) {
    intersect(node.left, r, local, hit);
    intersect(node.right, r, local, hit);
    return;
  }
  for (const item of node.entries) {
    if (!enters(item.b, r, hit.t)) continue;
    const { m, x, y, z, mesh, shape } = item;
    for (let k = 0; k < 3; k++) {
      local[k] = ((r[0] - x) * m[k] + (r[1] - y) * m[k + 3] + (r[2] - z) * m[k + 6]) * item.invScale;
      local[k + 3] = (r[3] * m[k] + r[4] * m[k + 3] + r[5] * m[k + 6]) * item.invScale;
    }
    reciprocals(local);
    triangles(shape, local, mesh, hit);
  }
}
export class BankReflection {
  constructor(size = BANK_SIZE, picture) {
    this.picture = picture;
    this.width = this.height = size;
    this.pixels = new Uint8ClampedArray(size * size * 4);
    this.instances = [];
    this.surface = new Float32Array(size * size * 6);
    this.bank = [];
    this.flat = [];
    for (let j = 0; j < size; j++)
      for (let i = 0; i < size; i++) {
        const x = (((i + 0.5) / size) * 2 - 1) * HALF,
          z = (((j + 0.5) / size) * 2 - 1) * HALF,
          rad = Math.hypot(x, z);
        if (rad > HALF) continue;
        const grade = bowlGrade(rad),
          k = 1 / Math.hypot(1, grade),
          at = j * size + i;
        this.surface.set(
          [x, bowlHeight(x, z, HALF), z, (-grade * k * x) / (rad || 1), k, (-grade * k * z) / (rad || 1)],
          at * 6,
        );
        (rad > BOWL_COURT ? this.bank : this.flat).push(at);
      }
  }
  add(mesh, x = 0, y = 0, z = 0, yaw = 0, pitch = 0, scale = 1, roll = 0) {
    if (!mesh?.length || !scale) return;
    const shape = geometry(mesh),
      b = shape.b,
      c = Math.cos(yaw),
      s = Math.sin(yaw),
      p = Math.cos(pitch),
      q = Math.sin(pitch),
      a = Math.cos(roll),
      d = Math.sin(roll);
    const m = [
      c * a + s * q * d,
      s * q * a - c * d,
      s * p,
      p * d,
      p * a,
      -q,
      -s * a + c * q * d,
      c * q * a + s * d,
      c * p,
    ];
    const center = [x, y, z],
      bounds = empty();
    for (let k = 0; k < 3; k++) {
      let middle = center[k],
        radius = 0;
      for (let j = 0; j < 3; j++) {
        const v = m[3 * k + j] * scale;
        middle += v * (b[j] + b[j + 3]) * 0.5;
        radius += Math.abs(v) * (b[j + 3] - b[j]) * 0.5;
      }
      bounds[k] = middle - radius;
      bounds[k + 3] = middle + radius;
    }
    if (
      bounds[1] > FAR ||
      bounds[4] < -0.02 ||
      bounds[0] > FAR ||
      bounds[2] > FAR ||
      bounds[3] < -FAR ||
      bounds[5] < -FAR
    )
      return;
    this.instances.push({ mesh, shape, b: bounds, m, x, y, z, invScale: 1 / scale });
  }
  // ⏱️ One pass traces every texel of the bank from one eye. Given a budget
  // (ms) a pass is spread over as many frames as it needs: the eye and the
  // things round the bowl are taken when it begins, the texels go to a back
  // tile, and the tile is shown (`fresh`) only when the pass is done. So the
  // cost of a frame stays the budget however much stands round the bowl,
  // and the reflection is a few frames behind the eye. With no budget a
  // pass is the whole of one call, as before.
  render(camera, includeFlat = false, budgetMs = Infinity) {
    const began = performance.now();
    this.fresh = false;
    if (!this.pass) {
      if (!this.instances.length) {
        // Nothing near: an empty tile, shown once.
        if (this.shown !== 0) { this.pixels.fill(0); this.shown = 0; this.fresh = true; }
        return this;
      }
      const stretch = camera.stretch || 1;
      this.pass = {
        e: { x: camera.eye.x, y: camera.eye.y, z: camera.eye.z },
        f: [...camera.forward], right: [...camera.right], up: [...camera.up],
        sx: camera.sx * stretch, sy: camera.sy * stretch, shiftX: camera.shiftX || 0, shiftY: camera.shiftY || 0, card: !!camera.card,
        scene: tree(this.instances.slice(), 3),
        list: includeFlat ? this.bank.concat(this.flat) : this.bank,
        at: 0,
      };
      this.back ||= new Uint8ClampedArray(this.pixels.length);
    }
    this.instances.length = 0;
    const { e, f, right, up, sx, sy, shiftX, shiftY, card, scene, list } = this.pass;
    const ray = this.ray ||= new Float64Array(9), local = this.local ||= new Float64Array(9),
      hit = this.hit ||= { t: 0, rgb: [0, 0, 0], picture: this.picture }, s = this.surface, out = this.back;
    let n = this.pass.at;
    while (n < list.length) {
      // (The clock is read every 128 texels: a texel costs microseconds.)
      if ((n & 127) === 0 && n !== this.pass.at && performance.now() - began > budgetMs) break;
      const at = list[n++], i = at * 6, k = at * 4;
      out[k + 3] = 0;
      const dx = s[i] - e.x, dy = s[i + 1] - e.y, dz = s[i + 2] - e.z;
      const depth = dx * f[0] + dy * f[1] + dz * f[2];
      if (depth <= 0.04) continue;
      // Canvas can use a wide distorted lens; only its rear hemisphere is culled.
      if (card && (Math.abs(((dx * right[0] + dy * right[1] + dz * right[2]) * sx) / depth + shiftX) > 1.15 ||
          Math.abs(((dx * up[0] + dy * up[1] + dz * up[2]) * sy) / depth + shiftY) > 1.15)) continue;
      const nx = s[i + 3], ny = s[i + 4], nz = s[i + 5], dot = dx * nx + dy * ny + dz * nz;
      if (dot >= 0) continue;
      const len = 1 / Math.hypot(dx, dy, dz);
      ray[0] = s[i]; ray[1] = s[i + 1]; ray[2] = s[i + 2];
      ray[3] = (dx - 2 * dot * nx) * len;
      ray[4] = (dy - 2 * dot * ny) * len;
      ray[5] = (dz - 2 * dot * nz) * len;
      reciprocals(ray);
      hit.t = FAR;
      intersect(scene, ray, local, hit);
      if (hit.t >= FAR) continue;
      // Even an ascending ray from the court can meet the raised coping.
      if ((ray[4] < 0 || ray[1] < copingHeight) &&
        bowlRay({ x: ray[0] + ray[3] * 0.04, y: ray[1] + ray[4] * 0.04 + 0.008, z: ray[2] + ray[5] * 0.04 },
          { x: ray[3], y: ray[4], z: ray[5] }, hit.t - 0.04, HALF)) continue;
      out[k] = hit.rgb[0]; out[k + 1] = hit.rgb[1]; out[k + 2] = hit.rgb[2]; out[k + 3] = 255;
    }
    this.pass.at = n;
    if (n >= list.length) {
      // Done: the back tile is shown, and the next call begins again from the eye as it is then.
      // (Copied, not swapped: the canvas host keeps the tile it was handed.)
      if (!includeFlat) for (const at of this.flat) out[at * 4 + 3] = 0;
      this.pixels.set(out);
      this.pass = null; this.shown = 1; this.fresh = true;
    }
    return this;
  }
}
