// 🪢 The maypole's ribbons as ropes (2026-12-26, @jeffrey: "the maypole
// ribbons need to have collision on the ribbons themselves so they can move
// around one another / cross and stuff ... a more intricate rope / knotting
// type situation"). The room has the one true shape of them. Each is a chain
// of links with a thickness: it lies on the pole, on the ground, on the other
// ribbons and on itself, and rubs where it lies, so what two people plait
// stays plaited until someone goes back the other way.
//
// Nothing passes through anything. A tick is cut into short steps, and two
// links that come near remember which side of each other they are on: found
// on the wrong side, they are put back.
//
// A ribbon in a hand pulls from where it last bends round something, not from
// the crown. That point, and how much ribbon is left from there, go on the
// player (maypole.mjs stepRibbon), so the page predicts from the player alone.
const TAU = 2 * Math.PI;
export const RIBBONS = Object.freeze({
  count: 8, links: 40, length: 18.4, crown: 17.6, ring: .42, // (m: how long, where they start and how far out from the middle of the pole)
  thick: .05, pole: .18, // (their radius, and the pole's)
  steps: 4, passes: 3, gravity: 18, out: 2, // (a loose one stands out from the pole a little)
  rub: .9, stick: .0004, lie: .0025, // (friction; the slip in one step that is no slip at all, in a hand and with nobody at them)
  every: 3, settle: 20, tired: 15, // (ticks between two tellings; ticks of stillness before sleep; s after the last hand they sleep anyway)
  reach: 1.15, // (m from the body to a ribbon it can take)
});
const R = RIBBONS, N = R.links + 1, SEGS = R.count * R.links, LINK = R.length / R.links;
export const RIBBON_LINK = LINK;
const SLIGHT = .06; // (a push hard by a hand or the crown moves the little that can give no further than this lets it)
const mm = n => Math.round(n * 1000) / 1000;
const clamp = (x, lo, hi) => x < lo ? lo : x > hi ? hi : x;
export const ribbonTop = i => [Math.sin(i * TAU / R.count) * R.ring, R.crown, Math.cos(i * TAU / R.count) * R.ring];

// How they hang with nobody at them, one after another as x, y, z.
export function hanging() {
  const at = new Float64Array(R.count * N * 3), lean = R.out / R.gravity, s = 1 / Math.hypot(1, lean);
  for (let i = 0; i < R.count; i++) {
    const a = i * TAU / R.count, x = Math.sin(a), z = Math.cos(a);
    for (let k = 0; k < N; k++) {
      const down = k * LINK * s, floor = R.crown - R.thick, y = Math.min(down, floor), r = R.ring + y * lean + Math.max(0, down - floor) / s, o = (i * N + k) * 3;
      at[o] = x * r; at[o + 1] = R.crown - y; at[o + 2] = z * r;
    }
  }
  return at;
}

// How far apart two links are, at the nearest points of each.
function apart(X, a, b) {
  const ux = X[a + 3] - X[a], uy = X[a + 4] - X[a + 1], uz = X[a + 5] - X[a + 2], vx = X[b + 3] - X[b], vy = X[b + 4] - X[b + 1], vz = X[b + 5] - X[b + 2];
  const wx = X[a] - X[b], wy = X[a + 1] - X[b + 1], wz = X[a + 2] - X[b + 2];
  const uu = ux * ux + uy * uy + uz * uz + 1e-12, uv = ux * vx + uy * vy + uz * vz, vv = vx * vx + vy * vy + vz * vz + 1e-12, uw = ux * wx + uy * wy + uz * wz, vw = vx * wx + vy * wy + vz * wz;
  const det = uu * vv - uv * uv;
  let s = det > 1e-9 * uu * vv ? clamp((uv * vw - vv * uw) / det, 0, 1) : .5, t = (uv * s + vw) / vv;
  if (t < 0) { t = 0; s = clamp(-uw / uu, 0, 1); } else if (t > 1) { t = 1; s = clamp((uv - uw) / uu, 0, 1); }
  const x = wx + ux * s - vx * t, y = wy + uy * s - vy * t, z = wz + uz * s - vz * t;
  return Math.sqrt(x * x + y * y + z * z);
}

export class Ribbons {
  at = hanging();
  was = this.at.slice();
  told = new Float64Array(this.at.length).fill(1e9); // (nothing yet)
  asleep = true;
  still = 0; alone = 0; n = 0;
  held = new Int32Array(R.count).fill(-1); // the node of each that is in a hand
  hand = new Float64Array(R.count * 3);
  // Pairs of links near enough to meet this tick.
  #pairs = new Int32Array(8192); #near = 0;
  #side = new Float32Array(SEGS * SEGS * 3); #seen = new Int32Array(SEGS * SEGS).fill(-9);
  // What touches in one step: a pair or a link and the pole, where along each, which way, and how hard.
  #a = new Int32Array(4096); #b = new Int32Array(4096); #f = new Float64Array(4096 * 7);
  #slabs = Array.from({ length: 48 }, () => new Int32Array(SEGS)); #full = new Int32Array(48);
  #old = new Float32Array(4096 * 3); #wrong = [];
  touching = 0;

  // One tick. `hands` has { i, node, x, y, z } for each ribbon that is held.
  step(hands, dt, watch) {
    const X = this.at, held = this.held.fill(-1);
    for (const h of hands) { held[h.i] = h.node; this.hand.set([h.x, h.y, h.z], h.i * 3); }
    if (hands.length) { this.asleep = false; this.still = this.alone = 0; }
    if (this.asleep) return;
    this.n++;
    this.#look(dt);
    const start = hands.length ? null : X.slice();
    const h = dt / R.steps;
    for (let s = 0; s < R.steps; s++) { this.#move(h, hands.length ? .996 : .992 - Math.min(.05, Math.max(0, this.alone * dt - 6) * .008)); this.#solve(); watch?.(X); }
    if (hands.length) return;
    let most = 0;
    for (let o = 0; o < X.length; o++) most = Math.max(most, Math.abs(X[o] - start[o]));
    this.still = most < .0015 ? this.still + 1 : 0;
    if (this.still > R.settle || ++this.alone * dt > R.tired) { this.asleep = true; this.was.set(X); }
  }

  #far = new Float64Array(SEGS); #box = new Float64Array(SEGS * 5);
  #look(dt) {
    const X = this.at, W = this.was, H = this.hand, far = this.#far, full = this.#full.fill(0), slabs = this.#slabs, high = .5;
    // How far off each link could be met from this tick: as far as it goes in one, and a little.
    for (let i = 0, g = 0; i < R.count; i++) {
      const go = o => Math.sqrt((X[o] - W[o]) ** 2 + (X[o + 1] - W[o + 1]) ** 2 + (X[o + 2] - W[o + 2]) ** 2) * R.steps;
      const at = this.held[i], h = (i * N + at) * 3, pull = at < 0 ? 0 : Math.min(.48, Math.hypot(H[i * 3] - X[h], H[i * 3 + 1] - X[h + 1], H[i * 3 + 2] - X[h + 2]));
      let last = 0;
      for (let k = 0; k < R.links; k++, g++) {
        const next = Math.max(go((i * N + k + 1) * 3), at < 0 ? 0 : k < at ? pull * (k + 1) / at : pull);
        far[g] = R.thick + .05 + Math.min(.5, 1.2 * Math.max(last, next));
        last = next;
      }
    }
    const slab = y => clamp(Math.floor(y / high) + 1, 0, 47), box = this.#box;
    let near = 0;
    for (let i = 0, g = 0; i < R.count; i++) for (let k = 0; k < R.links; k++, g++) {
      const o = (g + i) * 3, m = far[g], v = g * 5; // (a ribbon has one node more than it has links)
      const x = X[o], y = X[o + 1], z = X[o + 2], x2 = X[o + 3], y2 = X[o + 4], z2 = X[o + 5];
      const ax = (x < x2 ? x : x2) - m, bx = (x < x2 ? x2 : x) + m, az = (z < z2 ? z : z2) - m, bz = (z < z2 ? z2 : z) + m;
      const lo = slab((y < y2 ? y : y2) - m), hi = slab((y < y2 ? y2 : y) + m);
      box[v] = ax; box[v + 1] = bx; box[v + 2] = az; box[v + 3] = bz; box[v + 4] = lo;
      for (let s = lo; s <= hi; s++) {
        const list = slabs[s], n = full[s];
        for (let q = 0; q < n; q++) {
          const e = list[q], w = e * 5;
          if (box[w + 1] < ax || box[w] > bx || box[w + 3] < az || box[w + 2] > bz) continue;
          if (s > lo && box[w + 4] < s) continue; // (they met in the slab below)
          const j = e / R.links | 0;
          if (j === i && g - e < 3) continue;
          if (near < 4096 && apart(X, (e + j) * 3, o) <= m + far[e]) { this.#pairs[near * 2] = e; this.#pairs[near * 2 + 1] = g; near++; }
        }
        list[full[s]++] = g;
      }
    }
    this.#near = near;
  }

  #move(h, keep) {
    const X = this.at, W = this.was, H = this.hand, fall = R.gravity * h * h, out = R.out * h * h;
    for (let i = 0; i < R.count; i++) {
      const at = this.held[i];
      for (let k = 1; k < N; k++) {
        const o = (i * N + k) * 3, x = X[o], y = X[o + 1], z = X[o + 2];
        if (k === at) {
          // A hand takes it in at a speed that nothing is jumped over at.
          const dx = H[i * 3] - x, dy = H[i * 3 + 1] - y, dz = H[i * 3 + 2] - z, d = Math.sqrt(dx * dx + dy * dy + dz * dz), go = d > .12 ? .12 / d : 1;
          X[o] += dx * go; X[o + 1] += dy * go; X[o + 2] += dz * go;
        } else {
          let vx = (x - W[o]) * keep, vy = (y - W[o + 1]) * keep, vz = (z - W[o + 2]) * keep;
          const v = Math.sqrt(vx * vx + vy * vy + vz * vz);
          if (v > .1) { const s = .1 / v; vx *= s; vy *= s; vz *= s; }
          const r = Math.sqrt(x * x + z * z) || 1, off = k > at && y > .1 ? out / r : 0;
          X[o] += vx + x * off; X[o + 1] += vy - fall; X[o + 2] += vz + z * off;
        }
        W[o] = x; W[o + 1] = y; W[o + 2] = z;
      }
    }
  }

  // Which links touch now, and which way each is pushed.
  #meet() {
    const X = this.at, F = this.#f, A = this.#a, B = this.#b, side = this.#side, seen = this.#seen, two = R.thick * 2, old = this.#old, wrong = this.#wrong;
    let c = 0;
    wrong.length = 0;
    for (let q = 0; q < this.#near; q++) {
      const e = this.#pairs[q * 2], g = this.#pairs[q * 2 + 1], a = (e + (e / R.links | 0)) * 3, b = (g + (g / R.links | 0)) * 3;
      const ux = X[a + 3] - X[a], uy = X[a + 4] - X[a + 1], uz = X[a + 5] - X[a + 2], vx = X[b + 3] - X[b], vy = X[b + 4] - X[b + 1], vz = X[b + 5] - X[b + 2];
      const wx = X[a] - X[b], wy = X[a + 1] - X[b + 1], wz = X[a + 2] - X[b + 2];
      const uu = ux * ux + uy * uy + uz * uz + 1e-12, uv = ux * vx + uy * vy + uz * vz, vv = vx * vx + vy * vy + vz * vz + 1e-12, uw = ux * wx + uy * wy + uz * wz, vw = vx * wx + vy * wy + vz * wz;
      const det = uu * vv - uv * uv;
      let s = det > 1e-9 * uu * vv ? clamp((uv * vw - vv * uw) / det, 0, 1) : .5, t = (uv * s + vw) / vv;
      if (t < 0) { t = 0; s = clamp(-uw / uu, 0, 1); } else if (t > 1) { t = 1; s = clamp((uv - uw) / uu, 0, 1); }
      let nx = wx + ux * s - vx * t, ny = wy + uy * s - vy * t, nz = wz + uz * s - vz * t;
      let d = Math.sqrt(nx * nx + ny * ny + nz * nz);
      const key = e * SEGS + g, m = key * 3, known = seen[key] >= this.n - 1, across = s > 0 && s < 1 && t > 0 && t < 1;
      const w = q * 3;
      old[w] = known ? side[m] : 0; old[w + 1] = known ? side[m + 1] : 0; old[w + 2] = known ? side[m + 2] : 0;
      seen[key] = this.n;
      if (d < 1e-7) {
        if (!known) continue;
        nx = side[m]; ny = side[m + 1]; nz = side[m + 2]; d = 0;
      } else {
        nx /= d; ny /= d; nz /= d;
        if (known && d < .3 && nx * side[m] + ny * side[m + 1] + nz * side[m + 2] < 0) {
          if (!across) { if (d < .2) continue; }
          else { nx = -nx; ny = -ny; nz = -nz; d = -d; wrong.push(e, g); } // it went through: back it comes
        }
        side[m] = nx; side[m + 1] = ny; side[m + 2] = nz;
      }
      if (d > two + .03 || c >= 3600) continue;
      A[c] = a; B[c] = b;
      const f = c++ * 7;
      F[f] = s; F[f + 1] = t; F[f + 2] = nx; F[f + 3] = ny; F[f + 4] = nz; F[f + 5] = two; F[f + 6] = 0;
    }
    // Beside a crossing on its wrong side, the links next along learn nothing from it.
    for (let v = 0; v < wrong.length; v += 2) for (let q = 0; q < this.#near; q++) {
      const e = this.#pairs[q * 2], g = this.#pairs[q * 2 + 1], w = q * 3, m = (e * SEGS + g) * 3;
      if (Math.abs(e - wrong[v]) > 1 || Math.abs(g - wrong[v + 1]) > 1 || (e === wrong[v] && g === wrong[v + 1])) continue;
      if (old[w] || old[w + 1] || old[w + 2]) { side[m] = old[w]; side[m + 1] = old[w + 1]; side[m + 2] = old[w + 2]; }
    }
    const stand = R.pole + R.thick;
    for (let i = 0; i < R.count; i++) for (let k = 1; k < R.links; k++) {
      const a = (i * N + k) * 3, x = X[a], z = X[a + 2], ux = X[a + 3] - x, uz = X[a + 5] - z;
      const s = clamp(-(x * ux + z * uz) / (ux * ux + uz * uz + 1e-12), 0, 1), nx = x + ux * s, nz = z + uz * s, d = Math.sqrt(nx * nx + nz * nz);
      if (d > stand + .03 || c >= 4096) continue;
      A[c] = a; B[c] = -1;
      const f = c++ * 7;
      F[f] = s; F[f + 1] = 0; F[f + 2] = d ? nx / d : 1; F[f + 3] = 0; F[f + 4] = d ? nz / d : 0; F[f + 5] = stand; F[f + 6] = 0;
    }
    this.touching = c;
  }

  #free = new Float64Array(R.count * N * 3);
  #solve() {
    const X = this.at, W = this.was, F = this.#f, A = this.#a, B = this.#b, free = this.#free.fill(1), stick = this.alone ? R.lie : R.stick;
    for (let i = 0; i < R.count; i++) { free[i * N * 3] = 0; if (this.held[i] >= 0) free[(i * N + this.held[i]) * 3] = 0; }
    this.#meet();
    const c = this.touching;
    for (let pass = 0; pass < R.passes; pass++) {
      // The links give no more than their length: from the hand up to the crown, and back.
      for (let i = 0; i < R.count; i++) for (let q = 0; q < R.links; q++) {
        const a = (i * N + (pass & 1 ? q : R.links - 1 - q)) * 3, b = a + 3, dx = X[b] - X[a], dy = X[b + 1] - X[a + 1], dz = X[b + 2] - X[a + 2], dd = dx * dx + dy * dy + dz * dz;
        if (dd <= LINK * LINK) continue;
        const both = free[a] + free[b];
        if (!both) continue;
        const d = Math.sqrt(dd), over = (d - LINK) / d / both, m = over * free[a], w = over * free[b];
        X[a] += dx * m; X[a + 1] += dy * m; X[a + 2] += dz * m;
        X[b] -= dx * w; X[b + 1] -= dy * w; X[b + 2] -= dz * w;
      }
      for (let q = 0, f = 0; q < c; q++, f += 7) {
        const a = A[q], b = B[q], s = F[f], t = F[f + 1], nx = F[f + 2], ny = F[f + 3], nz = F[f + 4], r = 1 - s, l = 1 - t;
        let gap = (X[a] * r + X[a + 3] * s) * nx + (X[a + 1] * r + X[a + 4] * s) * ny + (X[a + 2] * r + X[a + 5] * s) * nz;
        let give = free[a] * r * r + free[a + 3] * s * s;
        if (b >= 0) { gap -= (X[b] * l + X[b + 3] * t) * nx + (X[b + 1] * l + X[b + 4] * t) * ny + (X[b + 2] * l + X[b + 5] * t) * nz; give += free[b] * l * l + free[b + 3] * t * t; }
        const in_ = F[f + 5] - gap;
        if (in_ <= 0 || give < 1e-6) continue;
        if (give < SLIGHT) give = SLIGHT;
        F[f + 6] += in_;
        // (written out here: it is most of the work)
        const by = in_ / give;
        let m = by * r * free[a];
        X[a] += nx * m; X[a + 1] += ny * m; X[a + 2] += nz * m;
        m = by * s * free[a + 3];
        X[a + 3] += nx * m; X[a + 4] += ny * m; X[a + 5] += nz * m;
        if (b < 0) continue;
        m = by * l * free[b];
        X[b] -= nx * m; X[b + 1] -= ny * m; X[b + 2] -= nz * m;
        m = by * t * free[b + 3];
        X[b + 3] -= nx * m; X[b + 4] -= ny * m; X[b + 5] -= nz * m;
      }
    }
    // They rub where they lie: a slip smaller than the press behind it is none.
    for (let q = 0, f = 0; q < c; q++, f += 7) {
      const hard = F[f + 6];
      if (!hard) continue;
      const a = A[q], b = B[q], s = F[f], t = F[f + 1], nx = F[f + 2], ny = F[f + 3], nz = F[f + 4], r = 1 - s, l = 1 - t;
      let dx = (X[a] - W[a]) * r + (X[a + 3] - W[a + 3]) * s, dy = (X[a + 1] - W[a + 1]) * r + (X[a + 4] - W[a + 4]) * s, dz = (X[a + 2] - W[a + 2]) * r + (X[a + 5] - W[a + 5]) * s;
      let give = free[a] * r * r + free[a + 3] * s * s;
      if (b >= 0) {
        dx -= (X[b] - W[b]) * l + (X[b + 3] - W[b + 3]) * t; dy -= (X[b + 1] - W[b + 1]) * l + (X[b + 4] - W[b + 4]) * t; dz -= (X[b + 2] - W[b + 2]) * l + (X[b + 5] - W[b + 5]) * t;
        give += free[b] * l * l + free[b + 3] * t * t;
      }
      if (give < 1e-6) continue;
      if (give < SLIGHT) give = SLIGHT;
      const into = dx * nx + dy * ny + dz * nz;
      dx -= into * nx; dy -= into * ny; dz -= into * nz;
      const slip = Math.sqrt(dx * dx + dy * dy + dz * dz), hold = R.rub * hard + stick;
      const slide = slip > hold ? 1 - hold / slip : 0;
      if (slip > 1e-9) this.#push(X, a, b, r, s, l, t, -dx, -dy, -dz, (1 - slide) / give);
      // What was pushed apart does not fly apart.
      if (into > 0) this.#push(W, a, b, r, s, l, t, nx, ny, nz, into * .8 / give);
    }
    for (let o = 0; o < X.length; o += 3) if (X[o + 1] < R.thick) {
      if (!free[o]) continue;
      X[o + 1] = R.thick; W[o + 1] = Math.min(W[o + 1], R.thick);
      W[o] += (X[o] - W[o]) * .3; W[o + 2] += (X[o + 2] - W[o + 2]) * .3;
    }
  }
  #push(X, a, b, r, s, l, t, nx, ny, nz, by) {
    const free = this.#free;
    let m = by * r * free[a];
    X[a] += nx * m; X[a + 1] += ny * m; X[a + 2] += nz * m;
    m = by * s * free[a + 3];
    X[a + 3] += nx * m; X[a + 4] += ny * m; X[a + 5] += nz * m;
    if (b < 0) return;
    m = by * l * free[b];
    X[b] -= nx * m; X[b + 1] -= ny * m; X[b + 2] -= nz * m;
    m = by * t * free[b + 3];
    X[b + 3] -= nx * m; X[b + 4] -= ny * m; X[b + 5] -= nz * m;
  }

  // Where ribbon `i` pulls from for a hand at `node`: { x, y, z } with `a` how
  // many links down it that is, `free` the ribbon left from there and some of what
  // lies slack above it, for it to be pulled through by, and `wound` the way it has gone
  // round the pole to get there, in radians.
  bears(i, node, to = this.at.subarray((i * N + node) * 3, (i * N + node) * 3 + 3)) {
    const X = this.at, F = this.#f, first = i * N * 3, last = first + node * 3, on = [];
    for (let q = 0, f = 0; q < this.touching; q++, f += 7) {
      if (!F[f + 6]) continue;
      for (const [o, s] of [[this.#a[q], F[f]], [this.#b[q], F[f + 1]]]) {
        if (o < first || o >= last || (o === first && !s)) continue;
        on.push([(o - first) / 3 + s, X[o] + (X[o + 3] - X[o]) * s, X[o + 1] + (X[o + 4] - X[o + 1]) * s, X[o + 2] + (X[o + 5] - X[o + 2]) * s]);
      }
    }
    on.sort((p, q) => p[0] - q[0]);
    const span = (p, q) => Math.sqrt((p[1] - q[1]) ** 2 + (p[2] - q[2]) ** 2 + (p[3] - q[3]) ** 2);
    const path = [[0, X[first], X[first + 1], X[first + 2]]], end = [node, to[0], to[1], to[2]];
    for (const p of on) if (p[0] - path.at(-1)[0] > .3 && p[0] < node - 1) path.push(p); // (nothing right at the hand holds it back)
    // It pulls from the last place it bends at. One it only brushes is nothing.
    while (path.length > 1) {
      const p = path.at(-1), up = path.at(-2);
      if (span(up, p) + span(p, end) - span(up, end) > .004) break;
      path.pop();
    }
    let used = 0;
    for (let q = 1; q < path.length; q++) used += span(path[q - 1], path[q]);
    const [a, x, y, z] = path.at(-1);
    let wound = 0;
    for (let k = 0; k < Math.ceil(a); k++) wound += this.#turn(first + k * 3);
    return { a: mm(a), x: mm(x), y: mm(y), z: mm(z), free: mm(Math.max(.8, (node - a) * LINK + clamp(a * LINK - used, 0, .25))), wound: mm(wound) };
  }
  #turn(o) {
    const X = this.at;
    return Math.atan2(X[o + 2] * X[o + 3] - X[o] * X[o + 5], X[o] * X[o + 3] + X[o + 2] * X[o + 5]);
  }

  // The loose ribbon a body could take now, as it would be on the player, or null.
  offer(p, lift = .34) {
    const X = this.at, far = Math.hypot(p.x, p.z);
    if (far > 9 || p.y > R.crown - 3) return null;
    let best = R.reach, take = null;
    for (let i = 0; i < R.count; i++) {
      if (this.held[i] >= 0) continue;
      for (let k = 6; k < N; k++) {
        const o = (i * N + k) * 3, up = X[o + 1] - p.y;
        if (up < -1.3 || up > 2.5) continue;
        const d = Math.hypot(X[o] - p.x, X[o + 2] - p.z) + Math.abs(up - lift) * .12;
        if (d < best) { best = d; take = [i, k]; }
      }
    }
    if (!take) return null;
    // Taken a link further down than the hand meets it, there is room to run.
    const [i, k] = take, node = Math.min(N - 1, k + 1);
    return { i, node, ...this.bears(i, node, [p.x, p.y + lift, p.z]) };
  }

  // On the wire: the ribbons that have moved since they were last told (or all
  // of them), each link as three bytes from the one before, in steps of 4 mm.
  pack(all = false) {
    let which = 0;
    for (let i = 0; i < R.count; i++) for (let o = i * N * 3, end = o + N * 3; o < end; o++)
      if (all || Math.abs(this.at[o] - this.told[o]) > .004) { which |= 1 << i; break; }
    if (!which) return null;
    let text = '';
    for (let i = 0; i < R.count; i++) if (which >> i & 1) {
      const at = ribbonTop(i);
      for (let k = 1; k < N; k++) for (let j = 0; j < 3; j++) {
        const step = clamp(Math.round((this.at[(i * N + k) * 3 + j] - at[j]) / GRAIN), -127, 127);
        at[j] += step * GRAIN;
        text += String.fromCharCode(step + 128);
      }
      if (!all) this.told.set(this.at.subarray(i * N * 3, (i + 1) * N * 3), i * N * 3);
    }
    return { type: 'ribbons', which, at: btoa(text) };
  }
}
const GRAIN = .004;

// The page's copy: it takes what the room tells and goes there evenly.
export class RibbonShape {
  at = Float64Array.from(hanging());
  #from = this.at.slice(); #to = this.at.slice(); #since = new Float64Array(R.count).fill(-1e9);
  fresh = true;
  take({ which, at }, now) {
    if (!Number.isInteger(which) || typeof at !== 'string') return false;
    const text = atob(at), size = R.links * 3;
    let n = 0;
    for (let i = 0; i < R.count; i++) n += which >> i & 1;
    if (text.length !== n * size) return false;
    this.read(now);
    let c = 0;
    for (let i = 0; i < R.count; i++) if (which >> i & 1) {
      const p = ribbonTop(i), first = i * N * 3;
      this.#from.set(this.at.subarray(first, first + N * 3), first);
      for (let k = 1; k < N; k++) for (let j = 0; j < 3; j++) this.#to[first + k * 3 + j] = p[j] += (text.charCodeAt(c++) - 128) * GRAIN;
      this.#since[i] = this.fresh ? -1e9 : now;
    }
    this.fresh = false;
    return true;
  }
  read(now) {
    for (let i = 0; i < R.count; i++) {
      const u = clamp((now - this.#since[i]) / 55, 0, 1), first = i * N * 3;
      for (let o = first; o < first + N * 3; o++) this.at[o] = this.#from[o] + (this.#to[o] - this.#from[o]) * u;
    }
    return this.at;
  }
}
