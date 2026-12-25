// 👣 The snow that lies, as snow (2026-12-24, @jeffrey: "can all the snow
// sections be made of this dynamic snow … so all things like footprints happen
// and powder gets kicked up from running"). The court, the bank's foot and the
// walkway are one map of how deep the snow is, two and a half centimetres to a
// cell. A sole presses it down and pushes up a rim; a landing, a wheel, a
// scooped ball and a thrown one mark it too. What stands too steep slumps, and
// the falling snow fills every mark again in a few minutes.
//
// The card walks the eye's ray down into the map and colours it as it colours
// the balls (snow-sim.mjs). What is not lying on a floor, the rail's cap and
// the packed windows, is a shell of corners in the same colours. Each page
// marks its own snow from the bodies it sees: nothing of it goes over the wire.
import { WALK } from './bowl-walk.mjs';
import { bowlHeight, bowlRings, BOWL_SIDES } from './skate-bowl.mjs';
import { NEAR } from './planet.mjs';

export const PUFFS = 160, FIRST = 20; // (the most clouds of powder in a picture; the lying snow's first field in snow-sim.mjs)

export const BED = Object.freeze({ side: 1280, span: 33, top: .55, tile: 32, refill: 100, steep: 1.7 });
const { side: N, span: SPAN, tile: TILE, top: TOP } = BED, CELL = SPAN / N, TILES = N / TILE, TURN = Math.PI * 2;
const PILE = .26, CLIMB = [166, 66]; // as deep as one mark heaps it; and how far out, as r², what gathers over all of it goes up the bank (geyser.mjs)
const CAPS = 768, PROFILE = 4; // the rail's cap: pieces round it, and faces over it
const smooth = t => { t = Math.max(0, Math.min(1, t)); return t * t * (3 - 2 * t); };
const hash = (x, z) => { const s = Math.sin(x * 127.1 + z * 311.7) * 43758.5453; return s - Math.floor(s); };
// (Each noise keeps the four corners it was last between: the next cell along is nearly always between the same.)
const noiseOf = () => {
  let i = NaN, j = NaN, a, b, c, d;
  return (x, z) => {
    const m = Math.floor(x), n = Math.floor(z), u = smooth(x - m), v = smooth(z - n);
    if (m !== i || n !== j) { i = m; j = n; a = hash(m, n); b = hash(m + 1, n); c = hash(m, n + 1); d = hash(m + 1, n + 1); }
    return (a * (1 - u) + b * u) * (1 - v) + (c * (1 - u) + d * u) * v;
  };
};
const noise = noiseOf(), broad = noiseOf(), fine = noiseOf();
export const lump = (a, r) => .5 + .5 * Math.sin(a * 7 + r * 1.9) * Math.sin(a * 3 - r * 2.7 + 1.1);
export const ragged = a => 11.7 + .5 * Math.sin(a * 5 + .6) + .34 * Math.sin(a * 11 + 2) + .2 * Math.sin(a * 23);

// How deep it lies before anyone has walked in it. Less than nothing is bare stone.
export function freshAt(x, z) {
  const r = Math.hypot(x, z), rail = WALK.railAt;
  if (r > rail - .02 && r > WALK.inner) return -.05;
  const a = Math.atan2(x, z), wave = broad(x * .9 + 7, z * .9) - .5;
  const bare = -.05 - .05 * lump(a * 1.4, r) - .06 * (wave + .5); // (deeper under where it comes last, so that its edge stays ragged as it climbs)
  if (r <= WALK.inner && ragged(a) <= r) return bare; // (the bare bank)
  const small = fine(x * 4.1, z * 4.1 + 3) - .5;
  // (It lies smooth over the joints of the bank's rings.)
  const h = d => bowlHeight(r + d, 0, WALK.inner), eased = r > 9.5 && r < 12.6 ? (h(-.5) + h(-.36) + h(-.2) + h(.2) + h(.36) + h(.5)) / 6 - h(0) : 0;
  if (r <= WALK.inner) return bare + smooth((ragged(a) - r) / 1.1) * (.085 - bare + Math.max(0, eased) + .05 * lump(a, r) * smooth(r / 3) + .05 * wave + .012 * small);
  return -.03 + smooth((r - WALK.inner - .3 - .2 * lump(a * 2, 4)) / .5) * (.075 + .05 * wave + .01 * small) + smooth((r - rail + .7) / .6) * (.05 + .1 * lump(a * 2, 7));
}
// Its floor: the stone, whose rings are cut into BOWL_SIDES flats.
function stoneAt(x, z) {
  const r = Math.hypot(x, z);
  if (r > WALK.inner) return WALK.y;
  const step = TURN / BOWL_SIDES, a = Math.atan2(x, z), t = a - step * Math.floor(a / step) - step / 2;
  return bowlHeight(Math.min(WALK.inner, r * Math.cos(t) / Math.cos(step / 2)), 0, WALK.inner);
}
const words = new Float32Array(1), bits = new Uint32Array(words.buffer);
const half = v => { // (a float in sixteen bits; what is too small to hold is nothing)
  words[0] = v;
  const b = bits[0], e = (b >>> 23 & 255) - 112;
  return e <= 0 ? 0 : b >>> 16 & 32768 | e << 10 | b >>> 13 & 1023;
};

export class SnowBed {
  constructor() {
    this.fresh = new Float32Array(N * N); this.stone = new Float32Array(N * N);
    this.rows = 0;
    this.deep = new Float32Array(N * N);
    this.dirty = new Set(); // tiles the card has not seen
    this.worn = new Map(); // tile → when it was last filled a little
    this.loose = new Map(); // tile → how many more times it slumps
    this.cap = Float32Array.from({ length: CAPS }, (_, k) => this.capAt(k));
    this.plugs = [];
    this.shellRevision = 1;
    this.puffs = new Float32Array(PUFFS * 8); this.puffing = 0;
  }
  // Laid a few rows a picture, and no more than `ms` of them, so that no picture waits for it (2026-12-24: 36 rows took
  // 18 ms, and the first half second in the bowl dropped every other refresh). True when it lies.
  lay(most = 36, ms = 3) {
    if (this.rows === N) return true;
    const began = performance.now(), to = Math.min(N, this.rows + most), sheet = this.sheet ??= new Uint16Array(N * N * 2);
    do {
      const j = this.rows++;
      for (let k = 0, i = j * N; k < N; k++, i++) {
        const x = (k + .5) * CELL - SPAN / 2, z = (j + .5) * CELL - SPAN / 2, far = x * x + z * z > (WALK.outer + .1) ** 2;
        this.deep[i] = this.fresh[i] = far ? -.05 : freshAt(x, z);
        this.stone[i] = far ? WALK.y : stoneAt(x, z);
        sheet[2 * i] = half(this.stone[i] + this.deep[i]); sheet[2 * i + 1] = half(this.deep[i]);
      }
    } while (this.rows < to && performance.now() - began < ms);
    return this.rows === N;
  }
  // The whole map for a card that has none of it: as it was laid the first time (what has been marked since is `dirty`), then as it lies.
  whole() {
    const data = this.sheet;
    this.sheet = null;
    return data ? { data, w: N, x: 0, y: 0 } : this.texels();
  }
  capAt(k) { const a = k * TURN / CAPS; return .04 + .05 * lump(a * 3, 5) + .025 * noise(k * .37, 2); }
  // How deep it is at a place now; nothing off the snow.
  depth(x, z) {
    const k = Math.floor((x + SPAN / 2) / CELL), j = Math.floor((z + SPAN / 2) / CELL);
    return k < 0 || j < 0 || k >= N || j >= N ? 0 : Math.max(0, this.deep[j * N + k] + (this.lift || 0) * Math.max(0, Math.min(1, (CLIMB[0] - x * x - z * z) / CLIMB[1])));
  }
  // Every cell within `reach` of a place: `change(depth, dx, dz, fresh)` gives its new depth.
  #work(x, z, reach, change, slump = 6) {
    const lo = v => Math.max(1, Math.floor((v - reach + SPAN / 2) / CELL)), hi = v => Math.min(N - 2, Math.ceil((v + reach + SPAN / 2) / CELL));
    const [k0, k1, j0, j1] = [lo(x), hi(x), lo(z), hi(z)];
    if (k0 > k1 || j0 > j1) return;
    for (let j = j0; j <= j1; j++) for (let k = k0; k <= k1; k++) {
      const i = j * N + k, d = this.deep[i];
      if (this.fresh[i] < .004) continue;
      this.deep[i] = Math.max(.004, Math.min(PILE, change(d, (k + .5) * CELL - SPAN / 2 - x, (j + .5) * CELL - SPAN / 2 - z, this.fresh[i])));
    }
    const now = performance.now();
    for (let j = j0 / TILE | 0; j <= (j1 / TILE | 0); j++) for (let k = k0 / TILE | 0; k <= (k1 / TILE | 0); k++) {
      const t = j * TILES + k;
      this.dirty.add(t); this.loose.set(t, Math.max(slump, this.loose.get(t) || 0));
      if (!this.worn.has(t)) this.worn.set(t, now);
    }
  }
  // A sole, `yaw` in radians the way its toe points, `press` 0 to 1. At a run the toe digs in and throws a little out behind.
  print(x, z, yaw, press = .8, run = 0) {
    const s = Math.sin(yaw), c = Math.cos(yaw), long = .15, wide = .052, was = this.depth(x, z);
    this.#work(x, z, .34, (d, dx, dz, fresh) => {
      const u = dx * s + dz * c, v = dx * c - dz * s, w = wide * (u < -.03 ? .84 : 1.06);
      const out = Math.hypot(Math.max(0, Math.abs(u) - long + w), v) - w, inside = smooth(.5 - out / .03);
      const floor = Math.min(d, was * (1 - press) + .004 * Math.sin(u * 95) - .3 * run * was * smooth(u / .12) * .5);
      const rim = out > 0 ? was * press * .34 * Math.exp(-((out - .022) ** 2) / .0011) * (.55 + .9 * noise(dx * 31 + x * 9, dz * 31)) : 0;
      const back = run * .035 * Math.exp(-((u + long + .07) ** 2 + v * v * 1.6) / .006);
      return Math.min(Math.max(d, fresh + .06), d + (floor - d) * inside + (rim + back) * (1 - inside));
    });
  }
  // A round place pressed or dug out, and what comes out of it heaped round the edge.
  dig(x, z, r, press = .7, heap = .3) {
    const was = this.depth(x, z);
    this.#work(x, z, r * 1.9, (d, dx, dz, fresh) => {
      const out = Math.hypot(dx, dz) / r * (.86 + .3 * noise(dx * 14 + x * 5, dz * 14 + z * 5)), inside = smooth((1.1 - out) / .4);
      const rim = was * press * heap * Math.exp(-((out - 1.22) ** 2) / .05) * (.4 + 1.2 * noise(dx * 23, dz * 23 + x));
      return Math.min(Math.max(d, fresh + .07), d * (1 - press * inside) + rim);
    });
  }
  // Snow let fall on a place.
  heap(x, z, r, high) {
    this.#work(x, z, r * 1.4, (d, dx, dz, fresh) => {
      const out = Math.hypot(dx, dz) / r;
      return Math.min(Math.max(d, fresh + .1), d + high * smooth(1.25 - out) * (.35 + 1.1 * noise(dx * 19 + x * 7, dz * 19 + z * 3)));
    }, 10);
  }
  // Some of the rail's cap knocked off.
  knock(x, z, wide = .16) {
    const at = ((Math.atan2(x, z) / TURN + 1) % 1) * CAPS, reach = Math.ceil(wide * 1.6 / (WALK.railAt * TURN / CAPS));
    for (let n = -reach; n <= reach; n++) {
      const k = (Math.round(at) + n + CAPS) % CAPS;
      this.cap[k] *= 1 - .94 * smooth((1.35 - Math.abs(n) / reach * 1.6) / .5);
    }
    this.bare = true; this.shellRevision++;
  }
  // Once a picture: what stands too steep slides, and what falls fills.
  step(now) {
    let left = 10;
    const most = CELL * BED.steep, deep = this.deep;
    for (const [t, more] of this.loose) {
      if (!left--) break;
      const j0 = Math.max(1, (t / TILES | 0) * TILE), k0 = Math.max(1, t % TILES * TILE), j1 = Math.min(N - 1, j0 + TILE), k1 = Math.min(N - 1, k0 + TILE);
      for (let j = j0; j < j1; j++) for (let k = k0; k < k1; k++) {
        const i = j * N + k;
        if (this.fresh[i] < .004) continue;
        for (const n of [i - 1, i - N]) {
          if (this.fresh[n] < .004) continue;
          const over = deep[i] - deep[n], move = Math.abs(over) - most;
          if (move > 0) { const m = Math.sign(over) * move * .3; deep[i] -= m; deep[n] += m; }
        }
      }
      this.dirty.add(t); if (k0 > TILE) this.dirty.add(t - 1); if (j0 > TILE) this.dirty.add(t - TILES);
      if (more > 1) this.loose.set(t, more - 1); else this.loose.delete(t);
    }
    left = 4;
    for (const [t, at] of this.worn) {
      if (now - at < 1500) break; // (in the order they were last filled)
      if (!left--) break;
      const k = 1 - Math.exp(-(now - at) / 1000 / BED.refill);
      let off = 0;
      for (let j = (t / TILES | 0) * TILE, n = 0; n < TILE; j++, n++) for (let i = j * N + t % TILES * TILE, m = 0; m < TILE; i++, m++) {
        const gap = this.fresh[i] - deep[i];
        if (gap) { deep[i] += gap * k; off = Math.max(off, Math.abs(gap)); }
      }
      this.worn.delete(t); this.dirty.add(t);
      if (off > .002) this.worn.set(t, now);
    }
    if (this.bare && now - (this.capped || 0) > 2500) {
      const k = this.capped ? 1 - Math.exp(-(now - this.capped) / 1000 / BED.refill) : 0; let off = 0;
      for (let n = 0; n < CAPS; n++) { const gap = this.capAt(n) - this.cap[n]; this.cap[n] += gap * k; off = Math.max(off, gap); }
      this.capped = now; this.bare = off > .003; this.shellRevision++;
      if (!this.bare) this.capped = 0;
    }
  }
  // A tile as the card has it: the snow's top and how deep it is, two halves a cell. The whole map with no tile.
  texels(t) {
    const all = t === undefined, w = all ? N : TILE, j0 = all ? 0 : (t / TILES | 0) * TILE, k0 = all ? 0 : t % TILES * TILE, out = all ? new Uint16Array(N * N * 2) : this.scrap ??= new Uint16Array(TILE * TILE * 2);
    for (let j = 0, o = 0; j < w; j++) for (let k = 0, i = (j0 + j) * N + k0; k < w; k++, i++) { out[o++] = half(this.stone[i] + this.deep[i]); out[o++] = half(this.deep[i]); }
    return { data: out, w, x: k0, y: j0 };
  }
  // A packed window's faces, kept as corners with a normal each: [x, y, z, nx, ny, nz].
  plug(vertices, out) {
    const sum = new Map(), key = p => p.map(v => Math.round(v * 500)).join(), faces = [];
    for (let i = 0; i < vertices.length; i += 18) {
      const p = [0, 6, 12].map(k => [vertices[i + k], vertices[i + k + 1], vertices[i + k + 2]]), [a, b] = [1, 2].map(k => p[k].map((v, j) => v - p[0][j]));
      let n = [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]];
      if (n[0] * out[0] + n[1] * out[1] + n[2] * out[2] < 0) n = n.map(v => -v);
      for (const c of p) { const k = key(c), s = sum.get(k) || [0, 0, 0]; sum.set(k, s.map((v, j) => v + n[j])); }
      faces.push(p);
    }
    for (const c of faces.flat()) { const n = sum.get(key(c)), d = Math.hypot(...n) || 1; this.plugs.push(...c, ...n.map(v => v / d)); }
    this.shellRevision++;
  }
  // The rail's cap and the plugs.
  shell() {
    const y = WALK.y + WALK.rail + .012, R = WALK.railAt, size = CAPS * PROFILE * 36, out = new Float32Array(size + this.plugs.length);
    const row = k => { k %= CAPS; const a = k * TURN / CAPS, s = Math.sin(a), c = Math.cos(a), h = this.cap[k], w = .05 + .5 * Math.min(.08, h);
      return Array.from({ length: PROFILE + 1 }, (_, n) => { const t = (n / PROFILE - .5) * Math.PI, u = Math.sin(t), v = Math.cos(t), nx = u * h, ny = v * w, d = Math.hypot(nx, ny) || 1;
        return [s * (R + w * u), y + h * v - .012, c * (R + w * u), s * nx / d, ny / d, c * nx / d]; }); };
    let last = row(0), o = 0;
    for (let k = 0; k < CAPS; k++) {
      const next = row(k + 1);
      for (let n = 0; n < PROFILE; n++) for (const c of [last[n], last[n + 1], next[n + 1], last[n], next[n + 1], next[n]]) { out.set(c, o); o += 6; }
      last = next;
    }
    out.set(this.plugs, size);
    return out;
  }
}

// Where the card draws a lid over the snow, to look down through: bands of rings, not over the bare bank.
const bands = [...[...new Set([0, 3.5, 7, ...bowlRings(WALK.inner).filter(r => r < 12.95)])].sort((a, b) => a - b).map((r, i, all) => [r, all[i + 1]]).slice(0, -1),
  [WALK.inner + .02, WALK.railAt - .7], [WALK.railAt - .7, WALK.railAt - .02]];
export const BED_CORNERS = bands.length * BOWL_SIDES * 6;
export const bedShader = `
@group(0) @binding(14) var bedMap: texture_2d<f32>;
struct BedRay { @builtin(position) position: vec4f, @location(0) ray: vec3f, @location(1) @interpolate(flat) id: u32, @location(2) place: vec3f, @location(3) normal: vec3f }
var<private> bedLift: f32; // what has gathered over all of it
fn bedAt(p: vec2f) -> vec2f { return textureSampleLevel(bedMap, snowSmooth, p / ${SPAN}. + .5, 0.).rg + bedLift * clamp((${CLIMB[0]}. - dot(p, p)) / ${CLIMB[1]}., 0., 1.); }
fn bedCorner(p: vec3f, normal: vec3f, id: u32) -> BedRay {
  let f = snowFields[id]; let q = p - vec3f(f.r0.w, f.r1.w, f.r2.w);
  let e = q.x * f.r0.xyz + q.y * f.r1.xyz + q.z * f.r2.xyz;
  let ray = e.xy - vec2f(layer.cone.x, 0.) - (layer.cone.zw - vec2f(layer.cone.x * layer.cone.y, 0.)) * e.z;
  let at = ray * f.camera.xy + f.camera.zw * e.z;
  return BedRay(vec4f((at - layer.detailCenter * e.z) * layer.zoom, e.z - ${NEAR}, e.z), vec3f(ray, e.z), id, p, normal);
}
@vertex fn bedVertex(@builtin(vertex_index) n: u32, @builtin(instance_index) id: u32) -> BedRay {
  let band = array<vec2f, ${bands.length}>(${bands.map(([a, b]) => `vec2f(${a.toFixed(4)}, ${b.toFixed(4)})`).join(', ')})[n / ${BOWL_SIDES * 6}u];
  let corner = array<vec2f, 6>(vec2f(0.,0.), vec2f(1.,0.), vec2f(1.,1.), vec2f(0.,0.), vec2f(1.,1.), vec2f(0.,1.))[n % 6u];
  let a = (f32((n / 6u) % ${BOWL_SIDES}u) + corner.y) * ${TURN / BOWL_SIDES}; let r = select(band.x, band.y, corner.x > .5);
  bedLift = snowFields[id].style.z; let xz = r * vec2f(sin(a), cos(a)); let here = bedAt(xz);
  return bedCorner(vec3f(xz.x, here.x - here.y + ${TOP}, xz.y), vec3f(0., 1., 0.), id);
}
@vertex fn shellVertex(@location(0) p: vec3f, @location(1) normal: vec3f, @builtin(instance_index) id: u32) -> BedRay { return bedCorner(p, normal, id); }
fn bedHash(p: vec2f) -> f32 { let q = fract(p.xyx * vec3f(.1031, .1030, .0973)); let r = q + dot(q, q.yzx + 33.33); return fract((r.x + r.y) * r.z); }
fn bedGrit(p: vec2f) -> f32 {
  let i = floor(p); let f = fract(p); let u = f*f*(3.-2.*f);
  return mix(mix(bedHash(i), bedHash(i + vec2f(1.,0.)), u.x), mix(bedHash(i + vec2f(0.,1.)), bedHash(i + vec2f(1.,1.)), u.x), u.y) - .5;
}
// (The grain of it, which the map is too coarse for: gone where a pixel is wider than it.)
fn bedHigh(p: vec2f, near: f32, mid: f32) -> f32 {
  var high = bedAt(p).x;
  if (mid > .01) { high += .009 * mid * bedGrit(p * 21.); }
  if (near > .01) { high += near * (.0052 * bedGrit(p * 74.) + .0026 * bedGrit(p * 190.)); }
  return high;
}
fn bedPaint(p: vec3f, n: vec3f, look: vec3f, light: vec3f, clear: f32, open: f32, near: f32, ray: vec3f, z: f32, f: SnowField) -> SnowPixel {
  let facing = max(dot(n, light), 0.); let ahead = .5 + .5 * dot(look, light);
  let deep = pow(vec3f(.9, .95, 1.), vec3f(.25 + 2.1 * (1. - clear) + 2.4 * (1. - open)));
  let round = (.47 + .11 * n.y) * (.42 + .58 * open); let sun = .45 * facing * clear + .07 * ahead * ahead * clear;
  var color = f.tone.rgb * deep * (round + sun);
  let cell = floor(p * 300.); let fleck = snowHash(cell); let turn = snowHash(cell + floor(look * 26.) + 7.);
  color += vec3f(.5) * step(.985, fleck) * step(.76, turn) * (.2 + .8 * facing) * clear * f.tone.a * near;
  color = courtLight(color, p, true, layer.midnight, layer.gameLight, layer.goalWave, layer.ballLight);
  if (layer.blackout[0].x > .5) {
    let e = z * ray; color = pumpLight(color, e, f.r0.xyz * n.x + f.r1.xyz * n.y + f.r2.xyz * n.z, layer.east.xyz, layer.up, layer.seaEye.xyz, layer.blackout[0]);
  }
  return snowPixel(color, .45 * clamp(round / (round + sun + .001), .1, 1.), z, f);
}
@fragment fn bedFragment(in: BedRay) -> SnowPixel {
  let f = snowFields[in.id]; bedLift = f.style.z; let slant = in.ray / in.ray.z;
  let ray = slant + vec3f(layer.cone.zw - vec2f(layer.cone.x * layer.cone.y, 0.), 0.);
  let toLocal = transpose(mat3x3f(f.r0.xyz, f.r1.xyz, f.r2.xyz));
  let o = toLocal * vec3f(layer.cone.x, 0., 0.) + vec3f(f.r0.w, f.r1.w, f.r2.w); let d = toLocal * ray;
  if (f.style.w > 0. && layer.portalHead.w > 0.) { if (throughPortal(slant.xy * f.camera.xy + f.camera.zw, 1. / in.ray.z)) { discard; } }
  let reach = length(d.xz) * 1.5 - d.y;
  var z = in.ray.z; var last = z; var gap = 0.; var hit = false;
  for (var n = 0; n < 30; n++) {
    let p = o + d * z; let s = bedAt(p.xz); gap = p.y - s.x;
    if (gap < .0015 + .0004 * z) { hit = true; break; }
    if (gap > ${(TOP + .06).toFixed(2)}) { break; }
    last = z; z += gap / max(reach, .06);
  }
  if (!hit && gap > .03 + .003 * z) { discard; }
  if (gap < 0.) { for (var n = 0; n < 4; n++) { let m = .5 * (last + z); let p = o + d * m; if (p.y < bedAt(p.xz).x) { z = m; } else { last = m; } } }
  let p = o + d * z; let much = bedAt(p.xz).y;
  let near = clamp(1.5 - z / 5., 0., 1.); let mid = clamp(1.6 - z / 11., 0., 1.);
  if (much < .004 + .012 * (bedGrit(p.xz * 17.) + .5)) { discard; }
  let e = max(.011, z * .0016);
  let n = normalize(vec3f(bedHigh(p.xz - vec2f(e, 0.), near, mid) - bedHigh(p.xz + vec2f(e, 0.), near, mid), 2. * e,
    bedHigh(p.xz - vec2f(0., e), near, mid) - bedHigh(p.xz + vec2f(0., e), near, mid)));
  let light = normalize(toLocal * (layer.lamp + vec3f(1e-6, 1e-6, 0.)));
  // Closed in by the snow round it, near and a little farther; and shaded from the sun by it.
  let top = bedAt(p.xz).x; var shut = 0.;
  for (var k = 0; k < 4; k++) {
    let way = array<vec2f, 4>(vec2f(.05, .02), vec2f(-.02, .05), vec2f(.11, -.07), vec2f(.07, .11))[k];
    shut += max(0., .5 * (bedAt(p.xz + way).x + bedAt(p.xz - way).x) - top);
  }
  var through = 0.;
  for (var k = 1; k <= 5; k++) { let t = .022 * f32(k); through += clamp((bedAt(p.xz + light.xz * t).x - top - light.y * t) * 40., 0., 1.); }
  return bedPaint(p, n, normalize(d), light, exp(-.8 * through), exp(-14. * shut), near, ray, z, f);
}
// 💨 Powder in the air: a round cloud of single grains, each there or not, so that it needs no blending. at: its middle and how wide; state: how much of it is left, and its own number.
struct PuffRay { @builtin(position) position: vec4f, @location(0) ray: vec3f, @location(1) @interpolate(flat) id: u32, @location(2) uv: vec2f, @location(3) @interpolate(flat) state: vec4f }
@vertex fn puffVertex(@builtin(vertex_index) n: u32, @builtin(instance_index) id: u32, @location(0) at: vec4f, @location(1) state: vec4f) -> PuffRay {
  let uv = array<vec2f, 6>(vec2f(-1.,-1.), vec2f(1.,-1.), vec2f(1.,1.), vec2f(-1.,-1.), vec2f(1.,1.), vec2f(-1.,1.))[n]; let f = snowFields[${FIRST}];
  let b = bedCorner(at.xyz + at.w * (uv.x * vec3f(f.r0.x, f.r1.x, f.r2.x) + uv.y * vec3f(f.r0.y, f.r1.y, f.r2.y)), vec3f(0.), ${FIRST}u);
  return PuffRay(b.position, b.ray, ${FIRST}u, uv, vec4f(state.xy, at.w, 0.));
}
@fragment fn puffFragment(in: PuffRay) -> SnowPixel {
  let f = snowFields[in.id]; let z = in.ray.z; let slant = in.ray / z; let r = length(in.uv);
  if (r > 1.) { discard; }
  if (f.style.w > 0. && layer.portalHead.w > 0.) { if (throughPortal(slant.xy * f.camera.xy + f.camera.zw, 1. / z)) { discard; } }
  let grain = max(.0055, z * .0022); let p = in.uv * in.state.z; let own = in.state.y * 91.;
  let lobe = .5 + bedGrit(in.uv * 1.9 + own) + .5 * bedGrit(in.uv * 5. + own);
  let much = in.state.x * (1. - r * r) * smoothstep(.2, .8, lobe);
  if (bedHash(floor(p / grain) + floor(own)) > much) { discard; }
  let lit = clamp(.45 + .45 * in.uv.y + .5 * lobe - .25 + .35 * (bedHash(floor(p / grain) + 9.) - .5), 0., 1.);
  return snowPixel(f.tone.rgb * mix(vec3f(.60, .69, .83), vec3f(1.), lit), .3, z, f);
}
@fragment fn shellFragment(in: BedRay) -> SnowPixel {
  let f = snowFields[in.id]; let slant = in.ray / in.ray.z; let z = in.ray.z; let p = in.place;
  if (f.style.w > 0. && layer.portalHead.w > 0.) { if (throughPortal(slant.xy * f.camera.xy + f.camera.zw, 1. / z)) { discard; } }
  let ray = slant + vec3f(layer.cone.zw - vec2f(layer.cone.x * layer.cone.y, 0.), 0.);
  let toLocal = transpose(mat3x3f(f.r0.xyz, f.r1.xyz, f.r2.xyz)); let near = clamp(1.5 - z / 5., 0., 1.); let mid = clamp(1.6 - z / 11., 0., 1.);
  let e = .012; let here = snowGrit(p * 24.) * mid + .5 * snowGrit(p * 80.) * near;
  let bump = vec3f(snowGrit((p + vec3f(e,0.,0.)) * 24.) * mid + .5 * snowGrit((p + vec3f(e,0.,0.)) * 80.) * near,
    snowGrit((p + vec3f(0.,e,0.)) * 24.) * mid + .5 * snowGrit((p + vec3f(0.,e,0.)) * 80.) * near,
    snowGrit((p + vec3f(0.,0.,e)) * 24.) * mid + .5 * snowGrit((p + vec3f(0.,0.,e)) * 80.) * near) - here;
  let n = normalize(normalize(in.normal) - 1.1 * bump);
  let light = normalize(toLocal * (layer.lamp + vec3f(1e-6, 1e-6, 0.)));
  return bedPaint(p, n, normalize(toLocal * ray), light, 1., .72 + .28 * here, near, ray, z, f);
}`;
