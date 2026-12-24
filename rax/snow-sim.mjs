// ❄️ Snow that packs, breaks and sticks (2026-12-24, @jeffrey: "gpu snow sim
// and really make it gooey … when it hits it should stick … the way the
// Frozen snow stuck"). A material point method on the card, after Stomakhin,
// Schroeder, Chai, Teran and Selle, "A material point method for snow
// simulation" (SIGGRAPH 2013): snow gives a little and springs back, past
// that it stays as it was pressed, and what is pressed grows harder. So it
// packs into a ball, bursts into lumps and clings.
//
// Each snowball has a slot: GRAINS particles in a box a metre wide, which
// goes where its hand, its flight or what it hit goes. A box is only worked
// while it moves. Then its density stays in a texture, and the picture walks
// the eye's ray through that, as they lit theirs: by how much snow the light
// has come through. Where there is no WebGPU the callers draw a mesh.
//
// Two departures. The strain is kept as b = F Fᵀ, whose eigenvectors a few
// Jacobi turns find, where they took the SVD of F. And steps are explicit, so
// the snow is softer than theirs (E) for a step the card can afford.
import { NEAR, FAR, SHARE } from './planet.mjs';
import { BED, BED_CORNERS, PUFFS, bedShader } from './snowbed.mjs';

export const SNOW_SIM = Object.freeze({ slots: 20, grains: 4096, side: 48, dx: .02, dt: 1 / 1000, ball: .1, most: 18 });
const { slots: SLOTS, grains: GRAINS, side: SIDE, dx: DX } = SNOW_SIM;
const HALF = SIDE * DX / 2, PARAMS = 256, FIELD = 36, BEDS = 4; // (bytes a slot's settings take; floats a drawn slot takes)
const REST = GRAINS * DX ** 3 / (4 / 3 * Math.PI * SNOW_SIM.ball ** 3); // grains a cell holds in a ball as made

const common = `
struct Grain { x: vec4f, v: vec4f, c0: vec4f, c1: vec4f, c2: vec4f, b0: vec4f, b1: vec4f, t: vec4f }
// x.w: how pressed it is (Jp), less than nothing when it is gone. b0, b1: the strain, its diagonal and yz xz xy. t and c.w: the stress, likewise.
struct Box { pull: vec4f, squeeze: vec4f, plane: vec4f, bone: vec4f, end: vec4f, shift: vec4f, kick: vec4f }
@group(0) @binding(0) var<uniform> box: Box;
@group(0) @binding(1) var<storage, read_write> grains: array<Grain>;
@group(0) @binding(2) var<storage, read_write> marks: array<atomic<i32>>;
@group(0) @binding(3) var<storage, read_write> cells: array<vec4f>;
const DAMP = 4.; const SIDE = ${SIDE}; const DX = ${DX}; const DT = ${SNOW_SIM.dt}; const FIX = 65536.;
fn first() -> u32 { return u32(box.squeeze.w) * ${GRAINS}u; }
fn hash(n: f32) -> f32 { return fract(sin(n * 12.9898 + box.kick.w * 7.233) * 43758.5453); }
fn cellOf(c: vec3i) -> i32 { return c.x + SIDE * (c.y + SIDE * c.z); }
fn weights(f: vec3f) -> array<vec3f, 3> { return array<vec3f, 3>(.5*(1.5-f)*(1.5-f), .75-(f-1.)*(f-1.), .5*(f-.5)*(f-.5)); }
`;
const compute = common + `
@group(0) @binding(4) var atlas: texture_storage_3d<rgba8unorm, write>;

// A ball as made, or the loose heap one is made of.
@compute @workgroup_size(64) fn fill(@builtin(global_invocation_id) id: vec3u) {
  if (id.x >= ${GRAINS}u) { return; }
  let n = f32(id.x); let a = hash(n) * 6.2831853; let z = hash(n + .37) * 2. - 1.; let loose = box.shift.w > .5;
  let way = vec3f(sqrt(1. - z*z) * vec2f(cos(a), sin(a)), z);
  let lump = 1. + .07 * sin(way.x*7. + box.kick.w) * sin(way.y*6. + 1.) + .05 * sin(way.z*11. + way.x*5.);
  var at = way * pow(hash(n + .71), 1./3.) * ${SNOW_SIM.ball} * lump;
  if (loose) { at = at * vec3f(1.5, .9, 1.3) * (.8 + .5 * hash(floor(n / 90.))) + vec3f(0., -.05, 0.); }
  // (The outside is harder and patchy, so that it breaks into lumps: their snowballs were made so.)
  let hard = select(.75 + .9 * smoothstep(.05, .1, length(at)) * hash(floor(n / 64.) + .5), .8, loose);
  grains[first() + id.x] = Grain(vec4f(at, 1.), vec4f(0., 0., 0., hard), vec4f(0.), vec4f(0.), vec4f(0.), vec4f(1., 1., 1., 0.), vec4f(0.), vec4f(0.));
}
// Struck: the whole of it set down by the surface and sent into it.
@compute @workgroup_size(64) fn strike(@builtin(global_invocation_id) id: vec3u) {
  if (id.x >= ${GRAINS}u) { return; }
  let g = first() + id.x; let n = f32(id.x);
  if (grains[g].x.w < 0.) { return; }
  grains[g].x = vec4f(grains[g].x.xyz + box.shift.xyz, grains[g].x.w);
  grains[g].v = vec4f(box.kick.xyz + (vec3f(hash(n), hash(n + .3), hash(n + .6)) - .5) * .25 * length(box.kick.xyz) * step(.86, hash(floor(n / 40.))), grains[g].v.w);
}
@compute @workgroup_size(64) fn scatter(@builtin(global_invocation_id) id: vec3u) {
  if (id.x >= ${GRAINS}u) { return; }
  let p = grains[first() + id.x];
  if (p.x.w < 0.) { return; }
  let at = p.x.xyz / DX + f32(SIDE / 2); let base = vec3i(at - .5); let f = at - vec3f(base);
  var w = weights(f);
  // Stress and spin as one matrix that adds to the push on each cell (MLS-MPM).
  let k = -DT * 4. / (DX * DX) / 400.;
  let q = mat3x3f(p.c0.xyz + k * vec3f(p.t.x, p.c2.w, p.c1.w), p.c1.xyz + k * vec3f(p.c2.w, p.t.y, p.c0.w), p.c2.xyz + k * vec3f(p.c1.w, p.c0.w, p.t.z));
  for (var i = 0; i < 27; i++) {
    let o = vec3i(i % 3, (i / 3) % 3, i / 9); let weight = w[o.x].x * w[o.y].y * w[o.z].z;
    let push = weight * (p.v.xyz + q * ((vec3f(o) - f) * DX)); let c = 4 * cellOf(base + o);
    atomicAdd(&marks[c], i32(push.x * FIX)); atomicAdd(&marks[c+1], i32(push.y * FIX));
    atomicAdd(&marks[c+2], i32(push.z * FIX)); atomicAdd(&marks[c+3], i32(weight * FIX));
  }
}
fn cling(v: vec3f, n: vec3f) -> vec3f {
  let along = v - n * dot(v, n);
  return select(vec3f(0.), along * .985, length(along) > 1.5);
}
@compute @workgroup_size(64) fn settle(@builtin(global_invocation_id) id: vec3u) {
  let n = i32(id.x);
  if (n >= SIDE * SIDE * SIDE) { return; }
  let raw = vec4f(f32(atomicLoad(&marks[4*n])), f32(atomicLoad(&marks[4*n+1])), f32(atomicLoad(&marks[4*n+2])), f32(atomicLoad(&marks[4*n+3]))) / FIX;
  if (raw.w < .0005) { cells[n] = vec4f(0.); return; }
  let c = vec3i(n % SIDE, (n / SIDE) % SIDE, n / (SIDE * SIDE)); let at = (vec3f(c) - f32(SIDE / 2)) * DX;
  var v = raw.xyz / raw.w * (1. - DAMP * DT) + box.pull.xyz * DT;
  // Two hands: drawn in to the middle, and squeezed from the sides, over and over.
  if (box.squeeze.x > 0.) {
    let d = length(at);
    v += -at / max(d, .01) * box.squeeze.x * smoothstep(0., .06, d) * DT;
    v *= 1. - 9. * DT;
    if (abs(at.x) > box.squeeze.y) { v.x = -sign(at.x) * max(.35, abs(v.x)) ; }
    if (d > .2) { v += -at / d * 1.2 * DT * 60.; }
  }
  // What it touches holds it. (Their sticky collision, for walls and
  // undersides.) Only, snow that comes in fast runs out along the face first.
  let floorAt = dot(box.plane.xyz, at) - box.plane.w;
  if (dot(box.plane.xyz, box.plane.xyz) > .5 && floorAt < DX * .7) { v = cling(v, box.plane.xyz); }
  if (box.end.w > 0.) {
    let axis = box.end.xyz - box.bone.xyz;
    let away = at - box.bone.xyz - axis * clamp(dot(at - box.bone.xyz, axis) / max(dot(axis, axis), .0001), 0., 1.);
    if (length(away) < box.bone.w + DX * .5) { v = cling(v, away / max(length(away), .001)); }
  }
  let speed = length(v); let most = .7 * DX / DT;
  cells[n] = vec4f(v * min(1., most / max(speed, .001)), raw.w);
}
// The strain's own axes, by turning it until nothing is left off the diagonal.
struct Axes { l: vec3f, v: mat3x3f }
fn axesOf(d: vec3f, o: vec3f) -> Axes {
  var a = array<array<f32, 3>, 3>(array<f32, 3>(d.x, o.z, o.y), array<f32, 3>(o.z, d.y, o.x), array<f32, 3>(o.y, o.x, d.z));
  var v = array<array<f32, 3>, 3>(array<f32, 3>(1., 0., 0.), array<f32, 3>(0., 1., 0.), array<f32, 3>(0., 0., 1.));
  for (var turn = 0; turn < 9; turn++) {
    let p = array<i32, 3>(0, 0, 1)[turn % 3]; let q = array<i32, 3>(1, 2, 2)[turn % 3]; let off = a[p][q];
    if (abs(off) < 1e-7) { continue; }
    let h = (a[q][q] - a[p][p]) / (2. * off); let t = select(-1., 1., h >= 0.) / (abs(h) + sqrt(h*h + 1.)); let c = 1. / sqrt(t*t + 1.); let s = t * c;
    for (var k = 0; k < 3; k++) { let x = a[k][p]; let y = a[k][q]; a[k][p] = c*x - s*y; a[k][q] = s*x + c*y; }
    for (var k = 0; k < 3; k++) { let x = a[p][k]; let y = a[q][k]; a[p][k] = c*x - s*y; a[q][k] = s*x + c*y; }
    for (var k = 0; k < 3; k++) { let x = v[p][k]; let y = v[q][k]; v[p][k] = c*x - s*y; v[q][k] = s*x + c*y; }
  }
  return Axes(vec3f(a[0][0], a[1][1], a[2][2]), mat3x3f(vec3f(v[0][0], v[0][1], v[0][2]), vec3f(v[1][0], v[1][1], v[1][2]), vec3f(v[2][0], v[2][1], v[2][2])));
}
const E = 14000.; const NU = .2; const MU = E / (2. * (1. + NU)); const LA = E * NU / ((1. + NU) * (1. - 2. * NU));
const PRESS = .035; const PART = .05; const HARDEN = 5.; const FULL = .9; // how far it gives before it stays pressed, before it parts, and how fast it hardens
@compute @workgroup_size(64) fn gather(@builtin(global_invocation_id) id: vec3u) {
  if (id.x >= ${GRAINS}u) { return; }
  let g = first() + id.x;
  var p = grains[g];
  if (p.x.w < 0.) { return; }
  let at = p.x.xyz / DX + f32(SIDE / 2); let base = vec3i(at - .5); let f = at - vec3f(base);
  var w = weights(f); var v = vec3f(0.); var c = mat3x3f();
  for (var i = 0; i < 27; i++) {
    let o = vec3i(i % 3, (i / 3) % 3, i / 9); let m = w[o.x].x * w[o.y].y * w[o.z].z * cells[cellOf(base + o)].xyz; let d = (vec3f(o) - f) * DX;
    v += m;
    c += mat3x3f(m * d.x, m * d.y, m * d.z);
  }
  c = c * (4. / (DX * DX));
  let to = p.x.xyz + v * DT;
  // Out of its box it is powder, and the burst has that.
  if (any(abs(to) > vec3f(${HALF} - 3. * DX))) { grains[g].x.w = -1.; return; }
  let grow = mat3x3f(vec3f(1., 0., 0.), vec3f(0., 1., 0.), vec3f(0., 0., 1.)) + c * DT;
  let b = grow * mat3x3f(vec3f(p.b0.x, p.b1.z, p.b1.y), vec3f(p.b1.z, p.b0.y, p.b1.x), vec3f(p.b1.y, p.b1.x, p.b0.z)) * transpose(grow);
  let e = axesOf(vec3f(b[0][0], b[1][1], b[2][2]), vec3f(b[1][2], b[0][2], b[0][1]));
  let s = sqrt(max(e.l, vec3f(.01)));
  var kept = clamp(s, vec3f(1. - PRESS), vec3f(1. + PART));
  // (There is an end to pressing: past it, it is ice, and pushes back with all of it.)
  let raw = p.x.w * (s.x*s.y*s.z) / (kept.x*kept.y*kept.z);
  // Only while it is being pressed: snow crushes, it does not bounce.
  let closing = c[0][0] + c[1][1] + c[2][2];
  if (raw < FULL && closing < 0.) { kept *= pow(raw / FULL, 1. / 3.); }
  let pressed = clamp(raw, FULL, 1.6);
  let hard = clamp(exp(HARDEN * (1. - pressed)), .04, 4.) * p.v.w; let l = log(kept); let sum = l.x + l.y + l.z;
  let t = hard * (2. * MU * l + LA * sum); let k = kept * kept; let V = e.v;
  let kb = mat3x3f(V[0]*k.x, V[1]*k.y, V[2]*k.z) * transpose(V); let kt = mat3x3f(V[0]*t.x, V[1]*t.y, V[2]*t.z) * transpose(V);
  grains[g] = Grain(vec4f(to, pressed), vec4f(v, p.v.w), vec4f(c[0], kt[1][2]), vec4f(c[1], kt[0][2]), vec4f(c[2], kt[0][1]),
    vec4f(kb[0][0], kb[1][1], kb[2][2], 0.), vec4f(kb[1][2], kb[0][2], kb[0][1], 0.), vec4f(kt[0][0], kt[1][1], kt[2][2], 0.));
}
@compute @workgroup_size(4, 4, 4) fn bake(@builtin(global_invocation_id) id: vec3u) {
  let much = cells[cellOf(vec3i(id))].w / ${REST.toFixed(4)};
  textureStore(atlas, vec3i(id) + vec3i(0, 0, i32(box.squeeze.w) * SIDE), vec4f(much * .5, 0., 0., 1.));
}`;

// Drawn as goo.mjs draws a field: a rectangle on the screen, a ray through each of its pixels, colour and depth where it meets the snow.
export const snowShader = `
struct SnowField { rect: vec4f, camera: vec4f, r0: vec4f, r1: vec4f, r2: vec4f, depth: vec4f, span: vec4f, style: vec4f, tone: vec4f }
@group(0) @binding(11) var snowSmooth: sampler;
@group(0) @binding(12) var snowAtlas: texture_3d<f32>;
@group(0) @binding(13) var<uniform> snowFields: array<SnowField, ${SLOTS + BEDS}>; // (the last few are the lying snow's: snowbed.mjs)
struct SnowRay { @builtin(position) position: vec4f, @location(0) ray: vec3f, @location(1) @interpolate(flat) id: u32 }
@vertex fn snowVertex(@builtin(vertex_index) n: u32, @builtin(instance_index) id: u32) -> SnowRay {
  let rect = snowFields[id].rect; let camera = snowFields[id].camera;
  let corner = array<vec2f,6>(vec2f(0.,0.), vec2f(1.,0.), vec2f(0.,1.), vec2f(0.,1.), vec2f(1.,0.), vec2f(1.,1.))[n];
  let at = mix(rect.xy, rect.zw, corner);
  return SnowRay(vec4f((at - layer.detailCenter) * layer.zoom, 0., 1.), vec3f((at - camera.zw) / camera.xy, 1.), id);
}
fn snowHash(p: vec3f) -> f32 { let q = fract(p * vec3f(.1031, .1030, .0973)); let r = q + dot(q, q.yxz + 33.33); return fract((r.x + r.y) * r.z); }
fn snowGrit(p: vec3f) -> f32 {
  let i = floor(p); let f = fract(p); let u = f*f*(3.-2.*f);
  return mix(mix(mix(snowHash(i), snowHash(i+vec3f(1.,0.,0.)), u.x), mix(snowHash(i+vec3f(0.,1.,0.)), snowHash(i+vec3f(1.,1.,0.)), u.x), u.y),
    mix(mix(snowHash(i+vec3f(0.,0.,1.)), snowHash(i+vec3f(1.,0.,1.)), u.x), mix(snowHash(i+vec3f(0.,1.,1.)), snowHash(i+vec3f(1.,1.,1.)), u.x), u.y), u.z);
}
fn snowMuch(p: vec3f, slot: f32) -> f32 {
  let at = p / ${DX} + ${SIDE / 2 + .5};
  if (any(at < vec3f(.5)) || any(at > vec3f(${SIDE - .5}))) { return 0.; }
  return 2. * textureSampleLevel(snowAtlas, snowSmooth, vec3f(at.xy / ${SIDE}., (at.z + slot * ${SIDE}.) / ${SIDE * SLOTS}.), 0.).r;
}
fn snowEdge(p: vec3f, slot: f32, iso: f32) -> f32 {
  let much = snowMuch(p, slot);
  if (much < .02) { return -iso; }
  return much - iso + .22 * (snowGrit(p * 85.) - .5) + .10 * (snowGrit(p * 210.) - .5);
}
struct SnowPixel { @location(0) color: vec4f, @location(1) screen: vec4f, @builtin(frag_depth) depth: f32 }
// (share: how much of its light is not the sun's, which a shadow leaves it.)
fn snowPixel(color: vec3f, share: f32, z: f32, f: SnowField) -> SnowPixel {
  let invZ = 1. / z;
  var depth = f.depth.x - f.depth.y * invZ;
  if (z > f.span.x) { depth = select(${SHARE}, f.depth.z - f.depth.w * invZ, z >= f.span.y); }
  let nv = sqrt(clamp(invZ * select(.5, .05, layer.cone.x != 0.), 0., 1.)); let high = floor(nv * 255.) / 255.;
  return SnowPixel(vec4f(color, 1.), vec4f(share, high, 0., (nv - high) * 255.), depth * .5 + .5);
}
@fragment fn snowFragment(in: SnowRay) -> SnowPixel {
  let f = snowFields[in.id]; let slot = f.style.x; let iso = f.style.y;
  let origin = vec3f(layer.cone.x, 0., 0.);
  let ray = in.ray + vec3f(layer.cone.zw - vec2f(layer.cone.x * layer.cone.y, 0.), 0.);
  let toLocal = transpose(mat3x3f(f.r0.xyz, f.r1.xyz, f.r2.xyz));
  let o = toLocal * origin + vec3f(f.r0.w, f.r1.w, f.r2.w); let d = toLocal * ray;
  // (z is the measure along the ray, as the depth wants it.)
  let b = dot(o, d); let a = dot(d, d); let c = dot(o, o) - f.span.w * f.span.w; let h = b*b - a*c;
  if (h <= 0.) { discard; }
  let root = sqrt(h); let pace = ${(DX * .5).toFixed(4)} / sqrt(a);
  var z = max((-b - root) / a, ${NEAR}); let end = (-b + root) / a;
  z += pace * fract(52.9829189 * fract(dot(in.position.xy, vec2f(.06711056, .00583715)))) * .5;
  var hit = false;
  for (var n = 0; n < 110 && z < end; n++) {
    let e = snowEdge(o + d * z, slot, iso);
    if (e > 0.) { hit = true; break; }
    z += pace * select(1., 2., e <= -iso);
  }
  if (!hit) { discard; }
  var lo = z - pace; for (var n = 0; n < 5; n++) { let m = .5 * (lo + z); if (snowEdge(o + d * m, slot, iso) > 0.) { z = m; } else { lo = m; } }
  let p = o + d * z; let e = .006;
  let slope = vec3f(snowEdge(p + vec3f(e,0.,0.), slot, iso) - snowEdge(p - vec3f(e,0.,0.), slot, iso),
    snowEdge(p + vec3f(0.,e,0.), slot, iso) - snowEdge(p - vec3f(0.,e,0.), slot, iso),
    snowEdge(p + vec3f(0.,0.,e), slot, iso) - snowEdge(p - vec3f(0.,0.,e), slot, iso));
  let n = -normalize(slope + vec3f(1e-6));
  let light = normalize(toLocal * normalize(layer.lamp + vec3f(1e-6, 1e-6, 0.))); let look = normalize(d);
  // How much snow the light has come through to here, and how closed in the place is.
  var through = 0.; for (var k = 1; k <= 5; k++) { through += snowMuch(p + light * (.011 * f32(k)), slot); }
  var shut = 0.; for (var k = 1; k <= 3; k++) { shut += snowMuch(p + n * (.014 * f32(k)), slot); }
  let clear = exp(-.55 * through); let open = exp(-.5 * shut);
  let facing = .5 + .5 * dot(n, light); let ahead = .5 + .5 * dot(look, light);
  // Snow takes a little red at every bounce, so what comes the long way round is blue: their albedo, .9 .95 1, many times over.
  let deep = pow(vec3f(.9, .95, 1.), vec3f(.2 + 1.5 * (1. - clear) + 1.1 * (1. - open)));
  var color = f.tone.rgb * deep * (.60 + .16 * open + .34 * facing * (.45 + .55 * clear) + .10 * ahead * ahead * clear);
  let fleck = snowHash(floor(p * 330.)); let turn = snowHash(floor(p * 330.) + floor(look * 26.) + 7.);
  color += vec3f(.55) * step(.985, fleck) * step(.72, turn) * facing * f.tone.a;
  let invZ = 1. / z;
  if (f.style.w > 0. && layer.portalHead.w > 0.) { if (throughPortal(ray.xy * invZ * z * f.camera.xy + f.camera.zw, invZ)) { discard; } }
  return snowPixel(color, .27, z, f);
}` + bedShader;

// The card's side. `scene.snow` on the WebGPU host, made with the first snowball.
export class SnowPass {
  constructor(device, pipeline, layers, smooth) {
    Object.assign(this, { device, makePipeline: pipeline, layers, smooth, count: 0, work: [], beds: 0, fields: new Float32Array((SLOTS + BEDS) * FIELD), keys: new Map() });
    this.slots = Array.from({ length: SLOTS }, (_, n) => ({ n, key: null, used: 0 }));
  }
  begin() { this.count = this.beds = 0; }
  warm() {
    if (this.making) return;
    const { device } = this, U = GPUBufferUsage;
    this.making = (async () => {
      this.params = device.createBuffer({ size: PARAMS * SLOTS * 3, usage: U.UNIFORM | U.COPY_DST });
      this.grains = device.createBuffer({ size: SLOTS * GRAINS * 128, usage: U.STORAGE });
      this.marks = device.createBuffer({ size: SIDE ** 3 * 16, usage: U.STORAGE | U.COPY_DST });
      this.cells = device.createBuffer({ size: SIDE ** 3 * 16, usage: U.STORAGE });
      this.fieldBuffer = device.createBuffer({ size: this.fields.byteLength, usage: U.UNIFORM | U.COPY_DST });
      this.atlas = device.createTexture({ dimension: '3d', size: [SIDE, SIDE, SIDE * SLOTS], format: 'rgba8unorm', usage: GPUTextureUsage.STORAGE_BINDING | GPUTextureUsage.TEXTURE_BINDING });
      const visibility = GPUShaderStage.COMPUTE, view = this.atlas.createView();
      const layout = device.createBindGroupLayout({ entries: [
        { binding: 0, visibility, buffer: { type: 'uniform', hasDynamicOffset: true, minBindingSize: 112 } },
        ...[1, 2, 3].map(binding => ({ binding, visibility, buffer: { type: 'storage' } })),
        { binding: 4, visibility, storageTexture: { access: 'write-only', format: 'rgba8unorm', viewDimension: '3d' } }] });
      const module = device.createShaderModule({ code: compute }), over = device.createPipelineLayout({ bindGroupLayouts: [layout] });
      const names = ['fill', 'strike', 'scatter', 'settle', 'gather', 'bake'];
      const [pipe, bedPipe, shellPipe, puffPipe, ...made] = await Promise.all([this.makePipeline('snow'), this.makePipeline('bed'), this.makePipeline('shell'), this.makePipeline('puff'), ...names.map(entryPoint => device.createComputePipelineAsync({ layout: over, compute: { module, entryPoint } }))]);
      this.step = Object.fromEntries(names.map((name, i) => [name, made[i]]));
      this.group = device.createBindGroup({ layout, entries: [{ binding: 0, resource: { buffer: this.params, size: 112 } },
        ...[this.grains, this.marks, this.cells].map((buffer, i) => ({ binding: i + 1, resource: { buffer } })), { binding: 4, resource: view }] });
      Object.assign(this, { pipeline: pipe, bedPipe, shellPipe, puffPipe });
      this.map = device.createTexture({ size: [BED.side, BED.side], format: 'rg16float', usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST });
      this.puffs = device.createBuffer({ size: PUFFS * 32, usage: U.VERTEX | U.COPY_DST });
      const fieldsAt = { binding: 13, resource: { buffer: this.fieldBuffer } };
      for (const layer of this.layers) {
        const eye = { binding: 0, resource: { buffer: layer.zoom } };
        layer.bed = device.createBindGroup({ layout: bedPipe.getBindGroupLayout(0), entries: [eye, { binding: 11, resource: this.smooth }, fieldsAt, { binding: 14, resource: this.map.createView() }] });
        layer.puff = device.createBindGroup({ layout: puffPipe.getBindGroupLayout(0), entries: [eye, fieldsAt] });
        layer.shell = device.createBindGroup({ layout: shellPipe.getBindGroupLayout(0), entries: [eye, fieldsAt] });
      }
      for (const layer of this.layers) layer.snow = device.createBindGroup({ layout: pipe.getBindGroupLayout(0), entries: [
        { binding: 0, resource: { buffer: layer.zoom } }, { binding: 11, resource: this.smooth }, { binding: 12, resource: view }, { binding: 13, resource: { buffer: this.fieldBuffer } }] });
      this.ready = true;
    })().catch(error => console.warn('❄️ snow drawn as meshes:', error?.message || error));
  }
  // The slot kept under this key, or a new one filled with a ball or a loose heap. Null until the card is ready.
  slot(key, now, fill) {
    this.warm();
    if (!this.ready) return null;
    let s = this.keys.get(key);
    if (!s && fill) {
      s = this.slots.find(q => q.key === null) || this.slots.filter(q => q.key[0] === 's').sort((a, b) => a.used - b.used)[0];
      if (!s) return null;
      if (s.key !== null) this.keys.delete(s.key);
      s.key = key; this.keys.set(key, s);
      s.box = null;
      this.work.push({ s, fill, seed: Math.random() * 40, steps: 1 });
    }
    if (s) s.used = now;
    return s || null;
  }
  // The same snow under another name: from the hand to the air to what it hit.
  rename(from, to) {
    const s = this.keys.get(from);
    if (!s) return null;
    this.keys.delete(from); this.free(to);
    s.key = to; this.keys.set(to, s);
    return s;
  }
  free(key) { const s = this.keys.get(key); if (s) { s.key = null; this.keys.delete(key); } }
  // Moved on by `seconds` in a box: { pull, squeeze, palms, plane, bone, end }.
  move(s, seconds, box, strike = null) {
    s.owed = Math.min((s.owed || 0) + seconds, SNOW_SIM.most * SNOW_SIM.dt);
    const steps = Math.floor(s.owed / SNOW_SIM.dt);
    s.owed -= steps * SNOW_SIM.dt;
    if (steps || strike) this.work.push({ s, box, strike, steps: Math.max(1, steps) });
  }
  // Before the pictures: every box that is due.
  compute(encoder) {
    if (!this.ready || !this.work.length) return;
    const jobs = this.work.splice(0, SLOTS * 3), groups = Math.ceil(GRAINS / 64), data = new Float32Array(PARAMS / 4 * jobs.length);
    jobs.forEach(({ s, box = {}, strike, fill, seed = 0 }, i) => {
      const { pull = [0, 0, 0], squeeze = 0, palms = 1, plane = [0, 0, 0, 0], bone = [0, 0, 0, 0], end = null } = box;
      data.set([...pull, 0, squeeze, palms, 0, s.n, ...plane, ...bone, ...(end ? [...end, 1] : [0, 0, 0, 0]),
        ...(strike?.shift || [0, 0, 0]), fill === 'loose' ? 1 : 0, ...(strike?.kick || [0, 0, 0]), seed], i * PARAMS / 4);
    });
    this.device.queue.writeBuffer(this.params, 0, data);
    jobs.forEach(({ fill, strike, steps }, i) => {
      const run = (pass, name, ...n) => { pass.setPipeline(this.step[name]); pass.dispatchWorkgroups(...n); };
      for (let k = 0; k < steps; k++) {
        encoder.clearBuffer(this.marks);
        const pass = encoder.beginComputePass();
        pass.setBindGroup(0, this.group, [i * PARAMS]);
        if (!k && fill) run(pass, 'fill', groups);
        if (!k && strike) run(pass, 'strike', groups);
        run(pass, 'scatter', groups);
        run(pass, 'settle', SIDE ** 3 / 64);
        if (!fill) run(pass, 'gather', groups);
        if (k === steps - 1) run(pass, 'bake', SIDE / 4, SIDE / 4, SIDE / 4);
        pass.end();
      }
    });
  }
  // One slot into this picture: `m` takes its box to the eye (project.mjs). `look`: { n, reach, iso, tone }.
  add(look, m, p) {
    if (!this.ready) return false;
    if (look.plug) return this.beds > 0;
    if (look.bed) return this.addBed(look, m, p);
    if (this.count >= SLOTS) return false;
    const R = look.reach, scale = Math.hypot(m[0], m[4], m[8]) || 1, r = R * scale, [a, b, c] = [m[3], m[7], m[11]];
    const z1 = c + r, z0 = Math.max(NEAR, c - r);
    if (z1 <= z0) return true;
    const sx = p.sx * (p.stretch || 1), sy = p.sy * (p.stretch || 1), tx = p.shiftX || 0, ty = p.shiftY || 0, eyes = p.eyeBounds, margin = eyes ? eyes.gap / z0 + eyes.turn : 0;
    const side = (v, k, t, way) => t + way * k * margin + k * (v + way * r) / ((v + way * r) * way > 0 ? z0 : z1);
    const rect = [Math.max(-1, side(a, sx, tx, -1)), Math.max(-1, side(b, sy, ty, -1)), Math.min(1, side(a, sx, tx, 1)), Math.min(1, side(b, sy, ty, 1))];
    if (rect[0] >= rect[2] || rect[1] >= rect[3]) return true;
    this.#field(this.count++, rect, look, m, p, scale, R);
    p.nearest = Math.min(p.nearest, z0);
    return true;
  }
  #field(at, rect, look, m, p, scale, reach) {
    // (A turn and a size: its other way round is its transpose over the size squared.)
    const k = 1 / (scale * scale), row = j => [m[j] * k, m[4 + j] * k, m[8 + j] * k, -(m[j] * m[3] + m[4 + j] * m[7] + m[8 + j] * m[11]) * k], range = p.range;
    this.fields.set([...rect, p.sx * (p.stretch || 1), p.sy * (p.stretch || 1), p.shiftX || 0, p.shiftY || 0, ...row(0), ...row(1), ...row(2), range?.a ?? 0, range?.b ?? 0, range?.c ?? 0, range?.d ?? 0,
      Math.min(range?.split ?? FAR, FAR), range?.open ?? 0, 0, reach, look.n || 0, look.iso ?? .4, 0, p.lift & 8, ...(look.tone || [1, 1, 1, 1])], at * FIELD);
  }
  // The lying snow (snowbed.mjs), into this picture.
  addBed(look, m, p) {
    if (this.beds >= BEDS) return false;
    this.bed = look.bed;
    this.#field(SLOTS + this.beds++, [0, 0, 0, 0], look, m, p, 1, 0);
    p.nearest = Math.min(p.nearest, look.near ?? NEAR);
    return true;
  }
  upload() {
    const { queue } = this.device, { bed } = this;
    if (this.count) queue.writeBuffer(this.fieldBuffer, 0, this.fields, 0, this.count * FIELD);
    if (!this.beds) return;
    queue.writeBuffer(this.fieldBuffer, SLOTS * FIELD * 4, this.fields, SLOTS * FIELD, this.beds * FIELD);
    const write = ({ data, w, x, y }) => queue.writeTexture({ texture: this.map, origin: [x, y] }, data, { bytesPerRow: w * 4 }, [w, w]);
    if (this.mapped !== bed) write(bed.texels()); else for (const t of bed.dirty) write(bed.texels(t));
    bed.dirty.clear();
    if (bed.puffing) queue.writeBuffer(this.puffs, 0, bed.puffs, 0, bed.puffing * 8);
    if (this.mapped !== bed || this.shelled !== bed.shellRevision) {
      const data = bed.shell();
      if (!this.shell || this.shell.size < data.byteLength) { this.shell?.destroy(); this.shell = this.device.createBuffer({ size: data.byteLength + 65536, usage: GPUBufferUsage.VERTEX | GPUBufferUsage.COPY_DST }); }
      queue.writeBuffer(this.shell, 0, data);
      this.shellCorners = data.length / 6; this.shelled = bed.shellRevision;
    }
    this.mapped = bed;
  }
  encode(pass, layer) {
    if (this.beds && layer.bed) {
      pass.setPipeline(this.bedPipe); pass.setBindGroup(0, layer.bed); pass.draw(BED_CORNERS, this.beds, 0, SLOTS);
      pass.setPipeline(this.shellPipe); pass.setBindGroup(0, layer.shell); pass.setVertexBuffer(0, this.shell); pass.draw(this.shellCorners, this.beds, 0, SLOTS);
      if (this.bed.puffing) { pass.setPipeline(this.puffPipe); pass.setBindGroup(0, layer.puff); pass.setVertexBuffer(0, this.puffs); pass.draw(6, this.bed.puffing); }
    }
    if (!this.count || !layer.snow) return;
    pass.setPipeline(this.pipeline);
    pass.setBindGroup(0, layer.snow);
    pass.draw(6, this.count);
  }
  destroy() { for (const b of [this.params, this.grains, this.marks, this.cells, this.fieldBuffer, this.atlas, this.map, this.shell, this.puffs]) b?.destroy(); }
}
