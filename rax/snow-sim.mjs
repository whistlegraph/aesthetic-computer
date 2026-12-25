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
// The box's cells go in blocks of 4 × 4 × 4. Grains mark the blocks they
// touch, and only those are worked: a ball touches some sixty of the 1728, so
// a step costs what the snow is, and not what the box is (2026-12-24: a busy
// fight took the card 59 ms a picture before this).
//
// Two departures. The strain is kept as b = F Fᵀ, whose eigenvectors a few
// Jacobi turns find, where they took the SVD of F. And steps are explicit, so
// the snow is softer than theirs (E) for a step the card can afford.
import { NEAR, FAR, SHARE } from './planet.mjs';
import { BED, BED_CORNERS, PUFFS, bedShader } from './snowbed.mjs';

export const SNOW_SIM = Object.freeze({ slots: 20, grains: 4096, side: 48, dx: .02, dt: 1 / 1000, ball: .1, most: 18, budget: 6 });
const { slots: SLOTS, grains: GRAINS, side: SIDE, dx: DX } = SNOW_SIM;
const HALF = SIDE * DX / 2, BOX = 28, LANES = 8, BLOCKS = (SIDE / 4) ** 3, FIELD = 36, BEDS = 4; // (floats a box's settings take; boxes worked at once; blocks in one; floats a drawn slot takes)
const REST = GRAINS * DX ** 3 / (4 / 3 * Math.PI * SNOW_SIM.ball ** 3); // grains a cell holds in a ball as made

const common = `
struct Grain { x: vec4f, v: vec4f, c0: vec4f, c1: vec4f, c2: vec4f, b0: vec4f, b1: vec4f, t: vec4f }
// x.w: how pressed it is (Jp), less than nothing when it is gone. b0, b1: the strain, its diagonal and yz xz xy. t and c.w: the stress, likewise.
struct Box { pull: vec4f, squeeze: vec4f, plane: vec4f, bone: vec4f, end: vec4f, shift: vec4f, kick: vec4f }
@group(0) @binding(0) var<uniform> boxes: array<Box, ${LANES}>;
var<private> lane: u32; // the box being worked
@group(0) @binding(1) var<storage, read_write> grains: array<Grain>;
@group(0) @binding(2) var<storage, read_write> marks: array<atomic<i32>>;
@group(0) @binding(3) var<storage, read_write> cells: array<vec4f>;
@group(0) @binding(5) var<storage, read_write> touched: array<atomic<u32>>; // a block: 1 in this step's list, 2 worked since the last wipe
@group(0) @binding(6) var<storage, read_write> list: array<u32>;
@group(1) @binding(0) var<storage, read_write> many: array<atomic<u32>, 3>; // how many are in it, as the card is told to work them
const DAMP = 4.; const SIDE = ${SIDE}; const DX = ${DX}; const DT = ${SNOW_SIM.dt}; const FIX = 65536.;
fn first() -> u32 { return u32(boxes[lane].squeeze.w) * ${GRAINS}u; }
fn hash(n: f32) -> f32 { return fract(sin(n * 12.9898 + boxes[lane].kick.w * 7.233) * 43758.5453); }
fn cellOf(c: vec3i) -> i32 { return i32(lane) * ${SIDE ** 3} + c.x + SIDE * (c.y + SIDE * c.z); }
fn blockOf(c: vec3i) -> i32 { return i32(lane) * ${BLOCKS} + c.x / 4 + ${SIDE / 4} * (c.y / 4 + ${SIDE / 4} * (c.z / 4)); }
fn within(base: vec3i) -> bool { return all(base >= vec3i(0)) && all(base < vec3i(SIDE - 2)); }
fn weights(f: vec3f) -> array<vec3f, 3> { return array<vec3f, 3>(.5*(1.5-f)*(1.5-f), .75-(f-1.)*(f-1.), .5*(f-.5)*(f-.5)); }
`;
const compute = common + `
@group(0) @binding(4) var atlas: texture_storage_3d<rgba8unorm, write>;

// A ball as made, or the loose heap one is made of.
@compute @workgroup_size(64) fn fill(@builtin(global_invocation_id) id: vec3u) {
  lane = id.x / ${GRAINS}u; if (lane >= ${LANES}u) { return; } let own = id.x % ${GRAINS}u;
  if ((u32(boxes[lane].pull.w) & 1u) == 0u) { return; }
  let n = f32(own); let a = hash(n) * 6.2831853; let z = hash(n + .37) * 2. - 1.; let loose = boxes[lane].shift.w > .5;
  let way = vec3f(sqrt(1. - z*z) * vec2f(cos(a), sin(a)), z);
  let lump = 1. + .07 * sin(way.x*7. + boxes[lane].kick.w) * sin(way.y*6. + 1.) + .05 * sin(way.z*11. + way.x*5.);
  var at = way * pow(hash(n + .71), 1./3.) * ${SNOW_SIM.ball} * lump;
  if (loose) { at = at * vec3f(1.5, .9, 1.3) * (.8 + .5 * hash(floor(n / 90.))) + vec3f(0., -.05, 0.); }
  // (The outside is harder and patchy, so that it breaks into lumps: their snowballs were made so.)
  let hard = select(.75 + .9 * smoothstep(.05, .1, length(at)) * hash(floor(n / 64.) + .5), .8, loose);
  grains[first() + own] = Grain(vec4f(at, 1.), vec4f(0., 0., 0., hard), vec4f(0.), vec4f(0.), vec4f(0.), vec4f(1., 1., 1., 0.), vec4f(0.), vec4f(0.));
}
// Struck: the whole of it set down by the surface and sent into it.
@compute @workgroup_size(64) fn strike(@builtin(global_invocation_id) id: vec3u) {
  lane = id.x / ${GRAINS}u; if (lane >= ${LANES}u) { return; } let own = id.x % ${GRAINS}u;
  if ((u32(boxes[lane].pull.w) & 2u) == 0u) { return; }
  let g = first() + own; let n = f32(own);
  if (grains[g].x.w < 0.) { return; }
  grains[g].x = vec4f(grains[g].x.xyz + boxes[lane].shift.xyz, grains[g].x.w);
  grains[g].v = vec4f(boxes[lane].kick.xyz + (vec3f(hash(n), hash(n + .3), hash(n + .6)) - .5) * .25 * length(boxes[lane].kick.xyz) * step(.86, hash(floor(n / 40.))), grains[g].v.w);
}
@compute @workgroup_size(1) fn begin() { atomicStore(&many[0], 0u); atomicStore(&many[1], 1u); atomicStore(&many[2], 1u); }
@compute @workgroup_size(64) fn wipe(@builtin(global_invocation_id) id: vec3u) { if (id.x < ${BLOCKS * LANES}u) { atomicStore(&touched[id.x], 0u); } }
@compute @workgroup_size(64) fn scatter(@builtin(global_invocation_id) id: vec3u) {
  lane = id.x / ${GRAINS}u; if (lane >= ${LANES}u) { return; } let own = id.x % ${GRAINS}u;
  let p = grains[first() + own];
  if (p.x.w < 0.) { return; }
  let at = p.x.xyz / DX + f32(SIDE / 2); let base = vec3i(floor(at - .5)); let f = at - vec3f(base);
  if (!within(base)) { return; }
  // (Three cells across are in two blocks at the most, so its corners name them all.)
  for (var i = 0; i < 8; i++) {
    let b = blockOf(base + 2 * vec3i(i & 1, (i >> 1) & 1, i >> 2));
    if (atomicLoad(&touched[b]) != 1u && atomicExchange(&touched[b], 1u) != 1u) { list[atomicAdd(&many[0], 1u)] = u32(b); }
  }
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
@compute @workgroup_size(64) fn settle(@builtin(workgroup_id) id: vec3u, @builtin(local_invocation_index) k: u32) {
  let whole = i32(list[id.x]); lane = u32(whole) / ${BLOCKS}u; let b = whole % ${BLOCKS}; let m = i32(k); let wide = ${SIDE / 4};
  if (m == 0) { atomicStore(&touched[whole], 2u); }
  let n = cellOf(4 * vec3i(b % wide, (b / wide) % wide, b / (wide * wide)) + vec3i(m % 4, (m / 4) % 4, m / 16));
  // (Read and left empty for the next step.)
  let raw = vec4f(f32(atomicExchange(&marks[4*n], 0)), f32(atomicExchange(&marks[4*n+1], 0)), f32(atomicExchange(&marks[4*n+2], 0)), f32(atomicExchange(&marks[4*n+3], 0))) / FIX;
  if (raw.w < .0005) { cells[n] = vec4f(0.); return; }
  let c = vec3i(n % SIDE, (n / SIDE) % SIDE, n / (SIDE * SIDE)); let at = (vec3f(c) - f32(SIDE / 2)) * DX;
  var v = raw.xyz / raw.w * (1. - DAMP * DT) + boxes[lane].pull.xyz * DT;
  // Two hands: drawn in to the middle, and squeezed from the sides, over and over.
  if (boxes[lane].squeeze.x > 0.) {
    let d = length(at);
    v += -at / max(d, .01) * boxes[lane].squeeze.x * smoothstep(0., .06, d) * DT;
    v *= 1. - 9. * DT;
    if (abs(at.x) > boxes[lane].squeeze.y) { v.x = -sign(at.x) * max(.35, abs(v.x)) ; }
    if (d > .2) { v += -at / d * 1.2 * DT * 60.; }
  }
  // What it touches holds it. (Their sticky collision, for walls and
  // undersides.) Only, snow that comes in fast runs out along the face first.
  let floorAt = dot(boxes[lane].plane.xyz, at) - boxes[lane].plane.w;
  if (dot(boxes[lane].plane.xyz, boxes[lane].plane.xyz) > .5 && floorAt < DX * .7) { v = cling(v, boxes[lane].plane.xyz); }
  if (boxes[lane].end.w > 0.) {
    let axis = boxes[lane].end.xyz - boxes[lane].bone.xyz;
    let away = at - boxes[lane].bone.xyz - axis * clamp(dot(at - boxes[lane].bone.xyz, axis) / max(dot(axis, axis), .0001), 0., 1.);
    if (length(away) < boxes[lane].bone.w + DX * .5) { v = cling(v, away / max(length(away), .001)); }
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
  lane = id.x / ${GRAINS}u; if (lane >= ${LANES}u) { return; } let own = id.x % ${GRAINS}u;
  let g = first() + own;
  var p = grains[g];
  if (p.x.w < 0.) { return; }
  let at = p.x.xyz / DX + f32(SIDE / 2); let base = vec3i(floor(at - .5)); let f = at - vec3f(base);
  if (!within(base)) { grains[g].x.w = -1.; return; }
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
@compute @workgroup_size(4, 4, 4) fn bake(@builtin(global_invocation_id) all: vec3u) {
  lane = all.z / ${SIDE}u; let id = vec3u(all.xy, all.z % ${SIDE}u);
  let much = select(0., cells[cellOf(vec3i(id))].w / ${REST.toFixed(4)}, atomicLoad(&touched[blockOf(vec3i(id))]) == 2u);
  textureStore(atlas, vec3i(id) + vec3i(0, 0, i32(boxes[lane].squeeze.w) * SIDE), vec4f(much * .5, 0., 0., 1.));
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

// ⏱️ What the snow costs: the card's time for the sim and for the whole world's
// picture (where the card tells it), the page's time, and how much was asked of
// it. `now` is eased for the ` panel; `report()` sums up since the last one, for
// the pace rows every page sends (stalls.mjs, `node rax/pace-cli.mjs`).
export class SnowTally {
  constructor() { this.now = { sim: 0, world: 0, cpu: 0, steps: 0, boxes: 0, late: 0 }; this.clear(); }
  clear() { this.sums = { sim: [0, 0, 0], world: [0, 0, 0], cpu: [0, 0, 0], steps: [0, 0, 0], boxes: [0, 0, 0], late: [0, 0, 0] }; }
  add(key, v) {
    const s = this.sums[key];
    s[0] += v; s[1]++; s[2] = Math.max(s[2], v);
    this.now[key] += (v - this.now[key]) * (key === 'steps' || key === 'boxes' ? 1 : .15);
  }
  report() {
    const { sim, world, cpu, steps, boxes, late } = this.sums, r = v => Math.round(v * 100) / 100, mean = s => r(s[0] / s[1]);
    this.clear();
    if (!cpu[1]) return null;
    return { ...(sim[1] && { simMs: mean(sim), simMaxMs: r(sim[2]) }), ...(world[1] && { worldMs: mean(world), worldMaxMs: r(world[2]) }),
      cpuMs: mean(cpu), cpuMaxMs: r(cpu[2]), ...(steps[1] && { steps: mean(steps), stepsMax: steps[2], boxesMax: boxes[2] }), ...(late[0] && { late: late[0] }) };
  }
}

// The card's side. `scene.snow` on the WebGPU host, made with the first snowball.
export class SnowPass {
  constructor(device, pipeline, layers, smooth) {
    Object.assign(this, { device, makePipeline: pipeline, layers, smooth, count: 0, work: [], room: LANES, asked: 0, owed: 0, beds: 0, fields: new Float32Array((SLOTS + BEDS) * FIELD), keys: new Map() });
    this.slots = Array.from({ length: SLOTS }, (_, n) => ({ n, key: null, used: 0 }));
    this.tally = new SnowTally();
    if (!device.features?.has('timestamp-query')) this.room = 4; // (a card that does not say what it costs is asked for less)
    if (device.features?.has('timestamp-query')) {
      this.queries = device.createQuerySet({ type: 'timestamp', count: 4 });
      this.answers = device.createBuffer({ size: 32, usage: GPUBufferUsage.QUERY_RESOLVE | GPUBufferUsage.COPY_SRC });
      this.readers = Array.from({ length: 3 }, () => ({ buffer: device.createBuffer({ size: 32, usage: GPUBufferUsage.MAP_READ | GPUBufferUsage.COPY_DST }) }));
    }
  }
  // Over its milliseconds a picture, the sim works fewer boxes at once; well under, more again.
  #afford() {
    const { sim } = this.tally.now;
    if (sim > SNOW_SIM.budget) this.room = Math.max(2, Math.min(this.room, this.worked) - 1); // (fewer than it works now, and not only than it may)
    else if (sim < SNOW_SIM.budget * .6) this.room = Math.min(LANES, this.room + 1);
  }
  // One picture in four is timed. `clock(name)`: what a pass is given to be timed whole, or nothing.
  clock(name) {
    if (!this.reader) return;
    const at = name === 'sim' ? 0 : 2;
    this.reader[name] = true;
    return { querySet: this.queries, beginningOfPassWriteIndex: at, endOfPassWriteIndex: at + 1 };
  }
  resolve(encoder) {
    const reader = this.reader;
    this.reader = null;
    if (!reader?.world) { if (reader) reader.busy = false; return null; }
    encoder.resolveQuerySet(this.queries, 0, 4, this.answers, 0);
    encoder.copyBufferToBuffer(this.answers, 0, reader.buffer, 0, 32);
    return reader;
  }
  read(reader) {
    reader.buffer.mapAsync(GPUMapMode.READ).then(() => {
      const t = new BigUint64Array(reader.buffer.getMappedRange()), ms = i => Number(t[i + 1] - t[i]) / 1e6;
      for (const [name, i] of [['sim', 0], ['world', 2]]) if (reader[name] && ms(i) >= 0 && ms(i) < 1000) this.tally.add(name, ms(i));
      if (reader.sim) this.#afford();
      reader.buffer.unmap(); reader.busy = false;
    }, () => {});
  }
  begin() {
    this.count = this.beds = 0;
    this.reader = null;
    if (this.queries && this.ready && !((this.ticks = (this.ticks || 0) + 1) % 4) && (this.reader = this.readers.find(r => !r.busy) || null)) Object.assign(this.reader, { busy: true, sim: false, world: false });
  }
  warm() {
    if (this.making) return;
    const { device } = this, U = GPUBufferUsage;
    this.making = (async () => {
      this.params = device.createBuffer({ size: BOX * 4 * LANES, usage: U.UNIFORM | U.COPY_DST });
      this.grains = device.createBuffer({ size: SLOTS * GRAINS * 128, usage: U.STORAGE });
      this.marks = device.createBuffer({ size: LANES * SIDE ** 3 * 16, usage: U.STORAGE });
      this.cells = device.createBuffer({ size: LANES * SIDE ** 3 * 16, usage: U.STORAGE });
      this.fieldBuffer = device.createBuffer({ size: this.fields.byteLength, usage: U.UNIFORM | U.COPY_DST });
      this.atlas = device.createTexture({ dimension: '3d', size: [SIDE, SIDE, SIDE * SLOTS], format: 'rgba8unorm', usage: GPUTextureUsage.STORAGE_BINDING | GPUTextureUsage.TEXTURE_BINDING });
      const visibility = GPUShaderStage.COMPUTE, view = this.atlas.createView();
      this.touched = device.createBuffer({ size: LANES * BLOCKS * 4, usage: U.STORAGE }); this.list = device.createBuffer({ size: LANES * BLOCKS * 4, usage: U.STORAGE });
      this.many = device.createBuffer({ size: 12, usage: U.STORAGE | U.INDIRECT });
      const count = device.createBindGroupLayout({ entries: [{ binding: 0, visibility, buffer: { type: 'storage' } }] });
      const layout = device.createBindGroupLayout({ entries: [
        { binding: 0, visibility, buffer: { type: 'uniform' } },
        ...[1, 2, 3, 5, 6].map(binding => ({ binding, visibility, buffer: { type: 'storage' } })),
        { binding: 4, visibility, storageTexture: { access: 'write-only', format: 'rgba8unorm', viewDimension: '3d' } }] });
      const module = device.createShaderModule({ code: compute }), over = [[layout], [layout, count]].map(bindGroupLayouts => device.createPipelineLayout({ bindGroupLayouts }));
      // (What reads the count to be sent out cannot also hold it to write: only two of them have it.)
      const names = ['fill', 'strike', 'begin', 'wipe', 'scatter', 'settle', 'gather', 'bake'], counts = ['begin', 'scatter'];
      const [pipe, bedPipe, shellPipe, puffPipe, ...made] = await Promise.all([this.makePipeline('snow'), this.makePipeline('bed'), this.makePipeline('shell'), this.makePipeline('puff'), ...names.map(entryPoint => device.createComputePipelineAsync({ layout: over[+counts.includes(entryPoint)], compute: { module, entryPoint } }))]);
      this.step = Object.fromEntries(names.map((name, i) => [name, made[i]]));
      this.group = device.createBindGroup({ layout, entries: [{ binding: 0, resource: { buffer: this.params } },
        ...[this.grains, this.marks, this.cells].map((buffer, i) => ({ binding: i + 1, resource: { buffer } })), { binding: 4, resource: view },
        { binding: 5, resource: { buffer: this.touched } }, { binding: 6, resource: { buffer: this.list } }] });
      this.counted = device.createBindGroup({ layout: count, entries: [{ binding: 0, resource: { buffer: this.many } }] });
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
      this.#job(s, { fill, seed: Math.random() * 40 });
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
  // `far`: how far it is from the eye.
  move(s, seconds, box, strike = null, far = 0) {
    this.asked = Math.max(this.asked, seconds); // (every box in a picture steps together, as long as the one that asks the most)
    this.#job(s, { box, far, ...(strike && { strike }) });
  }
  #job(s, change) {
    const job = this.work.find(w => w.s === s);
    if (job) Object.assign(job, change); else this.work.push({ s, ...change });
  }
  // Before the pictures: every box that is due, side by side, a lane each.
  compute(encoder) {
    if (this.tally.off) this.work.length = 0; // (for the bench: test/pitch-browser.mjs RAX_VIEW=cost)
    const began = performance.now();
    if (!this.ready || !this.work.length) { this.tally.add('steps', 0); this.tally.add('boxes', 0); this.asked = 0; return; }
    // What begins or is struck has to go now, and then the nearest. Of the rest, what is only moving stands still a picture.
    const now = w => w.fill || w.strike ? 0 : 1, due = this.work.filter(w => w.s.key !== null).sort((a, b) => now(a) - now(b) || (a.far || 0) - (b.far || 0));
    const jobs = due.slice(0, this.room), owed = Math.min(this.owed + this.asked, SNOW_SIM.most * SNOW_SIM.dt), whole = Math.floor(owed / SNOW_SIM.dt), steps = Math.max(1, whole), data = new Float32Array(BOX * LANES);
    this.work = due.slice(this.room).filter(w => !now(w));
    this.owed = owed - whole * SNOW_SIM.dt; this.asked = 0; this.worked = jobs.length;
    this.tally.add('steps', steps * jobs.length); this.tally.add('boxes', jobs.length);
    if (due.length > jobs.length) this.tally.add('late', due.length - jobs.length);
    jobs.forEach(({ s, box = {}, strike, fill, seed = 0 }, i) => {
      const { pull = [0, 0, 0], squeeze = 0, palms = 1, plane = [0, 0, 0, 0], bone = [0, 0, 0, 0], end = null } = box;
      data.set([...pull, (fill ? 1 : 0) + (strike ? 2 : 0), squeeze, palms, 0, s.n, ...plane, ...bone, ...(end ? [...end, 1] : [0, 0, 0, 0]),
        ...(strike?.shift || [0, 0, 0]), fill === 'loose' ? 1 : 0, ...(strike?.kick || [0, 0, 0]), seed], i * BOX);
    });
    this.device.queue.writeBuffer(this.params, 0, data);
    const timestampWrites = this.clock('sim'), pass = encoder.beginComputePass(timestampWrites && { timestampWrites }), groups = GRAINS / 64 * jobs.length;
    const run = (name, ...n) => { pass.setPipeline(this.step[name]); pass.dispatchWorkgroups(...n); };
    pass.setBindGroup(0, this.group); pass.setBindGroup(1, this.counted);
    if (jobs.some(w => w.fill)) run('fill', groups);
    if (jobs.some(w => w.strike)) run('strike', groups);
    for (let k = 0; k < steps; k++) {
      run('begin', 1);
      if (k === steps - 1) run('wipe', Math.ceil(BLOCKS * LANES / 64));
      run('scatter', groups);
      pass.setPipeline(this.step.settle); pass.dispatchWorkgroupsIndirect(this.many, 0);
      run('gather', groups);
    }
    run('bake', SIDE / 4, SIDE / 4, SIDE / 4 * jobs.length);
    pass.end();
    this.spent = (this.spent || 0) + performance.now() - began;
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
      Math.min(range?.split ?? FAR, FAR), range?.open ?? 0, 0, reach, look.n || 0, look.iso ?? .4, look.lift || 0, p.lift & 8, ...(look.tone || [1, 1, 1, 1])], at * FIELD);
  }
  // The lying snow (snowbed.mjs), into this picture.
  addBed(look, m, p) {
    if (this.beds >= BEDS) return false;
    this.bed = look.bed;
    this.#field(SLOTS + this.beds++, [0, 0, 0, 0], look, m, p, 1, 0);
    p.nearest = Math.min(p.nearest, look.near ?? NEAR);
    return true;
  }
  // (`spent`: the page's own time on the snow since the last picture, from here and from holiday.mjs.)
  upload() {
    const began = performance.now();
    this.#upload();
    this.tally.add('cpu', (this.spent || 0) + performance.now() - began); this.spent = 0;
  }
  #upload() {
    const { queue } = this.device, { bed } = this;
    if (this.count) queue.writeBuffer(this.fieldBuffer, 0, this.fields, 0, this.count * FIELD);
    if (!this.beds) return;
    queue.writeBuffer(this.fieldBuffer, SLOTS * FIELD * 4, this.fields, SLOTS * FIELD, this.beds * FIELD);
    const write = ({ data, w, x, y }) => queue.writeTexture({ texture: this.map, origin: [x, y] }, data, { bytesPerRow: w * 4 }, [w, w]);
    if (this.mapped !== bed) write(bed.whole());
    for (const t of bed.dirty) write(bed.texels(t));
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
  destroy() { for (const b of [this.queries, this.answers, ...(this.readers || []).map(r => r.buffer), this.params, this.grains, this.marks, this.cells, this.touched, this.list, this.many, this.fieldBuffer, this.atlas, this.map, this.shell, this.puffs]) b?.destroy(); }
}
