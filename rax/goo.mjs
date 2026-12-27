// A field is a smooth union of up to eight signed sphere distances. One
// rectangle bounds the work on screen. Only hits write world colour and depth.
import { NEAR, FAR, SHARE } from './planet.mjs';
import { finishTag, GLOSS_SURFACE, SMOOTH_SURFACE } from './skin.mjs';

export const LIMIT = 176, STRIDE = 20 + 8 * 8; // five vec4s and eight (sphere, ink) pairs
export const GORE_SURFACE = -90; // 🫠 (wet meat, gore-goo.mjs: only a field wears it)
export const BUBBLE_SURFACE = -91; // 🫧 (a skin of blood round air: drawn last, over what is behind it)
const SURFACES = { gore: GORE_SURFACE, bubble: BUBBLE_SURFACE };
export class GooPass {
  constructor(device, pipeline, layers, hudPipeline, bubblePipeline = null) {
    this.data = new Float32Array(LIMIT * STRIDE);
    this.begin();
    this.device = device;
    this.pipeline = pipeline;
    this.hudPipeline = hudPipeline;
    this.bubblePipeline = bubblePipeline;
    if (!device) return;
    this.buffer = device.createBuffer({ size: this.data.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST });
    const bind = (pipe, layer) => device.createBindGroup({ layout: pipe.getBindGroupLayout(0), entries: [
      { binding: 0, resource: { buffer: layer.zoom } },
      { binding: 8, resource: { buffer: this.buffer } },
    ] });
    for (const layer of layers) { layer.goo = bind(pipeline, layer); if (bubblePipeline) layer.bubbles = bind(bubblePipeline, layer); }
    this.world = layers[0];
  }
  begin() { this.count = this.hudCount = this.area = this.bubbles = 0; }
  // HUD fields grow from the other end. They share the work budget, but
  // never enter either world layer, change its depth range or bend in the lens.
  add(field, m, scale, p, hud = false) {
    if (this.count + this.hudCount >= LIMIT || !scale) return false;
    const base = (hud ? LIMIT - 1 - this.hudCount : this.count) * STRIDE, data = this.data;
    const size = Math.abs(scale), k = size * field.blend;
    let x0 = Infinity, y0 = Infinity, z0 = Infinity, x1 = -Infinity, y1 = -Infinity, z1 = -Infinity;
    let at = base + 20;
    for (const { center: [x,y,z], radius, color } of field.balls) {
      const a = m[0]*x + m[1]*y + m[2]*z + m[3];
      const b = m[4]*x + m[5]*y + m[6]*z + m[7];
      const c = m[8]*x + m[9]*y + m[10]*z + m[11];
      // Each smooth union can extend the previous minimum by k/4, but
      // the total extension stays below k even for coincident spheres.
      const r = size * radius, pad = r + (hud ? k * 1.6 : field.balls.length > 1 ? k : 0);
      x0 = Math.min(x0, a-pad); x1 = Math.max(x1, a+pad);
      y0 = Math.min(y0, b-pad); y1 = Math.max(y1, b+pad);
      z0 = Math.min(z0, c-pad); z1 = Math.max(z1, c+pad);
      data.set([a, b, c, r, color[0]/255, color[1]/255, color[2]/255, color[3] ?? 0], at);
      at += 8;
    }
    z0 = Math.max(NEAR, z0);
    if (z1 <= z0) return true;
    const sx = p.sx * (p.stretch || 1), sy = p.sy * (p.stretch || 1);
    const tx = p.shiftX || 0, ty = p.shiftY || 0;
    const eyes = p.eyeBounds;
    const margin = eyes ? eyes.gap/z0 + eyes.turn : 0;
    const left = Math.max(-1, tx - sx*margin + sx * x0 / (x0 < 0 ? z0 : z1));
    const right = Math.min(1, tx + sx*margin + sx * x1 / (x1 > 0 ? z0 : z1));
    const bottom = Math.max(-1, ty - sy*margin + sy * y0 / (y0 < 0 ? z0 : z1));
    const top = Math.min(1, ty + sy*margin + sy * y1 / (y1 > 0 ? z0 : z1));
    if (left >= right || bottom >= top) return true;
    const area = (right-left)*(top-bottom) / 4;
    if (this.area + area > 3) return false;
    const range = p.range;
    data.set([left, bottom, right, top, sx, sy, tx, ty,
      z0, z1, k, field.balls.length, range?.a ?? 0, range?.b ?? 0, range?.c ?? 0, range?.d ?? 0,
      Math.min(range?.split ?? FAR, FAR), range?.open ?? 0, SURFACES[field.material] ?? finishTag(field.material), p.lift & 8], base);
    this.area += area;
    if (hud) this.hudCount++;
    else {
      this.count++;
      if (field.material === 'bubble') this.bubbles++;
      p.nearest = Math.min(p.nearest, z0);
    }
    return true;
  }
  upload() {
    if (this.count) this.device.queue.writeBuffer(this.buffer, 0, this.data, 0, this.count * STRIDE);
    if (this.hudCount) {
      const i = (LIMIT - this.hudCount) * STRIDE;
      this.device.queue.writeBuffer(this.buffer, i * 4, this.data, i, this.hudCount * STRIDE);
    }
  }
  encodeHudGL(gl, program) {
    const { made, at } = program;
    gl.useProgram(made);
    gl.uniform1i(at.world, 0);
    for (let i = LIMIT - this.hudCount; i < LIMIT; i++) {
      gl.uniform4fv(at['field[0]'], this.data, i * STRIDE, STRIDE);
      gl.drawArrays(gl.TRIANGLE_STRIP, 0, 4);
    }
  }
  encodeHud(pass) {
    if (!this.hudCount) return;
    // The wide world layer is complete before the HUD pass. A resize replaces its view.
    if (this.world && this.reflection !== this.world.view) {
      this.reflection = this.world.view;
      this.hudGroup = this.device.createBindGroup({ layout: this.hudPipeline.getBindGroupLayout(0), entries: [
        { binding: 0, resource: { buffer: this.world.zoom } },
        { binding: 8, resource: { buffer: this.buffer } },
        { binding: 9, resource: this.reflection },
      ] });
    }
    pass.setPipeline(this.hudPipeline);
    pass.setBindGroup(0, this.hudGroup);
    pass.draw(6, this.hudCount, 0, LIMIT - this.hudCount);
  }
  encode(pass, layer) {
    if (!this.count) return;
    pass.setPipeline(this.pipeline);
    pass.setBindGroup(0, layer.goo);
    pass.draw(6, this.count);
  }
  // After the whole world, so that it is seen through them.
  encodeBubbles(pass, layer) {
    if (!this.bubbles || !layer.bubbles) return;
    pass.setPipeline(this.bubblePipeline);
    pass.setBindGroup(0, layer.bubbles);
    pass.draw(6, this.count);
  }
}

// A little perspective camera for KidLisp fields drawn on the HUD. x and y
// are the screen pixel under the model origin, scale is pixels per model unit.
// The original orb triangles stay available on WebGL and at the field limit.
export function overlayGoo(projector, vertices, width, height, x, y, scale, centerY = 0) {
  if (projector.immersive || projector.worldOnly || !vertices.volumes?.length) return;
  const pass = projector.scene.goo ?? projector.scene.hudGoo;
  const distance = 20;
  const m = [1,0,0,0, 0,1,0,-centerY, 0,0,1,distance];
  const camera = { sx: 2 * scale * distance / width, sy: 2 * scale * distance / height,
    shiftX: 2 * x / width - 1, shiftY: 1 - 2 * y / height };
  for (const field of vertices.volumes) {
    if ((pass?.hudPipeline || projector.scene.hudGoo) && pass.add(field, m, 1, camera, true)) continue;
    const mesh = vertices.slice(field.start, field.end);
    for (let i = 0; i < mesh.length; i += 6) {
      const z = distance + mesh[i+2], k = scale * distance / z;
      mesh[i] = width / 2 - x - k * mesh[i];
      mesh[i+1] = height / 2 - y + k * (mesh[i+1] - centerY);
      mesh[i+2] = z * .0001;
    }
    projector.overlay(mesh, width, height, true, .375);
  }
}

// WebGL only needs the two title fields. Use the same packed bounds and
// spheres as WebGPU, one small rectangle per field. Here texture Y points up.
export const gooVertexGL = `#version 300 es
uniform vec4 field[21];
out vec2 at;
void main() {
  at = mix(field[0].xy, field[0].zw, vec2(gl_VertexID & 1, gl_VertexID >> 1));
  gl_Position = vec4(at,0.,1.);
}`;
export const gooFragmentGL = `#version 300 es
precision highp float;
uniform vec4 field[21];
uniform sampler2D world;
in vec2 at;
out vec4 color;
vec4 sampleField(vec3 p) {
  float k = field[2].z;
  vec3 offset = p - field[5].xyz;
  vec4 hit = vec4(normalize(offset),length(offset)-field[5].w);
  for (int i=1; i<int(field[2].w); i++) {
    vec4 ball = field[5+i*2];
    vec3 delta = p - ball.xyz;
    float d = length(delta) - ball.w;
    float h = clamp(.5+.5*(hit.w-d)/k,0.,1.);
    hit = mix(hit,vec4(normalize(delta),d),h);
    hit.w -= k*h*(1.-h);
  }
  return hit;
}
void main() {
  vec4 camera = field[1];
  vec3 ray = normalize(vec3((at-camera.zw)/camera.xy,1.));
  float travel = field[2].x/ray.z, gap = field[2].z;
  vec3 n = vec3(0.);
  for (int i=0; i<56 && travel*ray.z<=field[2].y; i++) {
    vec4 hit = sampleField(ray*travel);
    float d = abs(hit.w);
    if (d < max(.00004,travel*.00018)) {
      n = normalize(hit.xyz);
      gap = 0.;
      break;
    }
    gap = min(gap,d);
    travel += d;
  }
  if (gap >= field[2].z) discard;
  if (gap > 0.) {
    float glow = 1.-gap/field[2].z;
    color = vec4(.84,.96,1.,.17*glow*glow);
    return;
  }
  vec3 reflected = reflect(ray,n);
  float fresnel = pow(1.-clamp(dot(-ray,n),0.,1.),3.);
  vec3 through = textureLod(world,(at-n.xy*camera.xy*.021)*.5+.5,0.).rgb;
  vec3 mirror = textureLod(world,reflected.xy*.44+.5,0.).rgb;
  float glint = pow(max(0.,dot(reflected,normalize(vec3(-.48,.69,-.53)))),48.);
  vec3 light = vec3(.83,.96,1.)*(.035+.48*fresnel+glint);
  color = vec4(mix(through,mirror,.18+.58*fresnel)+light,.60+.38*fresnel);
}`;

export const gooShader = `
struct GooBall { sphere: vec4f, ink: vec4f }
struct Field {
  rect: vec4f, camera: vec4f, span: vec4f, depth: vec4f, style: vec4f,
  balls: array<GooBall, 8>
}
@group(0) @binding(8) var<uniform> fields: array<Field, ${LIMIT}>;
struct GooRay {
  @builtin(position) position: vec4f,
  @location(0) ray: vec3f,
  @location(1) @interpolate(flat) id: u32
}
// (Bubbles are among the other fields, and each pass draws only its own.)
@vertex fn gooVertex(@builtin(vertex_index) vertexId: u32, @builtin(instance_index) id: u32) -> GooRay {
  if (fields[id].style.z == ${BUBBLE_SURFACE}.) { return GooRay(vec4f(2.,2.,0.,1.), vec3f(0.,0.,1.), id); }
  return gooCorner(vertexId, id);
}
@vertex fn bubbleVertex(@builtin(vertex_index) vertexId: u32, @builtin(instance_index) id: u32) -> GooRay {
  if (fields[id].style.z != ${BUBBLE_SURFACE}.) { return GooRay(vec4f(2.,2.,0.,1.), vec3f(0.,0.,1.), id); }
  return gooCorner(vertexId, id);
}
fn gooCorner(vertexId: u32, id: u32) -> GooRay {
  let rect = fields[id].rect;
  let camera = fields[id].camera;
  let corner = array<vec2f,6>(vec2f(0.,0.), vec2f(1.,0.), vec2f(0.,1.),
    vec2f(0.,1.), vec2f(1.,0.), vec2f(1.,1.))[vertexId];
  let at = mix(rect.xy, rect.zw, corner);
  return GooRay(vec4f((at - layer.detailCenter) * layer.zoom, 0., 1.),
    vec3f((at - camera.zw) / camera.xy, 1.), id);
}
struct GooHit { distance: f32, gradient: vec3f, ink: vec3f }
// The derivative of the smooth minimum is the same weighted average as
// the ink. Only compute that gradient once, at the final surface sample.
fn gooSample(id: u32, p: vec3f, shade: bool) -> GooHit {
  let span = fields[id].span;
  let k = max(span.z, .000001);
  let first = fields[id].balls[0];
  let offset = p - first.sphere.xyz;
  let radius = length(offset);
  var hit = GooHit(radius - first.sphere.w, vec3f(0.), first.ink.rgb);
  if (shade) { hit.gradient = offset / max(.000001, radius); }
  for (var i = 1u; i < u32(span.w); i++) {
    let ball = fields[id].balls[i];
    let diff = p - ball.sphere.xyz;
    let len = length(diff);
    let d = len - ball.sphere.w;
    let h = clamp(.5 + .5 * (hit.distance - d) / k, 0., 1.);
    hit.distance = mix(hit.distance, d, h) - k*h*(1.-h);
    if (shade) {
      hit.gradient = mix(hit.gradient, diff / max(.000001, len), h);
      hit.ink = mix(hit.ink, ball.ink.rgb, h);
    }
  }
  return hit;
}
struct GooPixel {
  @location(0) color: vec4f, @location(1) screen: vec4f, @builtin(frag_depth) depth: f32
}
// For the marquee a near miss supplies a soft rim. The world path
// still discards every miss, including the pixels behind a portal.
struct GooTrace { travel: f32, gap: f32 }
fn gooTrace(id: u32, origin:vec3f, ray: vec3f, halo: bool) -> GooTrace {
  let span = fields[id].span;
  var travel = span.x / ray.z;
  let end = span.y / ray.z;
  var closest = GooTrace(0., 1e6);
  for (var step = 0; step < 56 && travel <= end; step++) {
    let d = abs(gooSample(id, origin + ray * travel, false).distance);
    if (d < max(.00004, travel * .00018)) { return GooTrace(travel, 0.); }
    if (halo && d < closest.gap) { closest = GooTrace(travel, d); }
    travel += d;
  }
  return closest;
}
fn gooSurface(hit: GooHit, p: vec3f, material: f32, lamp: vec3f) -> vec3f {
  let n = hit.gradient / max(.000001, length(hit.gradient));
  let light = normalize(vec3f(-.45, .78, -.55));
  if (material == ${GORE_SURFACE}.) {
    // Slime over meat: light soaks in and comes out redder, the rim takes the sky, and two hard glints ride on top.
    let toEye = -normalize(p);
    let sun = normalize(lamp + vec3f(0., .0001, 0.));
    let facing = clamp(dot(n, toEye), 0., 1.);
    let soak = clamp(dot(n, sun) * .6 + .4, 0., 1.);
    let rim = pow(1. - facing, 3.);
    let through = pow(clamp(dot(-toEye, sun), 0., 1.), 3.) * (1. - facing);
    var wet = hit.ink * mix(vec3f(.42,.26,.3), vec3f(1.12,1.,.98), soak) + vec3f(.55,.05,.04) * through;
    wet = mix(wet, vec3f(.72,.8,.92), .42 * rim);
    let glint = max(0., dot(n, normalize(sun + toEye)));
    let window = max(0., dot(n, normalize(light + toEye)));
    return wet + vec3f(1.,.97,.93) * (.95 * smoothstep(.985, .996, glint) + .3 * pow(glint, 24.) + .28 * pow(window, 60.));
  }
  var color = hit.ink * (.55 + .45 * max(0., dot(n, light)));
  if (material == ${SMOOTH_SURFACE}.) { color = hit.ink; }
  if (material <= ${GLOSS_SURFACE}.) { color = objectFinish(color, n, p, lamp, material); }
  return color;
}
@group(0) @binding(9) var gooWorld: texture_2d<f32>;
fn gooWorldAt(at: vec2f) -> vec3f {
  let size = vec2i(textureDimensions(gooWorld));
  let uv = at * vec2f(.5,-.5) + .5;
  return textureLoad(gooWorld, clamp(vec2i(uv * vec2f(size)), vec2i(0), size - 1), 0).rgb;
}
@fragment fn gooHudFragment(in: GooRay) -> @location(0) vec4f {
  let ray = normalize(in.ray);
  let trace = gooTrace(in.id, vec3f(0.), ray, true);
  let reach = fields[in.id].span.z;
  if (trace.gap >= reach) { discard; }
  let p = ray * trace.travel;
  let hit = gooSample(in.id, p, true);
  if (trace.gap > 0.) {
    let glow = 1. - trace.gap / reach;
    return vec4f(.84,.96,1., .17 * glow * glow);
  }
  let camera = fields[in.id].camera;
  let at = in.ray.xy * camera.xy + camera.zw;
  let n = normalize(hit.gradient);
  let reflected = reflect(ray, n);
  let fresnel = pow(1. - clamp(dot(-ray,n), 0., 1.), 3.);
  let through = gooWorldAt(at - n.xy * camera.xy * .021);
  let mirror = gooWorldAt(reflected.xy * .88);
  let glint = pow(max(0., dot(reflected, normalize(vec3f(-.48,.69,-.53)))), 48.);
  let light = vec3f(.83,.96,1.) * (.035 + .48 * fresnel + glint);
  return vec4f(mix(through, mirror, .18 + .58 * fresnel) + light, .60 + .38 * fresnel);
}
@fragment fn gooFragment(in: GooRay) -> GooPixel {
  let id = in.id;
  let origin = vec3f(layer.cone.x,0.,0.);
  let ray = normalize(in.ray + vec3f(layer.cone.zw-vec2f(layer.cone.x*layer.cone.y,0.),0.));
  let trace = gooTrace(id, origin, ray, false);
  if (trace.gap > 0.) { discard; }
  let p = origin + ray * trace.travel;
  let style = fields[id].style;
  let invZ = 1. / p.z;
  if (style.w > 0. && layer.portalHead.w > 0.) {
    let camera = fields[id].camera;
    if (throughPortal(p.xy * invZ * camera.xy + camera.zw, invZ)) { discard; }
  }
  let color = gooSurface(gooSample(id, p, true), p, style.z, layer.lamp);
  let range = fields[id].depth;
  var depth = range.x - range.y * invZ;
  if (p.z > style.x) { depth = select(${SHARE}, range.z - range.w * invZ, p.z >= style.y); }
  let nv = sqrt(clamp(invZ * select(.5,.05,layer.cone.x!=0.), 0., 1.));
  let high = floor(nv * 255.) / 255.;
  return GooPixel(vec4f(color, 1.), vec4f(0., high, 0., (nv-high)*255.), depth * .5 + .5);
}
// 🫧 A thin skin: clear in the middle, where it is looked straight through, and thick and red at the rim.
// The more it is blown up (ink.w, 0 to 1) the clearer it is, with the colours of a soap film coming into it.
@fragment fn bubbleFragment(in: GooRay) -> GooPixel {
  let id = in.id;
  let origin = vec3f(layer.cone.x,0.,0.);
  let ray = normalize(in.ray + vec3f(layer.cone.zw-vec2f(layer.cone.x*layer.cone.y,0.),0.));
  let trace = gooTrace(id, origin, ray, false);
  if (trace.gap > 0.) { discard; }
  let p = origin + ray * trace.travel;
  let style = fields[id].style;
  let invZ = 1. / p.z;
  if (style.w > 0. && layer.portalHead.w > 0.) {
    let camera = fields[id].camera;
    if (throughPortal(p.xy * invZ * camera.xy + camera.zw, invZ)) { discard; }
  }
  let hit = gooSample(id, p, true);
  let n = normalize(hit.gradient);
  let thin = fields[id].balls[0].ink.w;
  let toEye = -ray;
  let sun = normalize(layer.lamp + vec3f(0., .0001, 0.));
  let facing = clamp(dot(n, toEye), 0., 1.);
  let rim = pow(1. - facing, 2.2);
  let film = .5 + .5 * cos(6.283 * (vec3f(0.,.33,.67) + facing * 1.6 + n.y * .5 + thin));
  let lit = .55 + .45 * clamp(dot(n, sun), 0., 1.);
  var color = mix(hit.ink * lit, vec3f(1.,.42,.38), .65 * rim) + film * vec3f(.34,.26,.42) * thin * rim;
  // A hard glint in front, and the sun again on the inside of the far wall.
  let glint = smoothstep(.975, .992, dot(n, normalize(sun + toEye)));
  let inner = smoothstep(.9, .985, dot(vec3f(-n.xy, n.z), normalize(sun + toEye))) * .45;
  let shine = clamp(glint + inner, 0., 1.);
  color = mix(color, vec3f(1.,.95,.92), shine);
  let alpha = clamp(mix(.4, .13, thin) + .62 * rim + .85 * shine, 0., .96);
  let range = fields[id].depth;
  var depth = range.x - range.y * invZ;
  if (p.z > style.x) { depth = select(${SHARE}, range.z - range.w * invZ, p.z >= style.y); }
  return GooPixel(vec4f(color, alpha), vec4f(0.), depth * .5 + .5);
}`;
