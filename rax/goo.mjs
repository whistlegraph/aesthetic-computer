// A field is a smooth union of up to eight signed sphere distances. One
// rectangle bounds the work on screen. Only hits write colour and depth.
import { NEAR, FAR, SHARE } from './planet.mjs';
import { finishTag, GLOSS_SURFACE, SMOOTH_SURFACE } from './skin.mjs';

const LIMIT = 24, STRIDE = 20 + 8 * 8; // five vec4s and eight (sphere, ink) pairs
export class GooPass {
  constructor(device, pipeline, layers) {
    this.data = new Float32Array(LIMIT * STRIDE);
    this.begin();
    this.device = device;
    this.pipeline = pipeline;
    if (!device) return;
    this.buffer = device.createBuffer({ size: this.data.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST });
    for (const layer of layers) {
      layer.goo = device.createBindGroup({ layout: pipeline.getBindGroupLayout(0), entries: [
        { binding: 0, resource: { buffer: layer.zoom } },
        { binding: 8, resource: { buffer: this.buffer } },
      ] });
    }
  }
  begin() { this.count = 0; this.area = 0; }
  // Return false to keep the ordinary orb drawing if the frame is full.
  add(field, m, scale, p) {
    if (this.count >= LIMIT || !scale) return false;
    const base = this.count * STRIDE, data = this.data;
    const size = Math.abs(scale), k = size * field.blend;
    let x0 = Infinity, y0 = Infinity, z0 = Infinity, x1 = -Infinity, y1 = -Infinity, z1 = -Infinity;
    let at = base + 20;
    for (const { center: [x,y,z], radius, color } of field.balls) {
      const a = m[0]*x + m[1]*y + m[2]*z + m[3];
      const b = m[4]*x + m[5]*y + m[6]*z + m[7];
      const c = m[8]*x + m[9]*y + m[10]*z + m[11];
      // Each smooth union can extend the previous minimum by k/4, but
      // the total extension stays below k even for coincident spheres.
      const r = size * radius, pad = field.balls.length > 1 ? r + k : r;
      x0 = Math.min(x0, a-pad); x1 = Math.max(x1, a+pad);
      y0 = Math.min(y0, b-pad); y1 = Math.max(y1, b+pad);
      z0 = Math.min(z0, c-pad); z1 = Math.max(z1, c+pad);
      data.set([a, b, c, r, color[0]/255, color[1]/255, color[2]/255, 0], at);
      at += 8;
    }
    z0 = Math.max(NEAR, z0);
    if (z1 <= z0) return true;
    const sx = p.sx * (p.stretch || 1), sy = p.sy * (p.stretch || 1);
    const tx = p.shiftX || 0, ty = p.shiftY || 0;
    const left = Math.max(-1, tx + sx * x0 / (x0 < 0 ? z0 : z1));
    const right = Math.min(1, tx + sx * x1 / (x1 > 0 ? z0 : z1));
    const bottom = Math.max(-1, ty + sy * y0 / (y0 < 0 ? z0 : z1));
    const top = Math.min(1, ty + sy * y1 / (y1 > 0 ? z0 : z1));
    if (left >= right || bottom >= top) return true;
    const area = (right-left)*(top-bottom) / 4;
    if (this.area + area > 3) return false;
    const { split, open, a, b, c, d } = p.range;
    data.set([left, bottom, right, top, sx, sy, tx, ty,
      z0, z1, k, field.balls.length, a, b, c, d,
      Math.min(split, FAR), open, finishTag(field.material), p.lift & 8], base);
    this.area += area;
    this.count++;
    p.nearest = Math.min(p.nearest, z0);
    return true;
  }
  upload() {
    if (this.count) this.device.queue.writeBuffer(this.buffer, 0, this.data, 0, this.count * STRIDE);
  }
  encode(pass, layer) {
    if (!this.count) return;
    pass.setPipeline(this.pipeline);
    pass.setBindGroup(0, layer.goo);
    pass.draw(6, this.count);
  }
}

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
@vertex fn gooVertex(@builtin(vertex_index) vertexId: u32, @builtin(instance_index) id: u32) -> GooRay {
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
@fragment fn gooFragment(in: GooRay) -> GooPixel {
  let id = in.id;
  let span = fields[id].span;
  let ray = normalize(in.ray);
  var travel = span.x / ray.z;
  let end = span.y / ray.z;
  var found = false;
  for (var step = 0; step < 56 && travel <= end; step++) {
    let d = abs(gooSample(id, ray * travel, false).distance);
    if (d < max(.00004, travel * .00018)) { found = true; break; }
    travel += d;
  }
  if (!found) { discard; }
  let p = ray * travel;
  let style = fields[id].style;
  let invZ = 1. / p.z;
  if (style.w > 0. && layer.portalHead.w > 0.) {
    let camera = fields[id].camera;
    if (throughPortal(in.ray.xy * camera.xy + camera.zw, invZ)) { discard; }
  }
  let hit = gooSample(id, p, true);
  let n = hit.gradient / max(.000001, length(hit.gradient));
  let light = normalize(vec3f(-.45, .78, -.55));
  var color = hit.ink * (.55 + .45 * max(0., dot(n, light)));
  if (style.z == ${SMOOTH_SURFACE}.) { color = hit.ink; }
  if (style.z <= ${GLOSS_SURFACE}.) { color = objectFinish(color, n, p, layer.lamp, style.z); }
  let range = fields[id].depth;
  var depth = range.x - range.y * invZ;
  if (p.z > style.x) { depth = select(${SHARE}, range.z - range.w * invZ, p.z >= style.y); }
  let nv = sqrt(clamp(invZ * .5, 0., 1.));
  let high = floor(nv * 255.) / 255.;
  return GooPixel(vec4f(color, 1.), vec4f(0., high, 0., (nv-high)*255.), depth * .5 + .5);
}`;
