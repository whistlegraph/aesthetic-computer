import { eyeVertexGL } from './eye-fusion.mjs';
// 🧱 Resident shapes: a shape that stays as it is (the arena, the tower's
// floors, the offices, the props) is sent to the card once and kept there,
// and each frame only where it stands is sent: twenty numbers a time it is
// drawn, however many faces it has. The card turns its corners to the eye,
// cuts it at the near plane and puts it on the picture, as project.mjs's
// flat path does in the page (RESIDENT_VERTEX, below, is that path, line for
// line). So the frame's cost in the page goes by how many things there are,
// not by how many faces they have.
//
// A shape becomes resident when it has been drawn the same (the same array,
// its numbers unchanged, a sample of them read each time) for a few frames
// running; one that changes goes back to the page until it is still again.
// WebGPU also streams the animated bodies and the versioned water grid.
// Projectors can keep these (project.mjs `resident`), on the
// WebGPU host (lens-host.mjs: Resident) and the WebGL 2 one (lens-host-gl.mjs:
// ResidentGL, the same shapes kept in textures), and only where the flat path would have
// drawn it: no planet, no lens in the page, no layered screen. A shape that wears
// textures (skin.mjs) takes its skin with it: after its corners, seven
// numbers a face, the texture's layer and each corner's place on it. The
// layer is the one the texture stood on when the shape was sent; when it
// moves (textures.mjs gives layers up and hands them out again) the shape
// goes back to the page for a few frames and is sent anew.
// (2026-12-04, @jeffrey: "perhaps we need to adopt a streaming geometry kind
// of model so despite geometric complexity we can have consistent performance".)

import { seaVertexShader } from './sea-return.mjs';
import { NEAR, SHARE } from './planet.mjs';
import { SKIN_FLOATS, isObjectSurface, OCEAN_SURFACE, PETAL_SURFACE } from './skin.mjs';
// (A pigment, PETAL_SURFACE and below, is drawn from its triangles' UVs as a picture is: skin.mjs isPigmentSurface.)

export const RESIDENT_STILL = 3; // frames a shape must be drawn unchanged before it is kept on the card
export const RESIDENT_LEAST = 48; // faces: a smaller shape is as soon drawn in the page
const RESIDENT_BYTES = 96 << 20; // what may be kept on the card at once; the least lately drawn go first past it
const SHEET_BLOCK = 1 << 20; // one growing water mesh per camera, including its UVs
const INSTANCE_FLOATS = 20; // three rows of the shape's turn to the eye, its marks, its lens
const SAMPLES = 61;
const animated = shape => shape.posed || shape.poseRevision != null;

// A cheap fingerprint of a shape's numbers: SAMPLES of them, spread across it, and its length.
function fingerprint(v) {
  const n = v.length, step = Math.max(1, Math.floor(n / SAMPLES));
  let h = n | 0;
  for (let i = 0; i < n; i += step) h = Math.imul(h ^ (v[i] * 4096) | 0, 16777619);
  return h ^ ((v[n - 1] * 4096) | 0);
}

// 🖼️ Each face's texture as the layer it stands on now (-1: none yet, or none; object finishes keep their negative tags).
function wornSkin(tris, skin, worn) {
  const worked = new Float32Array(tris * SKIN_FLOATS);
  worked.set(skin.subarray(0, worked.length));
  for (let i = 0; i < worked.length; i += SKIN_FLOATS) {
    const key = worked[i];
    worked[i] = isObjectSurface(key) ? key : key >= 0 ? worn.layers.get(key) ?? -1 : -1;
  }
  return worked;
}

// The bowl's stone and walkway come before the thin metal rim. At upload,
// find the first face that can cut a hole. Check the layers again at draw
// time since another picture may have taken a layer in the meantime.
function coveredRun(shape, skin, covered) {
  const layers = new Set();
  let end = 0;
  for (let i = 0; i < skin.length; i += SKIN_FLOATS) {
    const at = skin[i];
    if (at !== -1) {
      if (!covered[at]) break;
      layers.add(at);
    }
    const v = end * 18;
    // Cloud and spray particles can discard pixels independently of a skin.
    if (shape[v+3] < -8 || shape[v+9] < -8 || shape[v+15] < -8) break;
    end++;
  }
  return end >= RESIDENT_LEAST ? { end, layers: [...layers] } : null;
}

export class Resident {
  constructor(device, scene) {
    this.device = device;
    this.scene = scene; // (only a projector drawing into this scene may hand its shapes here)
    this.kept = new WeakMap(); // shape → { print, since, buffer, group, tris, bytes, used }
    this.live = new Set();
    this.bytes = 0;
    this.frameNo = 0;
    this.count = 0;
    this.sheetIndex = -1;
    this.instances = new Float32Array(INSTANCE_FLOATS * 256);
    this.gaps = [];
    this.draws = []; // [record, …] for this frame, in order
    this.frameData = new Float32Array(20);
    this.frameBuffer = device?.createBuffer ? device.createBuffer({ size: this.frameData.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST }) : null;
    this.ready = false; // (true once the host can draw what is kept: useLayouts, or ResidentGL's own)
    this.instanceBuffer = null;
    this.instanceCapacity = 0;
    this.layout = null; // the pipeline's group 1 and 2 layouts, set by the host (useLayouts)
    this.frameGroup = null;
    this.faces = 0; // faces kept this frame, for the stats
  }
  useLayouts(frameLayout, shapeLayout) { this.frameLayout = frameLayout; this.shapeLayout = shapeLayout; this.frameGroup = null; this.ready = true; }
  // Once a frame, before anything is drawn.
  begin() {
    this.frameNo++;
    this.count = 0;
    this.draws.length = 0;
    this.sheetIndex = -1;
    this.faces = 0;
    this.captured = false;
  }
  // 📏 The frame's depth and sliver rules, taken from the projector the first time it hands a shape over.
  capture(p) {
    const r = p.range, t = p.thin, d = this.frameData;
    d[0] = r.a; d[1] = r.b; d[2] = r.c; d[3] = r.d;
    d[4] = r.split === Infinity ? 1e30 : r.split; d[5] = r.open; d[6] = SHARE; d[7] = NEAR;
    d[8] = t ? 1 : 0; d[9] = t?.least || 0; d[10] = t?.facing || 0; d[11] = t?.fovea || 0;
    d[12] = t?.fx || 1; d[13] = t?.fy || 1; d[14] = t?.mx || 1; d[15] = t?.my || 1;
    d[16] = t?.cx || 0; d[17] = t?.cy || 0; d[18] = 0; d[19] = 0;
    this.captured = true;
  }
  // A shape to draw, turned to the eye by `m` (project.mjs modelToView: three rows of four). False: draw it in the page this time.
  // `skin` and `worn` (project.mjs `worn`): the shape's textures, and the layers they stand on now.
  // `sky`: 1 and up for a layer of the sky, which is drawn at a depth of its own at the far end (view.mjs), not at its corners'.
  add(shape, m, lift, blue, p, skin = null, worn = null, sky = 0, ocean = 0, sheet = false) {
    if (!this.ready || shape.length < RESIDENT_LEAST * 18) return false;
    if (sheet && this.sheetIndex >= 0) return false;
    let k = sheet ? this.pool : this.kept.get(shape);
    // A posed body has a fixed topology and cloth UVs. Its positions and
    // colours change every frame, so sampling them for stillness wastes work.
    const pose = !!(animated(shape) && (this.device || this.gl) && (skin ? worn : shape.poseRevision != null));
    const print = sheet || ocean || (pose ? worn?.mark ?? 0 : skin
      ? Math.imul(fingerprint(shape) ^ fingerprint(skin), 16777619) ^ worn.mark
      : fingerprint(shape));
    if (!k) {
      k = { print, since: this.frameNo, buffer: null, group: null, tris: Math.floor(shape.length / 18), bytes: 0, used: 0, skin, skinned: false };
      if (sheet) this.pool = k;
      else this.kept.set(shape, k);
      if (!ocean && !pose && !sheet) return false;
    }
    if (sheet) {
      // One buffer per camera. The shoreline and mirror cut can change
      // the triangle count, moving the UVs directly after the last face.
      if (shape !== k.source || skin !== k.skin) {
        if (k.buffer && shape.byteLength + skin.byteLength > k.bytes) this.drop(k);
        if (k.buffer) this.updateMesh(k, shape, skin);
        k.source = shape;
        k.skin = skin;
        k.tris = shape.length / 18;
      }
    } else if (pose) {
      // A school shares one pose across many transforms. Only an explicit
      // revision can prove that another draw won't overwrite a queued pose.
      const changed = k.print !== print || k.skin !== skin;
      const same = !changed && shape.poseRevision != null && k.poseRevision === shape.poseRevision;
      if (k.buffer && !same) {
        if (k.used === this.frameNo) return false;
        if (k.skinned !== !!skin) this.drop(k);
        else this.updateMesh(k, shape, changed && skin ? wornSkin(k.tris, skin, worn) : null);
      }
      k.poseRevision = shape.poseRevision;
      k.skin = skin;
      k.print = print;
    } else if (ocean) {
      // Keep one storage buffer. Only the camera transform changes between samples.
      if (k.buffer && k.print !== ocean) {
        this.device.queue.writeBuffer(k.buffer, 0, shape);
        this.device.queue.writeBuffer(k.buffer, shape.byteLength, skin);
      }
      k.print = ocean;
    } else {
      if (k.print !== print || (k.skin || null) !== skin) { this.drop(k); k.print = print; k.skin = skin; k.since = this.frameNo; k.box = null; return false; }
      if (this.frameNo - k.since < RESIDENT_STILL) return false;
    }
    if (!k.buffer && !this.upload(shape, k, skin, worn)) return false;
    if (sheet) {
      this.sheetIndex = this.count;
      this.sheetAt = this.scene.triangleCount;
    }
    k.used = this.frameNo;
    if (!this.captured) this.capture(p);
    const at = this.count * INSTANCE_FLOATS;
    if (at + INSTANCE_FLOATS > this.instances.length) {
      const grown = new Float32Array(this.instances.length * 2);
      grown.set(this.instances);
      this.instances = grown;
    }
    const v = this.instances;
    for (let i = 0; i < 12; i++) v[at + i] = m[i];
    v[at + 12] = lift; v[at + 13] = blue; v[at + 14] = sky ? -sky : k.skinned ? 1 : 0; v[at + 15] = k.tris; // (a skin begins after the shape's last face)
    const stretch = p.card ? p.stretch || 1 : 1;
    v[at + 16] = p.sx * stretch; v[at + 17] = p.sy * stretch; v[at + 18] = p.shiftX || 0; v[at + 19] = p.shiftY || 0;
    this.gaps[this.count] = null;
    this.draws.push(k);
    this.last = k; // (the record of the shape just taken: project.mjs keeps its box there)
    this.count++;
    this.faces += k.tris;
    return true;
  }
  // The lens packs HUD triangles after the world. Recover the sheet's
  // insertion point in that same world order, even across a merged HUD run.
  sheetStart(hudRuns) {
    if (this.sheetIndex < 0) return null;
    let at = this.sheetAt;
    if (hudRuns) for (let i = 0; i < hudRuns.length && hudRuns[i] < this.sheetAt; i += 2)
      at -= Math.min(this.sheetAt, hudRuns[i + 1]) - hudRuns[i];
    return at;
  }
  updateMesh(k, shape, skin) {
    this.device.queue.writeBuffer(k.buffer, 0, shape);
    if (skin) this.device.queue.writeBuffer(k.buffer, shape.byteLength, skin);
  }
  // A hidden run on the last instance. Keep the full shape's face count
  // in the instance so both shaders still find its texture coordinates.
  skip(first, count) {
    const end = Math.min(this.last.tris, first + count);
    this.gaps[this.count - 1] = {first, end};
    this.faces -= end - first;
  }
  upload(shape, k, skin = null, worn = null) {
    const required = shape.byteLength + (skin ? k.tris * SKIN_FLOATS * 4 : 0);
    // A crest adds a few faces on almost every sample. Keep the allocation
    // through the rise and fall. UVs still follow the *active* face count.
    // Never evict another shape just to reserve unused space.
    const capacity = k === this.pool ? Math.ceil(required / SHEET_BLOCK) * SHEET_BLOCK : required;
    const bytes = this.bytes + capacity <= RESIDENT_BYTES ? capacity : required;
    if (this.bytes + bytes > RESIDENT_BYTES) this.evict(bytes);
    if (this.bytes + bytes > RESIDENT_BYTES) return false;
    const worked = skin && worn ? wornSkin(k.tris, skin, worn) : skin;
    k.covered = this.coveredLayers && worn && !animated(shape)
      ? coveredRun(shape, worked, this.coveredLayers) : null;
    k.skinned = !!skin;
    this.store(k, shape, worked, bytes);
    k.bytes = bytes;
    this.bytes += bytes;
    this.live.add(k);
    return true;
  }
  // The shape (and its skin after it) kept on the card: k.buffer, and whatever the host draws it by.
  store(k, shape, worked, bytes) {
    k.buffer = this.device.createBuffer({ size: Math.max(16, bytes), usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST });
    this.device.queue.writeBuffer(k.buffer, 0, shape.buffer, shape.byteOffset, shape.byteLength);
    if (worked) this.device.queue.writeBuffer(k.buffer, shape.byteLength, worked);
    k.group = this.device.createBindGroup({ layout: this.shapeLayout, entries: [{ binding: 0, resource: { buffer: k.buffer } }] });
  }
  drop(k) {
    if (!k.buffer) return;
    this.releaseMesh(k);
    // Unlike the WeakMap keys, the pool record lives through the dry season.
    if (k === this.pool) k.source = k.skin = null;
    k.buffer = k.group = null;
    this.bytes -= k.bytes;
    k.bytes = 0;
    this.live.delete(k);
  }
  releaseMesh(k) { k.buffer.destroy(); }
  // The least lately drawn go first, until `room` more bytes fit; and any not drawn for ten seconds go anyway.
  evict(room = 0) {
    const order = [...this.live].sort((a, b) => a.used - b.used);
    for (const k of order) {
      if (this.bytes + room <= RESIDENT_BYTES && this.frameNo - k.used < 600) break;
      if (k.used === this.frameNo) break;
      this.drop(k);
    }
  }
  // 📤 This frame's numbers to the card, before the pass that draws them.
  flush() {
    if ((this.frameNo & 255) === 0) this.evict();
    if (!this.count) return false;
    const device = this.device, bytes = this.count * INSTANCE_FLOATS * 4;
    if (bytes > this.instanceCapacity) {
      this.instanceBuffer?.destroy();
      this.instanceCapacity = Math.max(bytes, this.instanceCapacity * 2, 4096);
      this.instanceBuffer = device.createBuffer({ size: this.instanceCapacity, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST });
      this.frameGroup = null;
    }
    if (!this.frameGroup) this.frameGroup = device.createBindGroup({ layout: this.frameLayout, entries: [
      { binding: 0, resource: { buffer: this.frameBuffer } }, { binding: 1, resource: { buffer: this.instanceBuffer } }] });
    device.queue.writeBuffer(this.frameBuffer, 0, this.frameData);
    device.queue.writeBuffer(this.instanceBuffer, 0, this.instances, 0, this.count * INSTANCE_FLOATS);
    return true;
  }
  // ✏️ Into a pass whose pipeline and group 0 are already set.
  encode(pass, sheet = false, normal, covered) {
    pass.setBindGroup(1, this.frameGroup);
    for (let i = 0; i < this.draws.length; i++) {
      if ((i === this.sheetIndex) !== sheet) continue;
      const k = this.draws[i];
      pass.setBindGroup(2, k.group);
      const gap = this.gaps[i];
      const first = gap?.first ?? k.tris;
      const run = covered && k.covered;
      const end = run && run.layers.every(layer => this.coveredLayers[layer]) ? Math.min(first, run.end) : 0;
      if (end) {
        pass.setPipeline(covered);
        pass.draw(end * 6, 1, 0, i);
        pass.setPipeline(normal);
      }
      if (first > end) pass.draw((first - end) * 6, 1, end * 6, i);
      if (gap && gap.end < k.tris) pass.draw((k.tris - gap.end) * 6, 1, gap.end * 6, i);
    }
  }
  destroy() { for (const k of [...this.live]) this.drop(k); this.frameBuffer?.destroy(); this.instanceBuffer?.destroy(); }
}

// 🧱 The same, for WebGL 2 (lens-host-gl.mjs), which has no storage buffers: each shape is kept in a float texture
// (RGBA32F, SHAPE_ROW texels a row: its corners, then its skin), read by RESIDENT_VERTEX_GL, and drawn one draw call a
// shape with its twenty numbers given as uniforms. (2026-12-06, @jeffrey: "our webgl2 renderer should be very fast!":
// Firefox draws rax with WebGL 2, and its frame's JavaScript was 10 ms against Chrome's WebGPU 1.3, as the page sent
// every face of the world each frame.)
const SHAPE_ROW = 2048;
export class ResidentGL extends Resident {
  constructor(gl, scene) {
    super(null, scene);
    this.gl = gl;
    this.ready = true;
  }
  store(k, shape, worked, bytes) {
    const gl = this.gl, floats = shape.length + (worked ? worked.length : 0);
    const texels = Math.ceil((this.pool === k ? bytes / 4 : floats) / 4), rows = Math.ceil(texels / SHAPE_ROW);
    const data = new Float32Array(rows * SHAPE_ROW * 4);
    data.set(shape);
    if (worked) data.set(worked, shape.length);
    if (animated(shape) || this.pool === k) k.stream = data;
    k.buffer = gl.createTexture();
    gl.activeTexture(gl.TEXTURE4);
    gl.bindTexture(gl.TEXTURE_2D, k.buffer);
    gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, gl.NEAREST);
    gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, gl.NEAREST);
    gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA32F, SHAPE_ROW, rows, 0, gl.RGBA, gl.FLOAT, data);
    gl.activeTexture(gl.TEXTURE0);
  }
  updateMesh(k, shape, skin) {
    // The final row of positions may also contain the first UVs. Keep the
    // padded texture around so a partial upload preserves that shared row.
    const {gl} = this, data = k.stream;
    data.set(shape);
    if (skin) data.set(skin, shape.length);
    const rows = Math.ceil((shape.length + (skin?.length || 0)) / (SHAPE_ROW * 4));
    gl.activeTexture(gl.TEXTURE4);
    gl.bindTexture(gl.TEXTURE_2D, k.buffer);
    gl.texSubImage2D(gl.TEXTURE_2D, 0, 0, 0, SHAPE_ROW, rows, gl.RGBA, gl.FLOAT, data);
    gl.activeTexture(gl.TEXTURE0);
  }
  releaseMesh(k) {
    k.stream = null;
    this.gl.deleteTexture(k.buffer);
  }
  flush() {
    if ((this.frameNo & 255) === 0) this.evict();
    return this.count > 0;
  }
  // ✏️ With RESIDENT_VERTEX_GL's program in use (`at`: its uniforms), texture unit 4 free.
  draw(at, sheet = false) {
    const gl = this.gl;
    gl.uniform4fv(at['frame[0]'], this.frameData, 0, 20);
    gl.uniform1i(at.shapeData, 4);
    gl.activeTexture(gl.TEXTURE4);
    gl.bindSampler(4, null);
    for (let i = 0; i < this.draws.length; i++) {
      if ((i === this.sheetIndex) !== sheet) continue;
      const k = this.draws[i];
      gl.bindTexture(gl.TEXTURE_2D, k.buffer);
      gl.uniform4fv(at['inst[0]'], this.instances, i * INSTANCE_FLOATS, INSTANCE_FLOATS);
      const gap = this.gaps[i];
      if (gap?.first) gl.drawArrays(gl.TRIANGLES, 0, gap.first * 6);
      const from = gap?.end || 0;
      if (from < k.tris) gl.drawArrays(gl.TRIANGLES, from * 6, (k.tris - from) * 6);
    }
    gl.activeTexture(gl.TEXTURE0);
  }
  forget() { this.live.clear(); this.bytes = 0; this.pool = null; this.kept = new WeakMap(); } // (a lost context took every texture with it)
  destroy() { for (const k of [...this.live]) this.drop(k); }
}

// 🖊️ RESIDENT_VERTEX, below, line for line in GLSL ES 3.00, for the WebGL 2 world's fragments (lens-host-gl.mjs WORLD_FRAGMENT).
// A face's eighteen numbers are read as six texels, its skin's seven as three.
export const RESIDENT_VERTEX_GL = `#version 300 es
precision highp float;
precision highp int;
uniform highp sampler2D shapeData;
${seaVertexShader(false)}
${eyeVertexGL}
uniform vec4 frame[5]; // range, split, thin0, thin1, thin2
uniform vec4 inst[5]; // three rows of the turn to the eye, marks, lens
uniform float zoom;
uniform vec2 detailCenter;
out vec3 vColor;
out vec4 vTex;
out vec2 vAt;
out vec3 vEdge;
out float vWave;
vec4 texel(int t) { return texelFetch(shapeData, ivec2(t & ${SHAPE_ROW - 1}, t >> ${Math.log2(SHAPE_ROW)}), 0); }
float residentDepth(float z) {
  if (z <= frame[1].x) return frame[0].x - frame[0].y / z;
  if (z >= frame[1].y) return frame[0].z - frame[0].w / z;
  return frame[1].z;
}
void main() {
  gl_Position = vec4(2., 2., 2., 1.);
  vColor = vec3(0.); vTex = vec4(0., 0., 0., -1.); vAt = vec2(0.); vEdge = vec3(0.); vWave = 0.;
  int face = gl_VertexID / 6, slot = gl_VertexID % 6;
  float near = frame[1].w;
  vec4 marks = inst[3], lens = inst[4];
  float f[24];
  int start = face * 18, o = start & 3;
  for (int t = 0; t < 6; t++) { vec4 c = texel((start >> 2) + t); f[t * 4] = c.x; f[t * 4 + 1] = c.y; f[t * 4 + 2] = c.z; f[t * 4 + 3] = c.w; }
  float worn = -1.;
  float g[12];
  int so = 0;
  if (marks.z > .5) {
    int skin = int(marks.w) * 18 + face * 7;
    so = skin & 3;
    for (int t = 0; t < 3; t++) { vec4 c = texel((skin >> 2) + t); g[t * 4] = c.x; g[t * 4 + 1] = c.y; g[t * 4 + 2] = c.z; g[t * 4 + 3] = c.w; }
    worn = g[so];
  }
  vec3 p[3]; vec3 c[3]; vec2 uv[3];
  for (int j = 0; j < 3; j++) {
    int k = o + j * 6;
    vec4 v = vec4(f[k], f[k + 1], f[k + 2], 1.);
    p[j] = vec3(dot(inst[0], v), dot(inst[1], v), dot(inst[2], v));
    c[j] = vec3(f[k + 3], f[k + 4], f[k + 5]);
    uv[j] = (worn >= 0. || worn == ${OCEAN_SURFACE}. || worn <= ${PETAL_SURFACE}.) ? vec2(g[so + 1 + j * 2], g[so + 2 + j * 2]) : vec2(0.);
  }
  vec3 q[4]; vec3 qc[4]; vec2 quv[4];
  int kept = 0;
  for (int j = 0; j < 3; j++) {
    int prev = (j + 2) % 3;
    bool inside = p[j].z >= near;
    if (inside != (p[prev].z >= near)) {
      float t = (near - p[prev].z) / (p[j].z - p[prev].z);
      q[kept] = vec3(mix(p[prev].xy, p[j].xy, t), near); qc[kept] = mix(c[prev], c[j], t); quv[kept] = mix(uv[prev], uv[j], t);
      kept++;
    }
    if (inside) { q[kept] = p[j]; qc[kept] = c[j]; quv[kept] = uv[j]; kept++; }
  }
  bool second = slot >= 3;
  int corner = slot % 3;
  if (kept < 3 || (second && kept < 4)) return;
  ivec3 ids = second ? ivec3(0, 2, 3) : ivec3(0, 1, 2);
  vec2 s[3]; float z[3];
  for (int j = 0; j < 3; j++) { vec3 a = q[ids[j]]; z[j] = a.z; s[j] = a.xy * lens.xy / a.z + lens.zw; }
  vec2 mine = s[corner];
  vec4 t0 = frame[2];
  if (t0.x > .5) {
    vec4 t1 = frame[3], t2 = frame[4];
    vec2 m = (s[0] + s[1] + s[2]) / 3.;
    bool middle = t0.w > 0. && abs(m.x - t2.x) < t0.w && abs(m.y - t2.y) < t0.w;
    float px = middle ? t1.z : t1.x, py = middle ? t1.w : t1.y;
    float least = t0.y;
    float x0 = (s[0].x - m.x) / px, y0 = (s[0].y - m.y) / py;
    float x1 = (s[1].x - m.x) / px, y1 = (s[1].y - m.y) / py;
    float x2 = (s[2].x - m.x) / px, y2 = (s[2].y - m.y) / py;
    float e01 = (x1 - x0) * (x1 - x0) + (y1 - y0) * (y1 - y0);
    float e12 = (x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1);
    float e20 = (x0 - x2) * (x0 - x2) + (y0 - y2) * (y0 - y2);
    float span = e01 > e12 ? (e01 > e20 ? e01 : e20) : (e12 > e20 ? e12 : e20);
    float twice = abs((x1 - x0) * (y2 - y0) - (x2 - x0) * (y1 - y0));
    bool facing = false;
    if (span > least * least && twice * twice < least * least * span && twice > 1e-9 * span) {
      float kx = 1. / lens.x, ky = 1. / lens.y, ox = lens.z, oy = lens.w;
      float X0 = (s[0].x - ox) * kx * z[0], Y0 = (s[0].y - oy) * ky * z[0];
      float X1 = (s[1].x - ox) * kx * z[1], Y1 = (s[1].y - oy) * ky * z[1];
      float X2 = (s[2].x - ox) * kx * z[2], Y2 = (s[2].y - oy) * ky * z[2];
      vec3 n = cross(vec3(X1 - X0, Y1 - Y0, z[1] - z[0]), vec3(X2 - X0, Y2 - Y0, z[2] - z[0]));
      vec3 sum = vec3(X0 + X1 + X2, Y0 + Y1 + Y2, z[0] + z[1] + z[2]);
      float along = dot(n, sum);
      facing = along * along > t0.z * t0.z * dot(n, n) * dot(sum, sum);
    }
    if (facing) {
      float reach = sqrt(span);
      vec2 e = vec2(x2 - x1, y2 - y1);
      if (span == e01) e = vec2(x1 - x0, y1 - y0); else if (span != e12) e = vec2(x0 - x2, y0 - y2);
      e = e / reach;
      float grow = (least * reach) / twice - 1.;
      vec2 own = corner == 0 ? vec2(x0, y0) : corner == 1 ? vec2(x1, y1) : vec2(x2, y2);
      float d = (own.y * e.x - own.x * e.y) * grow;
      mine += vec2(-e.y * d * px, e.x * d * py);
    }
  }
  float depth = residentDepth(z[corner]);
  if (marks.z < -.5) depth = 1. + marks.z / 4194304.; // (🌌 a layer of the sky)
  vec3 colour = qc[ids[corner]];
  float w = 1. / max(1e-4, z[corner]);
  vTex = vec4(0., 0., w, worn);
  if (worn >= 0. || worn == ${OCEAN_SURFACE}. || worn <= ${PETAL_SURFACE}.) vTex = vec4(quv[ids[corner]] * w, w, worn);
  vec3 bent = bendSea(mine, vTex);
  vWave = bent.z;
  gl_Position = vec4((projectEye(bent.xy, w) - detailCenter) * zoom, depth, 1.); // (the page's depth as it is: WebGL's picture runs -1 to 1, WebGPU's 0 to 1)
  vColor = vec3(colour.r, colour.g + marks.x, colour.b + marks.y + (worn >= 0. ? 8. : 0.));
  vEdge = vec3(corner == 0 ? 1. : 0., corner == 1 ? 1. : 0., corner == 2 ? 1. : 0.);
  vAt = mine;
}`;

// 🖊️ The resident shapes' corners, worked out on the card as project.mjs
// works out a flat shape's (draw → put → emit): each face's three corners
// turned to the eye, cut at the near plane (a face crossing it is three or
// four corners, drawn as two triangles, the second empty when it is three),
// put on the picture, widened if it is a sliver (emit's 🪡 rule) and given
// its depth by the frame's range (planet.mjs depthAt). It is appended to the
// world's shader (lens-host.mjs), whose fragments it feeds: the same `Vertex`.
export const RESIDENT_VERTEX = `
struct ResidentFrame { range: vec4f, split: vec4f, thin0: vec4f, thin1: vec4f, thin2: vec4f }
struct ResidentInstance { r0: vec4f, r1: vec4f, r2: vec4f, marks: vec4f, lens: vec4f }
@group(1) @binding(0) var<uniform> residentFrame: ResidentFrame;
@group(1) @binding(1) var<storage, read> residentInstances: array<ResidentInstance>;
@group(2) @binding(0) var<storage, read> residentShape: array<f32>;
fn residentDepth(z: f32) -> f32 {
  let f = residentFrame;
  if (z <= f.split.x) { return f.range.x - f.range.y / z; }
  if (z >= f.split.y) { return f.range.z - f.range.w / z; }
  return f.split.z;
}
@vertex fn residentVertex(@builtin(vertex_index) id: u32, @builtin(instance_index) which: u32) -> Vertex {
  var out: Vertex;
  out.position = vec4f(2., 2., 2., 1.);
  out.color = vec3f(0.);
  out.tex = vec4f(0., 0., 0., -1.);
  out.at = vec2f(0.);
  out.edge = vec3f(0.);
  let inst = residentInstances[which];
  let face = id / 6u;
  let slot = id % 6u;
  let near = residentFrame.split.w;
  // The face's three corners, turned to the eye, and their colours.
  var p: array<vec3f, 3>;
  var c: array<vec3f, 3>;
  var uv: array<vec2f, 3>;
  // 🖼️ A skinned shape's faces each have seven more numbers after the last corner: the layer, and u, v for each corner.
  var worn = -1.;
  let skin = u32(inst.marks.w) * 18u + face * 7u;
  if (inst.marks.z > .5) { worn = residentShape[skin]; }
  for (var j = 0u; j < 3u; j++) {
    let k = (face * 3u + j) * 6u;
    let v = vec4f(residentShape[k], residentShape[k + 1u], residentShape[k + 2u], 1.);
    p[j] = vec3f(dot(inst.r0, v), dot(inst.r1, v), dot(inst.r2, v));
    c[j] = vec3f(residentShape[k + 3u], residentShape[k + 4u], residentShape[k + 5u]);
    if (worn >= 0. || worn == ${OCEAN_SURFACE}. || worn <= ${PETAL_SURFACE}.) { uv[j] = vec2f(residentShape[skin + 1u + j * 2u], residentShape[skin + 2u + j * 2u]); }
  }
  // What is left past the near plane (project.mjs put: each corner after where its edge from the one before crosses).
  var q: array<vec3f, 4>;
  var qc: array<vec3f, 4>;
  var quv: array<vec2f, 4>;
  var kept = 0u;
  for (var j = 0u; j < 3u; j++) {
    let prev = (j + 2u) % 3u;
    let inside = p[j].z >= near;
    if (inside != (p[prev].z >= near)) {
      let t = (near - p[prev].z) / (p[j].z - p[prev].z);
      q[kept] = vec3f(mix(p[prev].xy, p[j].xy, t), near);
      qc[kept] = mix(c[prev], c[j], t);
      quv[kept] = mix(uv[prev], uv[j], t);
      kept++;
    }
    if (inside) { q[kept] = p[j]; qc[kept] = c[j]; quv[kept] = uv[j]; kept++; }
  }
  // Which corners of what is left this vertex is: the fan's first triangle, or its second.
  let second = slot >= 3u;
  let corner = slot % 3u;
  if (kept < 3u || (second && kept < 4u)) { return out; }
  var ids = vec3u(0u, 1u, 2u);
  if (second) { ids = vec3u(0u, 2u, 3u); }
  var s: array<vec2f, 3>;
  var z: array<f32, 3>;
  for (var j = 0u; j < 3u; j++) {
    let a = q[ids[j]];
    z[j] = a.z;
    s[j] = a.xy * inst.lens.xy / a.z + inst.lens.zw;
  }
  var mine = s[corner];
  // 🪡 A sliver thinner than the frame's least is widened across its length about its own middle (project.mjs emit).
  let t0 = residentFrame.thin0;
  if (t0.x > .5) {
    let t1 = residentFrame.thin1;
    let t2 = residentFrame.thin2;
    let m = (s[0] + s[1] + s[2]) / 3.;
    let middle = t0.w > 0. && abs(m.x - t2.x) < t0.w && abs(m.y - t2.y) < t0.w;
    let px = select(t1.x, t1.z, middle);
    let py = select(t1.y, t1.w, middle);
    let least = t0.y;
    let x0 = (s[0].x - m.x) / px; let y0 = (s[0].y - m.y) / py;
    let x1 = (s[1].x - m.x) / px; let y1 = (s[1].y - m.y) / py;
    let x2 = (s[2].x - m.x) / px; let y2 = (s[2].y - m.y) / py;
    let e01 = (x1 - x0) * (x1 - x0) + (y1 - y0) * (y1 - y0);
    let e12 = (x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1);
    let e20 = (x0 - x2) * (x0 - x2) + (y0 - y2) * (y0 - y2);
    var span = e12;
    if (e01 > e12) { span = select(e20, e01, e01 > e20); } else { span = select(e20, e12, e12 > e20); }
    let twice = abs((x1 - x0) * (y2 - y0) - (x2 - x0) * (y1 - y0));
    var facing = false;
    if (span > least * least && twice * twice < least * least * span && twice > 1e-9 * span) {
      let kx = 1. / inst.lens.x; let ky = 1. / inst.lens.y; let ox = inst.lens.z; let oy = inst.lens.w;
      let X0 = (s[0].x - ox) * kx * z[0]; let Y0 = (s[0].y - oy) * ky * z[0];
      let X1 = (s[1].x - ox) * kx * z[1]; let Y1 = (s[1].y - oy) * ky * z[1];
      let X2 = (s[2].x - ox) * kx * z[2]; let Y2 = (s[2].y - oy) * ky * z[2];
      let u = vec3f(X1 - X0, Y1 - Y0, z[1] - z[0]);
      let v = vec3f(X2 - X0, Y2 - Y0, z[2] - z[0]);
      let n = cross(u, v);
      let sum = vec3f(X0 + X1 + X2, Y0 + Y1 + Y2, z[0] + z[1] + z[2]);
      let along = dot(n, sum);
      facing = along * along > t0.z * t0.z * dot(n, n) * dot(sum, sum);
    }
    if (facing) {
      let reach = sqrt(span);
      var e = vec2f(x2 - x1, y2 - y1);
      if (span == e01) { e = vec2f(x1 - x0, y1 - y0); } else if (span != e12) { e = vec2f(x0 - x2, y0 - y2); }
      e = e / reach;
      let grow = (least * reach) / twice - 1.;
      var own = vec2f(x2, y2);
      if (corner == 0u) { own = vec2f(x0, y0); } else if (corner == 1u) { own = vec2f(x1, y1); }
      let d = (own.y * e.x - own.x * e.y) * grow;
      mine = mine + vec2f(-e.y * d * px, e.x * d * py);
    }
  }
  var depth = residentDepth(z[corner]);
  if (inst.marks.z < -.5) { depth = 1. + inst.marks.z / 4194304.; } // (🌌 a layer of the sky: 1 - layer / 0x400000, as the page writes it)
  let colour = qc[ids[corner]];
  let w = 1. / max(1e-4, z[corner]);
  out.tex = vec4f(0., 0., w, worn);
  if (worn >= 0. || worn == ${OCEAN_SURFACE}. || worn <= ${PETAL_SURFACE}.) { out.tex = vec4f(quv[ids[corner]] * w, w, worn); }
  let bent = bendSea(mine, out.tex);
  out.wave = bent.z;
  out.position = vec4f((projectEye(bent.xy, w) - layer.detailCenter) * layer.zoom, depth * .5 + .5, 1.);
  // 🖼️ A textured face's blue is lifted by 8 and its place on the texture goes over its distance (project.mjs emit): u/z, v/z, 1/z, layer.
  out.color = vec3f(colour.r, colour.g + inst.marks.x, colour.b + inst.marks.y + select(0., 8., worn >= 0.));
  out.edge = vec3f(select(0., 1., corner == 0u), select(0., 1., corner == 1u), select(0., 1., corner == 2u));
  out.at = mine;
  return out;
}
`;
