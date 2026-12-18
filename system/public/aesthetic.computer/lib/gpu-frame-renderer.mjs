// Draws a gpu-frame.mjs buffer with WebGPU: every primitive tessellated to
// triangles with per-vertex colour on the CPU (fast, no allocations across
// frames), one vertex buffer, one pipeline, one draw. Then the CPU screen
// buffer, when the frame asks for it, composited on top as a texture so
// text and anything the GPU path does not draw still show. A frame may also
// carry an atlas (gpu-text.mjs): GLYPH ops are quads that sample it, tinted,
// in the same buffer and the same draw, so text keeps its place in the
// drawing order. Runs in bios on its own canvas, sized like the main canvas.
import { skyWGSL, skyGLSL } from "./gpu-sky.mjs";
import { readFrame } from "./gpu-frame.mjs";
import { sceneCamera, placeMesh, projectMesh, FaceList } from "./kidlisp-mesh.mjs";
import { splatsWebGPU, splatsWebGL } from "./gpu-splats.mjs";

const SEGMENTS = 24;                       // an oval's polygon
const FLOATS_PER_VERTEX = 9;               // x y z r g b a u v — z is depth: 0 for 2D (always in front), (0,1] for placed faces; u < 0 is plain colour, else a place in the atlas

// A frame's ops as triangles: positions in canvas pixels, colour, and a place
// in the atlas or the large image. Shared by the WebGPU and WebGL2 renderers.
function tessellator(canvas, size) {
  const splats = [];
  let vertices = new Float32Array(1 << 18), count = 0;
  const need = (n) => { if ((count + n) * FLOATS_PER_VERTEX > vertices.length) { const next = new Float32Array(Math.max(vertices.length * 2, (count + n) * FLOATS_PER_VERTEX)); next.set(vertices.subarray(0, count * FLOATS_PER_VERTEX)); vertices = next; } };
  const vert = (x, y, r, g, b, a, z = 0) => { let i = count * FLOATS_PER_VERTEX; vertices[i] = x; vertices[i + 1] = y; vertices[i + 2] = z; vertices[i + 3] = r / 255; vertices[i + 4] = g / 255; vertices[i + 5] = b / 255; vertices[i + 6] = a / 255; vertices[i + 7] = -1; vertices[i + 8] = -1; count++; };
  const triangle = (x1, y1, x2, y2, x3, y3, r, g, b, a, z = 0) => { need(3); vert(x1, y1, r, g, b, a, z); vert(x2, y2, r, g, b, a, z); vert(x3, y3, r, g, b, a, z); };
  const quad = (x1, y1, x2, y2, x3, y3, x4, y4, r, g, b, a) => { triangle(x1, y1, x2, y2, x3, y3, r, g, b, a); triangle(x1, y1, x3, y3, x4, y4, r, g, b, a); };
  const strokeLine = (x1, y1, x2, y2, th, r, g, b, a) => {
    // The software rasterizer paints pixel centres; a 1-px line here is a 1-px quad along the segment.
    const dx = x2 - x1, dy = y2 - y1, len = Math.hypot(dx, dy) || 1, w = Math.max(1, th) / 2;
    const nx = -dy / len * w, ny = dx / len * w;
    const ex = dx / len * 0.5, ey = dy / len * 0.5;    // extend half a pixel so endpoints are covered
    quad(x1 - ex + nx + 0.5, y1 - ey + ny + 0.5, x2 + ex + nx + 0.5, y2 + ey + ny + 0.5, x2 + ex - nx + 0.5, y2 + ey - ny + 0.5, x1 - ex - nx + 0.5, y1 - ey - ny + 0.5, r, g, b, a);
  };
  // Interpolate the world ray between the four screen corners.
  function skyQuad(yaw,pitch,focal,horizon,kind,palette) {
    if (!focal) return;
    const sy = Math.sin(yaw), cy = Math.cos(yaw), sp = Math.sin(pitch), cp = Math.cos(pitch);
    const w = canvas.width, h = canvas.height;
    const corner = (x,y) => {
      const right = (x-w/2)/focal, up = (horizon-y)/Math.abs(focal);
      const forward = cp-up*sp;
      vert(x,y,(forward*sy+right*cy)*255,(sp+up*cp)*255,(forward*cy-right*sy)*255,255,1);
      vertices[count*FLOATS_PER_VERTEX-2]=kind;
      vertices[count*FLOATS_PER_VERTEX-1]=palette;
    };
    need(6);
    corner(0,0); corner(w,0); corner(w,h); corner(0,0); corner(w,h); corner(0,h);
  }
  const visit = {
    clear: null,
    splats(offset,instances) { if (instances) splats.push({before:count,offset,instances}); },
    panorama(yaw,pitch,focal,horizon) { skyQuad(yaw,pitch,focal,horizon,-2,0); },
    sky(yaw,pitch,focal,horizon,palette,phase) { skyQuad(yaw,pitch,focal,horizon,-3-phase,palette); },
    line: strokeLine,
    box: (x, y, w, h, fill, r, g, b, a) => {
      if (w < 0) { x += w; w = -w; } if (h < 0) { y += h; h = -h; }
      if (fill) quad(x, y, x + w, y, x + w, y + h, x, y + h, r, g, b, a);
      else { strokeLine(x, y, x + w - 1, y, 1, r, g, b, a); strokeLine(x + w - 1, y, x + w - 1, y + h - 1, 1, r, g, b, a); strokeLine(x + w - 1, y + h - 1, x, y + h - 1, 1, r, g, b, a); strokeLine(x, y + h - 1, x, y, 1, r, g, b, a); }
    },
    oval: (cx, cy, rx, ry, fill, r, g, b, a) => {
      const n = Math.max(8, Math.min(64, Math.round(Math.max(rx, ry) * 2))) & ~1;
      cx += 0.5; cy += 0.5; rx += 0.5; ry += 0.5;
      if (fill) { need(n * 3); for (let k = 0; k < n; k++) { const t0 = (k / n) * Math.PI * 2, t1 = ((k + 1) / n) * Math.PI * 2; vert(cx, cy, r, g, b, a); vert(cx + Math.cos(t0) * rx, cy + Math.sin(t0) * ry, r, g, b, a); vert(cx + Math.cos(t1) * rx, cy + Math.sin(t1) * ry, r, g, b, a); } }
      else for (let k = 0; k < n; k++) { const t0 = (k / n) * Math.PI * 2, t1 = ((k + 1) / n) * Math.PI * 2; strokeLine(cx + Math.cos(t0) * rx - 0.5, cy + Math.sin(t0) * ry - 0.5, cx + Math.cos(t1) * rx - 0.5, cy + Math.sin(t1) * ry - 0.5, 1, r, g, b, a); }
    },
    tri: (x1, y1, x2, y2, x3, y3, fill, r, g, b, a) => {
      if (fill) triangle(x1 + 0.5, y1 + 0.5, x2 + 0.5, y2 + 0.5, x3 + 0.5, y3 + 0.5, r, g, b, a);
      else { strokeLine(x1, y1, x2, y2, 1, r, g, b, a); strokeLine(x2, y2, x3, y3, 1, r, g, b, a); strokeLine(x3, y3, x1, y1, 1, r, g, b, a); }
    },
    shape: (points, fill, r, g, b, a) => {
      const n = points.length >> 1;
      if (fill) { for (let k = 1; k < n - 1; k++) triangle(points[0] + 0.5, points[1] + 0.5, points[k * 2] + 0.5, points[k * 2 + 1] + 0.5, points[k * 2 + 2] + 0.5, points[k * 2 + 3] + 0.5, r, g, b, a); }
      else for (let k = 0; k < n; k++) { const j = (k + 1) % n; strokeLine(points[k * 2], points[k * 2 + 1], points[j * 2], points[j * 2 + 1], 1, r, g, b, a); }
    },
  };
  // A cell of the atlas as two triangles: positions in canvas pixels, uv in atlas texels.
  visit.glyph = (x, y, w, h, u, v, r, g, b, a) => {
    need(6);
    const x2 = x + w, y2 = y + h, u1 = u / size.atlas.w, v1 = v / size.atlas.h, u2 = (u + w) / size.atlas.w, v2 = (v + h) / size.atlas.h;
    const corner = (px, py, pu, pv) => { vert(px, py, r, g, b, a); const i = count * FLOATS_PER_VERTEX; vertices[i - 2] = pu; vertices[i - 1] = pv; };
    corner(x, y, u1, v1); corner(x2, y, u2, v1); corner(x2, y2, u2, v2);
    corner(x, y, u1, v1); corner(x2, y2, u2, v2); corner(x, y2, u1, v2);
  };
  // The texture stacks the painting and its preview. A filter can draw
  // just the preview and Done draws just the painting. Combine only an
  // adjacent pair at the same position, scale and crop, rounding as in paste.
  const base = { end: -1 };
  visit.big = (x, y, w, h, u, v, uw, uh, r, g, b, a) => {
    const half = size.big.h / 2;
    const pair = size.painting && base.end === count && base.x === x && base.y === y &&
      base.w === w && base.h === h && base.u === u && base.v + half === v &&
      base.uw === uw && base.uh === uh;
    base.end = -1;
    if (pair) {
      count -= 6;
      v = base.v;
    } else if (size.painting && v < half) {
      Object.assign(base, { end: count + 6, x, y, w, h, u, v, uw, uh });
    }
    need(6);
    const offset = pair ? (size.indexed ? 6 : 4) : 2;
    const x2 = x + w, y2 = y + h, u1 = offset + u / size.big.w, v1 = v / size.big.h, u2 = offset + (u + uw) / size.big.w, v2 = (v + uh) / size.big.h;
    const corner = (px, py, pu, pv) => { vert(px, py, r, g, b, a); const i = count * FLOATS_PER_VERTEX; vertices[i - 2] = pu; vertices[i - 1] = pv; };
    corner(x, y, u1, v1); corner(x2, y, u2, v1); corner(x2, y2, u2, v2);
    corner(x, y, u1, v1); corner(x2, y2, u2, v2); corner(x, y2, u1, v2);
  };
  visit.image = (x, y, w, h, u, v, uw, uh, r, g, b, a) => {
    need(6);
    const x2 = x + w, y2 = y + h, u1 = u / size.atlas.w, v1 = v / size.atlas.h, u2 = (u + uw) / size.atlas.w, v2 = (v + uh) / size.atlas.h;
    const corner = (px, py, pu, pv) => { vert(px, py, r, g, b, a); const i = count * FLOATS_PER_VERTEX; vertices[i - 2] = pu; vertices[i - 1] = pv; };
    corner(x, y, u1, v1); corner(x2, y, u2, v1); corner(x2, y2, u2, v2);
    corner(x, y, u1, v1); corner(x2, y2, u2, v2); corner(x, y2, u1, v2);
  };
  let clearColor = { r: 0, g: 0, b: 0, a: 1 };
  visit.clear = (r, g, b, a) => { base.end = -1; clearColor = { r: r / 255, g: g / 255, b: b / 255, a: 1 }; count = 0; splats.length = 0; };
  // The 3D layer: the projector (kidlisp-mesh.mjs) turns placed meshes into
  // triangles, far to near, through the same vertex buffer. The camera is in
  // canvas pixels; meshes come from the frame's table.
  let camera27 = null, meshes = null, placed = 0, sun = null;
  const faceList = new FaceList();   // every placed face of the frame, sorted once at the end
  visit.camera = (x, y, z, yaw, pitch, fov, near) => { camera27 = sceneCamera(x, y, z, yaw, pitch, fov, canvas.width, canvas.height, camera27 || new Float32Array(27), near || 1); if (sun) { camera27[24] = sun[0]; camera27[25] = sun[1]; camera27[26] = sun[2]; } };
  visit.light = (x, y, z) => { const l = Math.hypot(x, y, z) || 1; sun = [x / l, y / l, z / l]; if (camera27) { camera27[24] = sun[0]; camera27[25] = sun[1]; camera27[26] = sun[2]; } };
  visit.place = (id, x, y, z, yaw, pitch, roll, scale, a) => {
    const mesh = meshes?.get(id); if (!mesh || !camera27) return;
    placed += projectMesh(camera27, placeMesh(mesh, x, y, z, yaw, pitch, roll, scale), faceList, a);
  };

  return {
    splats,
    get vertices() { return vertices; },
    get clearColor() { return clearColor; },
    build(frame, meshTable) {
      splats.length = 0;
      count = 0; base.end = -1; clearColor = { r: 0, g: 0, b: 0, a: 1 }; placed = 0;
      if (meshTable) meshes = meshTable;
      faceList.reset();
      readFrame(frame, visit);
      // the face's depth (the Xbox's -1.4..1.4 range) into the depth buffer's (0, 1]; 2D stays at 0, in front
      faceList.flush((x1, y1, x2, y2, x3, y3, depth, r, g, b, alpha) => triangle(x1, y1, x2, y2, x3, y3, r, g, b, alpha, Math.min(1, Math.max(0.001, (depth + 1.5) / 3))));
      return count;
    },
  };
}

export async function createFrameRenderer(canvas) {
  // No WebGPU adapter (Electron on Linux, older browsers): the same frame through WebGL2.
  const wantGl = typeof window !== "undefined" && window.acGpuFrameBackend === "webgl2";
  let compatibility = false;
  let adapter = !wantGl && typeof navigator !== "undefined" && navigator.gpu ? await navigator.gpu.requestAdapter().catch(() => null) : null;
  if (!wantGl && (!adapter || adapter.info?.isFallbackAdapter)) {
    const compat = await navigator.gpu?.requestAdapter({featureLevel:"compatibility"}).catch(() => null);
    if (compat && !compat.info?.isFallbackAdapter) { adapter = compat; compatibility = true; }
  }
  if (!adapter || adapter.info?.isFallbackAdapter) return createGlFrameRenderer(canvas);
  const timestamps = adapter.features.has("timestamp-query");
  const device = await adapter.requestDevice({requiredFeatures:timestamps?["timestamp-query"]:[]});
  const context = canvas.getContext("webgpu");
  if (!context) return null;
  const format = navigator.gpu.getPreferredCanvasFormat();
  let configured = { w: 0, h: 0 };
  const configure = () => {
    if (canvas.width === configured.w && canvas.height === configured.h) return;
    if (!canvas.width || !canvas.height) return;
    context.configure({ device, format, alphaMode: "opaque" });
    configured = { w: canvas.width, h: canvas.height };
  };
  const shader = device.createShaderModule({ code: `
    struct U { resolution: vec2f, _pad: vec2f }
    @group(0) @binding(0) var<uniform> u: U;
    @group(0) @binding(1) var s: sampler;
    @group(0) @binding(2) var atlas: texture_2d<f32>;
    @group(0) @binding(3) var big: texture_2d<f32>;
    struct VSOut { @builtin(position) pos: vec4f, @location(0) color: vec4f, @location(1) uv: vec2f }
    @vertex fn vs(@location(0) p: vec3f, @location(1) c: vec4f, @location(2) uv: vec2f) -> VSOut {
      var o: VSOut;
      o.pos = vec4f(p.x / u.resolution.x * 2.0 - 1.0, 1.0 - p.y / u.resolution.y * 2.0, p.z, 1.0);
      o.color = vec4f(c.rgb * c.a, c.a);   // premultiplied for the blend below
      o.uv = uv;
      return o;
    }
    ${skyWGSL}
    @fragment fn fs(@location(0) c: vec4f, @location(1) uv: vec2f) -> @location(0) vec4f {
      if (uv.x <= -3.0) { return vec4f(skyField(normalize(c.rgb),uv.y,-3.0-uv.x,1.2/min(u.resolution.x,u.resolution.y)),1.0); }
      if (uv.x < -1.5) {
        let ray = normalize(c.rgb);
        let lon = atan2(ray.x, ray.z) * 0.159154943 + 0.5;
        let lat = 0.5 - asin(clamp(ray.y, -1.0, 1.0)) * 0.318309886;
        return textureSampleLevel(big, s, vec2f(fract(lon), lat), 0.0);
      }
      if (uv.x < 0.0) { return c; }
      if (uv.x >= 4.0) {
        let indexed = uv.x >= 6.0;
        let pos = uv - vec2f(select(4.0, 6.0, indexed), 0.0);
        let base = textureSampleLevel(big, s, pos, 0.0);
        var ink = textureSampleLevel(big, s, pos + vec2f(0.0, 0.5), 0.0);
        if (indexed) {
          let id = i32(dot(round(ink.rgb * 255.0), vec3f(1.0, 256.0, 65536.0)));
          let size = vec2i(textureDimensions(atlas));
          let at = size - vec2i(1) - vec2i(id % size.x, id / size.x);
          ink = textureLoad(atlas, at, 0);
        }
        if (base.a == 1.0 && ink.a > 0.0) {
          let alpha = (round(ink.a * 255.0) + 1.0) / 256.0;
          let rgb = mix(round(base.rgb * 255.0), round(ink.rgb * 255.0), alpha);
          return vec4f(floor(rgb) / 255.0, 1.0);
        }
        return vec4f(ink.rgb, 1.0) * ink.a + vec4f(base.rgb, 1.0) * base.a * (1.0 - ink.a);
      }
      if (uv.x >= 2.0) {
        let l = textureSampleLevel(big, s, uv - vec2f(2.0, 0.0), 0.0);
        return vec4f(c.rgb * l.rgb, c.a) * l.a;
      }
      let t = textureSampleLevel(atlas, s, uv, 0.0);
      return vec4f(c.rgb * t.rgb, c.a) * t.a;   // the atlas cell, tinted
    }
  ` });
  const blend = { color: { srcFactor: "one", dstFactor: "one-minus-src-alpha", operation: "add" }, alpha: { srcFactor: "one", dstFactor: "one-minus-src-alpha", operation: "add" } };
  const depthStencil = { format: "depth24plus", depthWriteEnabled: true, depthCompare: "less-equal" };
  const pipeline = device.createRenderPipeline({ layout: "auto", vertex: { module: shader, entryPoint: "vs", buffers: [{ arrayStride: FLOATS_PER_VERTEX * 4, attributes: [{ shaderLocation: 0, offset: 0, format: "float32x3" }, { shaderLocation: 1, offset: 12, format: "float32x4" }, { shaderLocation: 2, offset: 28, format: "float32x2" }] }] }, fragment: { module: shader, entryPoint: "fs", targets: [{ format, blend }] }, primitive: { topology: "triangle-list" }, depthStencil });
  let depthTexture = null, depthSize = { w: 0, h: 0 };
  const depthView = () => { if (!depthTexture || depthSize.w !== canvas.width || depthSize.h !== canvas.height) { depthTexture?.destroy(); depthTexture = device.createTexture({ size: [canvas.width, canvas.height], format: "depth24plus", usage: GPUTextureUsage.RENDER_ATTACHMENT }); depthSize = { w: canvas.width, h: canvas.height }; } return depthTexture.createView(); };
  const uniform = device.createBuffer({ size: 16, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST });
  // The atlas GLYPH ops sample: one white texel until a frame brings its own.
  const sampler = device.createSampler({ magFilter: "nearest", minFilter: "nearest" });
  let atlasTexture = null, atlasSource = null, bindGroup = null;
  const size = { atlas: { w: 1, h: 1 }, big: { w: 1, h: 1 } }, tess = tessellator(canvas, size);
  let bigTexture = null, bigSource = null;
  const bind = () => { if (atlasTexture && bigTexture) bindGroup = device.createBindGroup({ layout: pipeline.getBindGroupLayout(0), entries: [{ binding: 0, resource: { buffer: uniform } }, { binding: 1, resource: sampler }, { binding: 2, resource: atlasTexture.createView() }, { binding: 3, resource: bigTexture.createView() }] }); };
  const setBig = (pixels, w, h, patch) => {
    if (!bigTexture || size.big.w !== w || size.big.h !== h) {
      if (patch) throw new Error("Missing painting texture");
      bigTexture?.destroy();
      bigTexture = device.createTexture({ size: [w, h], format: "rgba8unorm", usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST });
      size.big = { w, h };
      bind();
    }
    const { x, y, width, height } = patch ?? { x: 0, y: 0, width: w, height: h };
    device.queue.writeTexture({ texture: bigTexture, origin: [x, y] }, pixels, { bytesPerRow: width * 4 }, [width, height]);
    if (patch?.secondY !== undefined) {
      device.queue.writeTexture({ texture: bigTexture, origin: [x, patch.secondY] }, pixels,
        { offset: width * height * 4, bytesPerRow: width * 4 }, [width, height]);
    }
  };
  const setAtlas = (pixels, w, h) => {
    if (!atlasTexture || size.atlas.w !== w || size.atlas.h !== h) {
      atlasTexture?.destroy();
      atlasTexture = device.createTexture({ size: [w, h], format: "rgba8unorm", usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST });
      size.atlas = { w, h };
      bind();
    }
    device.queue.writeTexture({ texture: atlasTexture }, pixels, { bytesPerRow: w * 4 }, [w, h]);
  };
  setAtlas(new Uint8Array([255, 255, 255, 255]), 1, 1);
  setBig(new Uint8Array([255, 255, 255, 255]), 1, 1);
  // The overlay: the CPU buffer as a texture over the scene.
  const overlayShader = device.createShaderModule({ code: `
    @group(0) @binding(0) var s: sampler;
    @group(0) @binding(1) var t: texture_2d<f32>;
    struct VSOut { @builtin(position) pos: vec4f, @location(0) uv: vec2f }
    @vertex fn vs(@builtin(vertex_index) i: u32) -> VSOut {
      var p = array<vec2f, 6>(vec2f(-1,-1), vec2f(1,-1), vec2f(-1,1), vec2f(-1,1), vec2f(1,-1), vec2f(1,1));
      var o: VSOut; o.pos = vec4f(p[i], 0.0, 1.0); o.uv = vec2f((p[i].x + 1.0) * 0.5, 1.0 - (p[i].y + 1.0) * 0.5); return o;
    }
    @fragment fn fs(@location(0) uv: vec2f) -> @location(0) vec4f { let c = textureSample(t, s, uv); return vec4f(c.rgb * c.a, c.a); }
  ` });
  const overlayPipeline = device.createRenderPipeline({ layout: "auto", vertex: { module: overlayShader, entryPoint: "vs" }, fragment: { module: overlayShader, entryPoint: "fs", targets: [{ format, blend }] }, primitive: { topology: "triangle-list" }, depthStencil: { format: "depth24plus", depthWriteEnabled: false, depthCompare: "always" } });
  let overlayTexture = null, overlayBind = null, overlaySize = { w: 0, h: 0 };

  let vertexBuffer = null, vertexCapacity = 0;
  let clouds = null;
  // Sample asynchronously only while a caller is showing timings. One pair
  // of timestamps and one staging buffer suffice, even when readback is slow.
  let queries, resolved, readback, timingPending=false, nextTiming=0;
  return {
    device,
    backend: "webgpu",
    software: adapter.info?.isFallbackAdapter ?? adapter.isFallbackAdapter ?? false,
    // overlay: {pixels, width, height} of the CPU buffer, or null.
    // meshTable: the frame builder's mesh map, for PLACE ops.
    // atlas: {pixels, width, height} for GLYPH ops, uploaded when it is a new object.
    render(frame, overlay, meshTable, atlas, big, reportTime) {
      configure();
      if (!configured.w) return;
      if (atlas?.pixels && atlas !== atlasSource) { atlasSource = atlas; setAtlas(atlas.pixels, atlas.width, atlas.height); }
      if (big?.pixels && big !== bigSource) { bigSource = big; setBig(big.pixels, big.width, big.height, big.patch); }
      size.painting = !!bigSource?.painting;
      size.indexed = !!bigSource?.indexed;
      const count = tess.build(frame, meshTable), vertices = tess.vertices, clearColor = tess.clearColor;
      const bytes = count * FLOATS_PER_VERTEX * 4;
      if (tess.splats.length) {
        clouds ??= splatsWebGPU(device,format,blend,uniform,compatibility);
        clouds.upload(frame,tess.splats);
      }
      if (bytes > vertexCapacity) { vertexBuffer?.destroy(); vertexCapacity = Math.max(bytes, 1 << 16); vertexBuffer = device.createBuffer({ size: vertexCapacity, usage: GPUBufferUsage.VERTEX | GPUBufferUsage.COPY_DST }); }
      if (bytes) device.queue.writeBuffer(vertexBuffer, 0, vertices.buffer, 0, bytes);
      device.queue.writeBuffer(uniform, 0, new Float32Array([canvas.width, canvas.height, 0, 0]));
      let drawOverlay = false;
      if (overlay?.pixels && overlay.width && overlay.height) {
        if (!overlayTexture || overlaySize.w !== overlay.width || overlaySize.h !== overlay.height) {
          overlayTexture?.destroy();
          overlayTexture = device.createTexture({ size: [overlay.width, overlay.height], format: "rgba8unorm", usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST });
          overlayBind = device.createBindGroup({ layout: overlayPipeline.getBindGroupLayout(0), entries: [{ binding: 0, resource: sampler }, { binding: 1, resource: overlayTexture.createView() }] });
          overlaySize = { w: overlay.width, h: overlay.height };
        }
        device.queue.writeTexture({ texture: overlayTexture }, overlay.pixels, { bytesPerRow: overlay.width * 4 }, [overlay.width, overlay.height]);
        drawOverlay = true;
      }
      const sampleTime = reportTime && !timingPending ? performance.now() : 0;
      const measure = !!sampleTime && sampleTime>=nextTiming;
      if (measure && timestamps && !queries) {
        queries=device.createQuerySet({type:"timestamp",count:2});
        resolved=device.createBuffer({size:16,usage:GPUBufferUsage.QUERY_RESOLVE|GPUBufferUsage.COPY_SRC});
        readback=device.createBuffer({size:16,usage:GPUBufferUsage.COPY_DST|GPUBufferUsage.MAP_READ});
      }
      const encoder = device.createCommandEncoder();
      const pass = encoder.beginRenderPass({ colorAttachments: [{ view: context.getCurrentTexture().createView(), loadOp: "clear", storeOp: "store", clearValue: clearColor }], depthStencilAttachment: { view: depthView(), depthClearValue: 1, depthLoadOp: "clear", depthStoreOp: "store" },
        ...(measure && timestamps ? {timestampWrites:{querySet:queries,beginningOfPassWriteIndex:0,endOfPassWriteIndex:1}} : {}) });
      const sceneDraw = (start,end) => {
        if (end<=start) return;
        pass.setPipeline(pipeline); pass.setBindGroup(0,bindGroup); pass.setVertexBuffer(0,vertexBuffer,0,bytes); pass.draw(end-start,1,start);
      };
      let start = 0;
      for (const batch of tess.splats) { sceneDraw(start,batch.before); clouds.draw(pass,batch); start=batch.before; }
      sceneDraw(start,count);
      if (drawOverlay) { pass.setPipeline(overlayPipeline); pass.setBindGroup(0, overlayBind); pass.draw(6); }
      pass.end();
      if (measure && timestamps) {
        encoder.resolveQuerySet(queries,0,2,resolved,0); encoder.copyBufferToBuffer(resolved,0,readback,0,16);
      }
      device.queue.submit([encoder.finish()]);
      if (measure) {
        timingPending=true; nextTiming=sampleTime+500;
        const frameStats = { width: canvas.width, height: canvas.height, vertexBytes: bytes };
        const result=timestamps ? readback.mapAsync(GPUMapMode.READ).then(()=>{
          const times=new BigUint64Array(readback.getMappedRange());
          const ms=Number(times[1]-times[0])/1e6;
          readback.unmap(); if (ms>=0) reportTime("GPU", ms, frameStats);
        }) : device.queue.onSubmittedWorkDone().then(()=>reportTime("Queue", performance.now() - sampleTime, frameStats));
        result.catch(()=>{}).finally(()=>{ timingPending=false; });
      }
      return count;
    },
    destroy() { queries?.destroy(); resolved?.destroy(); readback?.destroy(); clouds?.destroy(); vertexBuffer?.destroy(); overlayTexture?.destroy(); atlasTexture?.destroy(); bigTexture?.destroy(); depthTexture?.destroy(); device.destroy?.(); },
  };
}

// The same frame through WebGL2, for a browser with no WebGPU adapter.
function createGlFrameRenderer(canvas) {
  const gl = canvas.getContext("webgl2", { alpha: false, antialias: false, depth: true, premultipliedAlpha: true });
  if (!gl) return null;
  const program = (vs, fs) => {
    const p = gl.createProgram();
    for (const [type, source] of [[gl.VERTEX_SHADER, vs], [gl.FRAGMENT_SHADER, fs]]) {
      const s = gl.createShader(type); gl.shaderSource(s, source); gl.compileShader(s);
      if (!gl.getShaderParameter(s, gl.COMPILE_STATUS)) throw new Error(gl.getShaderInfoLog(s));
      gl.attachShader(p, s);
    }
    gl.linkProgram(p);
    if (!gl.getProgramParameter(p, gl.LINK_STATUS)) throw new Error(gl.getProgramInfoLog(p));
    return p;
  };
  const scene = program(`#version 300 es
    layout(location = 0) in vec3 p; layout(location = 1) in vec4 c; layout(location = 2) in vec2 uv;
    uniform vec2 resolution; out vec4 color; out vec2 at;
    void main() {
      gl_Position = vec4(p.x / resolution.x * 2.0 - 1.0, 1.0 - p.y / resolution.y * 2.0, p.z * 2.0 - 1.0, 1.0);
      color = vec4(c.rgb * c.a, c.a); at = uv;   // premultiplied for the blend below
    }`, `#version 300 es
    precision highp float;
    precision highp int;
    uniform vec2 resolution; uniform sampler2D atlas; uniform sampler2D big; in vec4 color; in vec2 at; out vec4 o;
    ${skyGLSL}
    void main() {
      if (at.x <= -3.0) { o=vec4(skyField(normalize(color.rgb),at.y,-3.0-at.x,1.2/min(resolution.x,resolution.y)),1.0); return; }
      if (at.x < -1.5) {
        vec3 ray = normalize(color.rgb);
        float lon = atan(ray.x, ray.z) * 0.159154943 + 0.5;
        float lat = 0.5 - asin(clamp(ray.y, -1.0, 1.0)) * 0.318309886;
        o = texture(big, vec2(fract(lon), lat)); return;
      }
      if (at.x < 0.0) { o = color; return; }
      if (at.x >= 4.0) {
        bool indexed = at.x >= 6.0;
        vec2 pos = at - vec2(indexed ? 6.0 : 4.0, 0.0);
        vec4 base = texture(big, pos);
        vec4 ink = texture(big, pos + vec2(0.0, 0.5));
        if (indexed) {
          int id = int(dot(round(ink.rgb * 255.0), vec3(1.0, 256.0, 65536.0)));
          ivec2 size = textureSize(atlas, 0);
          ivec2 uv = size - ivec2(1) - ivec2(id % size.x, id / size.x);
          ink = texelFetch(atlas, uv, 0);
        }
        if (base.a == 1.0 && ink.a > 0.0) {
          float alpha = (round(ink.a * 255.0) + 1.0) / 256.0;
          vec3 rgb = mix(round(base.rgb * 255.0), round(ink.rgb * 255.0), alpha);
          o = vec4(floor(rgb) / 255.0, 1.0);
        } else {
          o = vec4(ink.rgb, 1.0) * ink.a + vec4(base.rgb, 1.0) * base.a * (1.0 - ink.a);
        }
        return;
      }
      vec4 t = at.x >= 2.0 ? texture(big, at - vec2(2.0, 0.0)) : texture(atlas, at);   // u >= 2: the large image
      o = vec4(color.rgb * t.rgb, color.a) * t.a;
    }`);
  const over = program(`#version 300 es
    out vec2 at;
    void main() {
      vec2 p = vec2[6](vec2(-1, -1), vec2(1, -1), vec2(-1, 1), vec2(-1, 1), vec2(1, -1), vec2(1, 1))[gl_VertexID];
      gl_Position = vec4(p, 0.0, 1.0); at = vec2((p.x + 1.0) * 0.5, 1.0 - (p.y + 1.0) * 0.5);
    }`, `#version 300 es
    precision highp float;
    uniform sampler2D t; in vec2 at; out vec4 o;
    void main() { vec4 c = texture(t, at); o = vec4(c.rgb * c.a, c.a); }`);
  const resolution = gl.getUniformLocation(scene, "resolution");
  gl.useProgram(scene); gl.uniform1i(gl.getUniformLocation(scene, "atlas"), 0); gl.uniform1i(gl.getUniformLocation(scene, "big"), 1);
  gl.useProgram(over); gl.uniform1i(gl.getUniformLocation(over, "t"), 2);
  const vao = gl.createVertexArray(), emptyVao = gl.createVertexArray(), buffer = gl.createBuffer();
  gl.bindVertexArray(vao); gl.bindBuffer(gl.ARRAY_BUFFER, buffer);
  const stride = FLOATS_PER_VERTEX * 4;
  gl.enableVertexAttribArray(0); gl.vertexAttribPointer(0, 3, gl.FLOAT, false, stride, 0);
  gl.enableVertexAttribArray(1); gl.vertexAttribPointer(1, 4, gl.FLOAT, false, stride, 12);
  gl.enableVertexAttribArray(2); gl.vertexAttribPointer(2, 2, gl.FLOAT, false, stride, 28);
  gl.bindVertexArray(null);
  gl.pixelStorei(gl.UNPACK_ALIGNMENT, 1);
  const texture = (unit) => {
    const t = gl.createTexture(); gl.activeTexture(gl.TEXTURE0 + unit); gl.bindTexture(gl.TEXTURE_2D, t);
    for (const [k, v] of [[gl.TEXTURE_MIN_FILTER, gl.NEAREST], [gl.TEXTURE_MAG_FILTER, gl.NEAREST], [gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE], [gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE]]) gl.texParameteri(gl.TEXTURE_2D, k, v);
    return t;
  };
  const textures = [texture(0), texture(1), texture(2)];
  const upload = (unit, pixels, w, h) => {
    gl.activeTexture(gl.TEXTURE0 + unit); gl.bindTexture(gl.TEXTURE_2D, textures[unit]);
    gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, w, h, 0, gl.RGBA, gl.UNSIGNED_BYTE, new Uint8Array(pixels.buffer, pixels.byteOffset, w * h * 4));
  };
  const size = { atlas: { w: 1, h: 1 }, big: { w: 1, h: 1 } }, tess = tessellator(canvas, size);
  const white = new Uint8Array([255, 255, 255, 255]);
  upload(0, white, 1, 1); upload(1, white, 1, 1);
  let atlasSource = null, bigSource = null, capacity = 0;
  let clouds = null;
  const lost = new Promise((resolve) => canvas.addEventListener("webglcontextlost", (e) => { e.preventDefault(); resolve(); }, { once: true }));
  return {
    device: { lost },
    backend: "webgl2",
    render(frame, overlay, meshTable, atlas, big) {
      if (!canvas.width || !canvas.height) return;
      if (atlas?.pixels && atlas !== atlasSource) { atlasSource = atlas; upload(0, atlas.pixels, atlas.width, atlas.height); size.atlas = { w: atlas.width, h: atlas.height }; }
      if (big?.pixels && big !== bigSource) {
        bigSource = big;
        if (size.big.w === big.width && size.big.h === big.height) {
          const { x, y, width, height } = big.patch ?? { x: 0, y: 0, width: big.width, height: big.height };
          gl.activeTexture(gl.TEXTURE1);
          gl.bindTexture(gl.TEXTURE_2D, textures[1]);
          gl.texSubImage2D(gl.TEXTURE_2D, 0, x, y, width, height, gl.RGBA, gl.UNSIGNED_BYTE, big.pixels);
          if (big.patch?.secondY !== undefined) {
            gl.texSubImage2D(gl.TEXTURE_2D, 0, x, big.patch.secondY, width, height,
              gl.RGBA, gl.UNSIGNED_BYTE, big.pixels.subarray(width * height * 4));
          }
        } else {
          if (big.patch) throw new Error("Missing painting texture");
          upload(1, big.pixels, big.width, big.height);
          size.big = { w: big.width, h: big.height };
        }
      }
      size.painting = !!bigSource?.painting;
      size.indexed = !!bigSource?.indexed;
      const count = tess.build(frame, meshTable), vertices = tess.vertices, clear = tess.clearColor;
      gl.viewport(0, 0, canvas.width, canvas.height);
      gl.clearColor(clear.r, clear.g, clear.b, 1); gl.clearDepth(1);
      gl.depthMask(true); gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);
      gl.enable(gl.BLEND); gl.blendFunc(gl.ONE, gl.ONE_MINUS_SRC_ALPHA);
      gl.enable(gl.DEPTH_TEST); gl.depthFunc(gl.LEQUAL);
      if (tess.splats.length) {
        clouds ??= splatsWebGL(gl,program);
        clouds.upload(frame,tess.splats);
      }
      if (count) {
        gl.bindVertexArray(vao); gl.bindBuffer(gl.ARRAY_BUFFER, buffer);
        const floats = count * FLOATS_PER_VERTEX;
        if (floats > capacity) { capacity = Math.max(floats, 1 << 16); gl.bufferData(gl.ARRAY_BUFFER, capacity * 4, gl.DYNAMIC_DRAW); }
        gl.bufferSubData(gl.ARRAY_BUFFER, 0, vertices, 0, floats);
      }
      const sceneDraw = (start,end) => {
        if (end<=start) return;
        gl.depthMask(true); gl.useProgram(scene); gl.uniform2f(resolution,canvas.width,canvas.height);
        gl.bindVertexArray(vao); gl.drawArrays(gl.TRIANGLES,start,end-start);
      };
      let start=0;
      for (const batch of tess.splats) { sceneDraw(start,batch.before); clouds.draw(canvas,batch); start=batch.before; }
      sceneDraw(start,count);
      if (overlay?.pixels && overlay.width && overlay.height) {
        upload(2, overlay.pixels, overlay.width, overlay.height);
        gl.disable(gl.DEPTH_TEST); gl.useProgram(over); gl.bindVertexArray(emptyVao); gl.drawArrays(gl.TRIANGLES, 0, 6);
      }
      gl.bindVertexArray(null);
      return count;
    },
    destroy() { gl.getExtension("WEBGL_lose_context")?.loseContext(); },
  };
}
