import { form } from "./geometry.mjs";
import { sky, print, enamel, enamelVertex, quad } from "./shaders.mjs";
import { openAt, inside, closeAt, outside, ease, fps } from "./score.mjs";
import { flight, vanishing } from "./flight.mjs";
import { paper, paintTap, title } from "./paper.mjs";

function program(gl, v, f) {
  const p = gl.createProgram();
  for (const [source, stage] of [[v, gl.VERTEX_SHADER], [f, gl.FRAGMENT_SHADER]]) {
    const shader = gl.createShader(stage);
    gl.shaderSource(shader, source);
    gl.compileShader(shader);
    if (!gl.getShaderParameter(shader, gl.COMPILE_STATUS)) throw Error(gl.getShaderInfoLog(shader));
    gl.attachShader(p, shader);
    gl.deleteShader(shader);
  }
  gl.linkProgram(p);
  if (!gl.getProgramParameter(p, gl.LINK_STATUS)) throw Error(gl.getProgramInfoLog(p));
  const uniform = {};
  for (let i = 0; i < gl.getProgramParameter(p, gl.ACTIVE_UNIFORMS); i++) {
    const { name } = gl.getActiveUniform(p, i);
    uniform[name] = gl.getUniformLocation(p, name);
  }
  return { p, ...uniform };
}

function mesh(gl, name) {
  const { vertices, indices } = form(name);
  const vao = gl.createVertexArray();
  gl.bindVertexArray(vao);
  function buffer(target, data) {
    const buf = gl.createBuffer();
    gl.bindBuffer(target, buf);
    gl.bufferData(target, data, gl.STATIC_DRAW);
    return buf;
  }
  const attributes = buffer(gl.ARRAY_BUFFER, vertices);
  const elements = buffer(gl.ELEMENT_ARRAY_BUFFER, indices);
  for (let i = 0; i < 3; i++) {
    gl.enableVertexAttribArray(i);
    gl.vertexAttribPointer(i, i === 2 ? 2 : 3, gl.FLOAT, false, 32, 12 * i);
  }
  gl.bindVertexArray(null);
  return { vao, count: indices.length, attributes, elements };
}

function lens(canvas, gl) {
  const shaders = [program(gl, quad, sky), program(gl, enamelVertex, enamel), program(gl, quad, print)];
  const [stars, actors, paper] = shaders;
  const meshes = new Map();
  const texture = gl.createTexture();
  gl.bindTexture(gl.TEXTURE_2D, texture);
  for (const wrap of [gl.TEXTURE_WRAP_S, gl.TEXTURE_WRAP_T]) gl.texParameteri(gl.TEXTURE_2D, wrap, gl.CLAMP_TO_EDGE);
  for (const filter of [gl.TEXTURE_MIN_FILTER, gl.TEXTURE_MAG_FILTER]) gl.texParameteri(gl.TEXTURE_2D, filter, gl.LINEAR);
  gl.pixelStorei(gl.UNPACK_FLIP_Y_WEBGL, true);

  function paint(name, model, color, kind = 0) {
    if (!meshes.has(name)) meshes.set(name, mesh(gl, name));
    const object = meshes.get(name);
    gl.uniformMatrix4fv(actors.model, false, model);
    gl.uniform3f(actors.pigment, (color >> 16) / 255, ((color >> 8) & 255) / 255, (color & 255) / 255);
    gl.uniform1i(actors.material, kind);
    gl.bindVertexArray(object.vao);
    gl.drawElements(gl.TRIANGLES, object.count, gl.UNSIGNED_SHORT, 0);
  }

  function project(ctx, frame, show) {
    const { width: w, height: h } = ctx.canvas;
    if (canvas.width !== w || canvas.height !== h) {
      canvas.width = w;
      canvas.height = h;
    }
    gl.viewport(0, 0, w, h);
    const inSpace = frame > openAt && frame < outside;
    gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);
    if (inSpace) {
      const seconds = (frame - openAt) / fps;
      gl.useProgram(stars.p);
      gl.uniform2f(stars.size, w, h);
      gl.uniform2f(stars.focus, ...vanishing(seconds));
      gl.uniform1f(stars.clock, seconds);
      gl.drawArrays(gl.TRIANGLES, 0, 3);
      gl.enable(gl.DEPTH_TEST);
      gl.useProgram(actors.p);
      gl.uniform1f(actors.clock, seconds);
      const s = Math.min(w, h) * 2.46;
      gl.uniform2f(actors.scale, s / w, s / h);
      flight(paint, seconds, show);
      gl.bindVertexArray(null);
      gl.disable(gl.DEPTH_TEST);
    }
    if (frame < inside || frame > closeAt) {
      gl.useProgram(paper.p);
      gl.bindTexture(gl.TEXTURE_2D, texture);
      gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, gl.RGBA, gl.UNSIGNED_BYTE, ctx.canvas);
      gl.uniform1i(paper.sheet, 0);
      gl.uniform2f(paper.size, w, h);
      gl.uniform1f(paper.clock, frame / fps);
      const d = ease(frame, openAt, inside) - ease(frame, closeAt, outside);
      gl.uniform2f(paper.gate, (frame < inside ? .29 : -.14) * (1 - d), -.036);
      gl.uniform1f(paper.opening, d * 0.69 * Math.hypot(w,h) / Math.min(w,h));
      gl.drawArrays(gl.TRIANGLES, 0, 3);
    }
    ctx.save();
    ctx.resetTransform();
    ctx.drawImage(canvas, 0, 0);
    ctx.restore();
  }
  function dispose() {
    for (const m of meshes.values()) {
      gl.deleteBuffer(m.attributes);
      gl.deleteBuffer(m.elements);
      gl.deleteVertexArray(m.vao);
    }
    gl.deleteTexture(texture);
    for (const shader of shaders) gl.deleteProgram(shader.p);
  }
  return { project, dispose };
}

export function projector(lines, { strict = false, flat = false } = {}) {
  const canvas = typeof OffscreenCanvas !== "undefined" ? new OffscreenCanvas(1, 1)
    : typeof document !== "undefined" && document.createElement("canvas");
  const gl = !flat && canvas && canvas.getContext("webgl2", { antialias: true, alpha: false, depth: true });
  let gpu;
  function create() {
    if (gl) gpu = lens(canvas, gl);
    else if (strict) throw Error("WebGL 2 is required for the master");
  }
  function restore() {
    try { create(); }
    catch (error) {
      if (strict) throw error;
      console.warn("Fetch! Using the drawn chase", error.message);
    }
  }
  restore();
  canvas?.addEventListener?.("webglcontextlost", e => { e.preventDefault(); gpu = null; });
  canvas?.addEventListener?.("webglcontextrestored", restore);
  return {
    draw(ctx, f, show = {}) {
      if (strict && (!gpu || gl.isContextLost())) throw Error("The projection context was lost");
      if (show.poster && gpu) {
        gpu.project(ctx, 315, show);
        title(ctx, show.poster);
        return;
      }
      if (f < inside || f > closeAt || !gpu) paper(ctx, f, lines, show, !gpu);
      gpu?.project(ctx, f, show);
      paintTap(ctx, f, show.tap);
    },
    get webgl() { return Boolean(gpu); },
    dispose() {
      gpu?.dispose();
      canvas?.removeEventListener?.("webglcontextrestored", restore);
      gpu = null;
    },
  };
}
