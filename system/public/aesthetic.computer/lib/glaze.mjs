// ✨ Glaze 2022.02.06.15.09
// This creates a nice webgl2 rendering layer
// over the scaled software rasterizer.

// TODO: Rename the pipeline stages from frag->compute->display to something
//       that makes the most sense for @mxsage.

// TODO: Change `setCustomUniforms` to `setCustomFragUniforms` after renaming
//       frag to something else.

const { keys } = Object;

import glazes from "./glazes/uniforms.js";
import { createShader, createProgram, preloadShaders } from "./gl.mjs";
import { pathEnd, wrapNotArray } from "./helpers.mjs";

class Glaze {
  w;
  h;
  rect;

  loaded = false;
  shadersLoaded = false;
  compact = false;
  uniformNames;
  frag;
  type;

  #uniforms;
  #dynamicUniforms = {}; // Store dynamic uniform overrides

  #changedUniforms = new Set();

  get usesDefaultUniforms() { return this.#changedUniforms.size === 0; }

  get specializedFragment() {
    if (this.type !== "prompt") return this.frag;
    return this.frag.replace("#version 300 es", "#version 300 es\n#define LIGHT_PRECISION mediump").replace(/uniform int (fogIterations|shadowIterations);/g,
      (_, name) => `const int ${name} = ${this.#uniforms[`1i:${name}`]};`);
  }

  constructor(type = "prompt", w, h, rect) {
    this.w = w;
    this.h = h;
    this.rect = rect;
    this.type = type;
    this.#uniforms = glazes[type];
    this.uniformNames = keys(this.#uniforms).map((id) => id.split(":")[1]);
  }

  async load(callback) {
    // Before any glaze loads, make sure that the passthrough shader is loaded.
    // TODO: Technically this should load with the other shaders in parallel,
    //       and it would be faster.
    const names = [
      `./glazes/${this.type}/${this.type}-frag`,
      `./glazes/${this.type}/${this.type}-compute`,
      `./glazes/${this.type}/${this.type}-display`,
      `./glazes/passthrough-vert`,
    ];
    const shaders = await preloadShaders(names);
    this.frag = shaders[pathEnd(names[0])];
    this.compute = shaders[pathEnd(names[1])];
    this.display = shaders[pathEnd(names[2])];
    passthrough = shaders["passthrough-vert"];
    this.shadersLoaded = true;
    callback();
  }

  // Set or update dynamic uniform overrides
  setDynamicUniform(uniformIdentifier, value) {
    this.#dynamicUniforms[uniformIdentifier] = value;
    const original = this.#uniforms[uniformIdentifier];
    const unchanged = Array.isArray(original)
      ? Array.isArray(value) && value.length === original.length && value.every((v, i) => v === original[i])
      : value === original;
    if (unchanged) this.#changedUniforms.delete(uniformIdentifier);
    else this.#changedUniforms.add(uniformIdentifier);
  }

  // Export a list of clean uniform names... everything after the ":".
  setCustomUniforms(locations, gl) {
    // Parse every key in custom uniforms, then apply the uniform values.
    // Dynamic uniforms override static ones
    const allUniforms = { ...this.#uniforms, ...this.#dynamicUniforms };
    keys(allUniforms).forEach((uniformIdentifier) => {
      const [type, name] = uniformIdentifier.split(":");
      gl[`uniform${type}`](
        locations[name],
        ...wrapNotArray(allUniforms[uniformIdentifier]),
      );
    });
  }
}

let gl, canvas;
let glaze;
let passthrough;

export function init(wrapper) {
  canvas = document.createElement("canvas");
  canvas.dataset.type = "glaze";
  canvas.classList.add("first-glaze");
  canvas.style.opacity = 0;

  // Alpha, so a piece's clear pixels can stay clear through the prompt glaze
  // (the rax world under the curtain). Other glazes are forced opaque below.
  gl = canvas.getContext("webgl2", {
    alpha: true,
    depth: false,
    stencil: false,
    desynchronized: true,
    antialias: false,
  });

  // gl = null;
  // canvas = null;

  if (gl) {
    // Blending & Culling
    gl.enable(gl.BLEND);
    gl.blendEquation(gl.FUNC_ADD);
    gl.blendFunc(gl.SRC_ALPHA, gl.ONE_MINUS_SRC_ALPHA);

    // Make sure that this gets added before the uiCanvas.
    wrapper.append(canvas);
  } else {
    off();
  }
}

let customProgram, computeProgram, displayProgram;
let generalCustomProgram, generalCustomLocations;
let fb; // Frame-buffer.
let texSurf, texFbSurfA, texFbSurfB; // Original aesthetic.computer surface texture,
// in addition to a double-buffer.
let texSurfWidth, texSurfHeight; // Source content resolution (the AC pixel buffer).
// Post-processing render resolution. The raymarch/glaze passes render at this
// size so the effect is computed per output pixel (full resolution) instead of
// at the low source resolution and then upscaled — fixes crusty corners/edges.
let postWidth, postHeight;
let vao;

const defaultUniformNames = [
  "iTexture",
  "iTexturePost",
  "iTime",
  "iDay",
  "iMouse",
  "iResolution",
];

let customUniformLocations = {};

const displayUniformNames = defaultUniformNames;
const displayUniformLocations = {};

let offed = false;
// Remember the normal targets across a temporary change to the prompt pass.
let fullPromptSize, compactPrompt = false;
let cadenceStart = 0, cadenceLast = 0, cadenceFrames = 0;
let programsCompiled = false; // Track if shaders have been compiled for current glaze type

// Compile shader programs - only needs to happen once per glaze type
function compilePrograms() {
  if (!glaze || !glaze.shadersLoaded || !gl) return false;

  if (generalCustomProgram) gl.deleteProgram(generalCustomProgram);
  generalCustomProgram = null;
  generalCustomLocations = null;

  // Compile the normal prompt step counts as constants so the GPU can unroll
  // and simplify the ray marches. Custom settings use a lazy high-precision general program.
  // Create custom shader program.
  const customVert = createShader(gl, gl.VERTEX_SHADER, passthrough);
  const customFrag = createShader(gl, gl.FRAGMENT_SHADER, glaze.specializedFragment);
  customProgram = createProgram(gl, customVert, customFrag);

  // Create compute shader program.
  const computeVert = createShader(gl, gl.VERTEX_SHADER, passthrough);
  const computeFrag = createShader(gl, gl.FRAGMENT_SHADER, glaze.compute);
  computeProgram = createProgram(gl, computeVert, computeFrag);

  // Create display shader program.
  const displayVert = createShader(gl, gl.VERTEX_SHADER, passthrough);
  const displayFrag = createShader(gl, gl.FRAGMENT_SHADER, glaze.display);
  displayProgram = createProgram(gl, displayVert, displayFrag);

  // Make frame buffer.
  fb = gl.createFramebuffer();

  // Make vertex array object.
  vao = gl.createVertexArray();
  gl.bindVertexArray(vao);

  // Position Attribute
  const positionAttributeLocation = gl.getAttribLocation(
    customProgram,
    "a_position",
  );
  const positionBuffer = gl.createBuffer();

  gl.bindBuffer(gl.ARRAY_BUFFER, positionBuffer);

  const positions = [-1, 1, -1, -1, 1, -1, 1, 1];

  gl.bufferData(gl.ARRAY_BUFFER, new Float32Array(positions), gl.STATIC_DRAW);

  gl.vertexAttribPointer(positionAttributeLocation, 2, gl.FLOAT, false, 0, 0);
  gl.vertexAttribDivisor(positionAttributeLocation, 0);
  gl.enableVertexAttribArray(positionAttributeLocation);

  // Texture Coordinate Attribute
  const texCoordAttributeLocation = gl.getAttribLocation(
    customProgram,
    "a_texc",
  );
  const texCoordBuffer = gl.createBuffer();

  gl.bindBuffer(gl.ARRAY_BUFFER, texCoordBuffer);

  const texCoords = [0, 0, 0, 1, 1, 1, 1, 0];

  gl.bufferData(gl.ARRAY_BUFFER, new Float32Array(texCoords), gl.STATIC_DRAW);

  gl.vertexAttribPointer(texCoordAttributeLocation, 2, gl.FLOAT, false, 0, 0);
  gl.vertexAttribDivisor(texCoordAttributeLocation, 0);
  gl.enableVertexAttribArray(texCoordAttributeLocation);

  // Vertex Attribute Index
  const indices = [
    0,
    1,
    2, // first triangle, bottom left - top left - top right
    0,
    2,
    3, // second triangle, bottom left - top right, bottom right
  ];

  const indicesBuffer = gl.createBuffer();
  gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, indicesBuffer);
  gl.bufferData(
    gl.ELEMENT_ARRAY_BUFFER,
    new Uint16Array(indices),
    gl.STATIC_DRAW,
  );

  // Display Uniforms (Just the defaults.)
  defaultUniformNames.forEach(function (item, index) {
    displayUniformLocations[item] = gl.getUniformLocation(displayProgram, item);
  });

  // Custom Effect Uniforms (All the defaults, plus custom ones!)
  customUniformLocations = {};

  glaze.uniformNames
    .concat(defaultUniformNames)
    .forEach(function (item, index) {
      customUniformLocations[item] = gl.getUniformLocation(customProgram, item);
    });

  programsCompiled = true;
  return true;
}

// Resizes the textures for a resolution change - called on every resize
// See also: `frame` via window.resize in `bios.js`.
export function frame(w, h, rect, nativeWidth, nativeHeight, wrapper) {
  if (glaze.shadersLoaded === false) return;

  // Run `init` if the canvas does not exist.
  // Note: Should `init` just be here?
  if (canvas === undefined) {
    init(wrapper);
  }

  if (offed) return; // If glaze could not initialize then don't run a frame.

  // Compile programs if not already done for this glaze type
  if (!programsCompiled) {
    if (!compilePrograms()) return;
  }

  // Set the native canvas width and height.
  canvas.width = nativeWidth * window.devicePixelRatio;
  canvas.height = nativeHeight * window.devicePixelRatio;

  canvas.style.width = rect.width + "px";
  canvas.style.height = rect.height + "px";

  // The glaze post-passes render at (near) full resolution so the raymarch is
  // evaluated per display pixel — fixes the old low-res-buffer upscaling crust.
  // We render at native CSS resolution (1 glaze pixel per CSS pixel) rather than
  // canvas.width (which includes devicePixelRatio) so the heavy raymarch cost
  // stays bounded on high-DPI / large screens; the sharp-bilinear display pass
  // upscales the result cleanly. Capped at MAX_POST_EDGE so giant windows can't
  // make the first post-reframe frame stall past the glaze-ready failsafe.
  const MAX_POST_EDGE = 1920;
  let pw = nativeWidth;
  let ph = nativeHeight;
  const longEdge = Math.max(pw, ph);
  if (longEdge > MAX_POST_EDGE) {
    const k = MAX_POST_EDGE / longEdge;
    pw = Math.round(pw * k);
    ph = Math.round(ph * k);
  }
  // 🔬 Never coarser than the picture it glazes (2026-12-06, @jeffrey: at 1:1
  // pixels "the buttons text is actually readable with our shader? it feels
  // like its not"). On a window wider than the cap at density 1 the picture
  // had more pixels than the glaze (2368 against 1920 on jastow), so letters'
  // one-pixel strokes fell between glaze pixels and were dropped or smeared.
  // There the glaze takes the picture's own size: one glaze pixel a picture pixel.
  if (pw < w || ph < h) {
    pw = Math.min(nativeWidth, w);
    ph = Math.min(nativeHeight, h);
  }
  postWidth = Math.max(1, pw);
  postHeight = Math.max(1, ph);
  fullPromptSize = [canvas.width, canvas.height, postWidth, postHeight];
  compactPrompt = false;
  cadenceStart = cadenceLast = cadenceFrames = 0;

  // Make surface texture.
  texSurf = gl.createTexture();

  texSurfWidth = w;
  texSurfHeight = h;

  // Temporarily fill texture with zeros (black/transparent).
  const buffer = new Uint8Array(4 * w * h);
  buffer.fill(0);

  gl.bindTexture(gl.TEXTURE_2D, texSurf);
  gl.texImage2D(
    gl.TEXTURE_2D,
    0,
    gl.RGBA,
    w,
    h,
    0,
    gl.RGBA,
    gl.UNSIGNED_BYTE,
    buffer,
  );

  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, gl.NEAREST);
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, gl.NEAREST);
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE);
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE);

  // Make fb texture. The double-buffer render targets are sized to the full
  // post-processing resolution (postWidth × postHeight), not the source
  // resolution, so the glaze is evaluated per output pixel. They're fully
  // rendered every frame so we allocate them with null (uninitialized) data.
  texFbSurfA = gl.createTexture();

  // Make post texture.
  texFbSurfB = gl.createTexture();

  gl.bindTexture(gl.TEXTURE_2D, texFbSurfB);
  gl.texImage2D(
    gl.TEXTURE_2D,
    0,
    gl.RGBA,
    postWidth,
    postHeight,
    0,
    gl.RGBA,
    gl.UNSIGNED_BYTE,
    null,
  );

  // texFbSurfB is the texture the display pass samples. At full resolution this
  // is a 1:1 blit, but LINEAR keeps it clean if it ever needs to scale.
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, gl.LINEAR);
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, gl.LINEAR);
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE);
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE);

  gl.bindTexture(gl.TEXTURE_2D, texFbSurfA);
  gl.texImage2D(
    gl.TEXTURE_2D,
    0,
    gl.RGBA,
    postWidth,
    postHeight,
    0,
    gl.RGBA,
    gl.UNSIGNED_BYTE,
    null,
  );

  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, gl.LINEAR);
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, gl.LINEAR);
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE);
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE);

  glaze.loaded = true;
}

// Turn glaze off if it has already been turned on.
export function off() {
  if (offed && canvas) {
    canvas.classList.remove("first-glaze");
    canvas.style.opacity = 0;
  }
  offed = true;
}

export function getCan() {
  return canvas;
}

// Turn glaze on if it has already been turned off.
export async function on(
  w,
  h,
  rect,
  nativeWidth,
  nativeHeight,
  wrapper,
  type,
  loaded,
) {
  if (
    glaze &&
    (glaze.type === type || type === undefined) &&
    glaze.w === w &&
    glaze.h === h &&
    rect.width === glaze.rect.width &&
    rect.height === glaze.rect.height &&
    canvas?.width === nativeWidth * window.devicePixelRatio &&
    canvas?.height === nativeHeight * window.devicePixelRatio
  ) {
    // Same dimensions & type — no shader reload or texture resize needed. But if
    // the glaze was turned off (e.g. we jumped to another piece and back), it's
    // left hidden (offed + opacity 0). Re-show it and signal readiness so the
    // reframe freeze-frame is released immediately instead of hanging until the
    // 500ms failsafe — that hang was the "screen freezes when I jump back".
    if (offed) {
      offed = false;
      unfreeze();
    }
    loaded(); // marks glazeReady + requests a fresh paint through the glaze
    return glaze;
  } else if (
    glaze &&
    glaze.shadersLoaded &&
    (glaze.type === type || type === undefined)
  ) {
    // Same glaze type but dimensions changed - just resize without reloading shaders
    glaze.w = w;
    glaze.h = h;
    glaze.rect = rect;
    offed = false;
    frame(w, h, rect, nativeWidth, nativeHeight, wrapper);
    loaded();
    return glaze;
  } else {
    // Different glaze type or first load - need to fetch and compile shaders
    programsCompiled = false; // Reset so shaders get recompiled for new type
    glaze = new Glaze(type, w, h, rect);

    await glaze.load(() => {
      offed = false;
      frame(w, h, rect, nativeWidth, nativeHeight, wrapper);
      loaded();
    });
    return glaze;
  }
}

// Update the texture either in whole or in part based on a dirtyRect from `bios`.
export function update(texture, x = 0, y = 0) {
  if (glaze === undefined || glaze.loaded === false) return;

  gl.bindTexture(gl.TEXTURE_2D, texSurf);

  // TODO: I could pass in a subrectangle and do texSubImage2D here.
  // texSubImage2D(target: GLenum, level: GLint, xoffset: GLint, yoffset: GLint, width: GLsizei, height: GLsizei, format: GLenum, type: GLenum, pixels: ArrayBufferView | null): void;

  gl.texSubImage2D(
    gl.TEXTURE_2D,
    0,
    x,
    y,
    texture.width,
    texture.height,
    gl.RGBA,
    gl.UNSIGNED_BYTE,
    texture, // Note: passing in canvasTexture did not work in Safari 15.2 so I am passing in imageData instead.
  );
}

// Draw the current output to a scaled freeze frame if the system is changing resolutions and neeeds a hold.
export function freeze(fCtx) {
  // Guard: skip if canvas is not ready or invalid
  if (!canvas || !fCtx?.canvas) return false;
  try {
    // A WebGL canvas without preserveDrawingBuffer is blank once its frame has
    // been presented, so a plain copy here froze solid black — and stayed
    // black whenever the loop wasn't drawing (a covered window, a paused
    // prompt). Draw the last frame again so the copy holds real pixels.
    if (lastRender) render(...lastRender);
    fCtx.drawImage(canvas, 0, 0, fCtx.canvas.width, fCtx.canvas.height);
    clear();
    canvas.style.opacity = 0;
    return true;
  } catch (e) {
    console.warn("Glaze.freeze failed:", e.message);
    return false;
  }
}

export function unfreeze() {
  if (canvas) canvas.style.removeProperty("opacity");
}

// The fps HUD's box in the image, as uv [x, y, w, h]; the prompt's shader
// leaves it out of the screen simulation. Not a dynamic uniform: those take
// the prompt off its compact path, and the HUD must not change what it measures.
let hudBox = [0, 0, 0, 0];
export function hud(box) { hudBox = box || [0, 0, 0, 0]; }
// A glow on the glass, [x, y, radius, hue] in image uv (radius 0 is none);
// set the same way as the HUD's box, off the dynamic uniforms.
let glowSpot = [0, 0, 0, 0];
export function glow(spot) { glowSpot = spot || [0, 0, 0, 0]; }

// Set dynamic uniform values that override static ones
export function setDynamicUniform(uniformIdentifier, value) {
  if (glaze) {
    glaze.setDynamicUniform(uniformIdentifier, value);
  }
}

let lastRender = null; // [time, mouse] of the latest render, for freeze().

export function render(time, mouse, day = false) {
  if (glaze === undefined || glaze.loaded === false) return;
  lastRender = [time, mouse, day]; // (day too: a freeze drawn without it was the night's picture for a frame)

  // A slow foreground prompt can spend most of a frame marching light through
  // fog. Measure sustained paints before reducing the shader to the piece grid.
  // Keep the source texture and the independently drawn UI at their own sizes.
  if (glaze.type === "prompt" && fullPromptSize) {
    const now = performance.now();
    if (!glaze.usesDefaultUniforms || document.hidden || now - cadenceLast > 300) {
      cadenceStart = now;
      cadenceFrames = 0;
    } else if (!compactPrompt && !glaze.compact && now > cadenceLast + 2) {
      cadenceFrames++;
      if (now - cadenceStart >= 1600) {
        glaze.compact = cadenceFrames * 1000 / (now - cadenceStart) < 52;
        cadenceStart = now;
        cadenceFrames = 0;
      }
    }
    cadenceLast = now;
    const compact = !!glaze.compact && glaze.usesDefaultUniforms;
    if (compact !== compactPrompt) {
      compactPrompt = compact;
      if (compact) {
        canvas.width = postWidth = Math.min(texSurfWidth, fullPromptSize[2]);
        canvas.height = postHeight = Math.min(texSurfHeight, fullPromptSize[3]);
      } else {
        [canvas.width, canvas.height, postWidth, postHeight] = fullPromptSize;
      }
    }
  }

  // The prompt has no feedback, and its compute/display passes only copy
  // the result at 1:1 resolution. Draw straight to the canvas in that case.
  const direct = glaze.type === "prompt" &&
    gl.canvas.width === postWidth && gl.canvas.height === postHeight;

  let program = customProgram;
  let locations = customUniformLocations;
  if (glaze.type === "prompt" && (compactPrompt || !glaze.usesDefaultUniforms)) {
    if (!generalCustomProgram) {
      const vert = createShader(gl, gl.VERTEX_SHADER, passthrough);
      const frag = createShader(gl, gl.FRAGMENT_SHADER, glaze.frag);
      generalCustomProgram = createProgram(gl, vert, frag);
      gl.deleteShader(vert);
      gl.deleteShader(frag);
      generalCustomLocations = Object.fromEntries(
        glaze.uniformNames.concat(defaultUniformNames).map((name) =>
          [name, gl.getUniformLocation(generalCustomProgram, name)]));
    }
    program = generalCustomProgram;
    locations = generalCustomLocations;
  }

  // Prompt fragments are opaque; blending would needlessly read the old target.
  if (glaze.type === "prompt") gl.disable(gl.BLEND);
  else gl.enable(gl.BLEND);

  // 🅰️ Render Surface
  gl.useProgram(program);

  gl.bindFramebuffer(gl.FRAMEBUFFER, direct ? null : fb);

  if (!direct) gl.framebufferTexture2D(
    gl.FRAMEBUFFER,
    gl.COLOR_ATTACHMENT0,
    gl.TEXTURE_2D,
    texFbSurfA,
    0,
  );

  // Render the raymarch/glaze at full post-processing resolution so the effect
  // is evaluated per output pixel (no low-res upscaling crust on edges/corners).
  gl.viewport(0, 0, postWidth, postHeight);

  gl.activeTexture(gl.TEXTURE0);
  gl.bindTexture(gl.TEXTURE_2D, texSurf);
  gl.activeTexture(gl.TEXTURE1);
  gl.bindTexture(gl.TEXTURE_2D, texFbSurfB);

  gl.uniform1i(locations.iTexture, 0);
  gl.uniform1i(locations.iTexturePost, 1);
  gl.uniform1f(locations.iTime, time);
  gl.uniform1f(locations.iDay, day ? 1 : 0);
  gl.uniform2f(locations.iMouse, mouse.x, mouse.y);
  gl.uniform2f(locations.iResolution, postWidth, postHeight);

  glaze.setCustomUniforms(locations, gl);
  if (locations.hud) gl.uniform4f(locations.hud, ...hudBox);
  if (locations.glow) gl.uniform4f(locations.glow, ...glowSpot);
  if (compactPrompt) {
    gl.uniform1i(locations.fogIterations, 6);
    gl.uniform1i(locations.shadowIterations, 2);
  }

  gl.bindVertexArray(vao);
  gl.drawElementsInstanced(gl.TRIANGLES, 6, gl.UNSIGNED_SHORT, 0, 1);

  if (direct) return;

  // 🅱️ Compute Surface
  gl.useProgram(computeProgram);

  gl.bindFramebuffer(gl.FRAMEBUFFER, fb);

  gl.framebufferTexture2D(
    gl.FRAMEBUFFER,
    gl.COLOR_ATTACHMENT0,
    gl.TEXTURE_2D,
    texFbSurfB,
    0,
  );

  gl.viewport(0, 0, postWidth, postHeight);

  gl.activeTexture(gl.TEXTURE0);
  gl.bindTexture(gl.TEXTURE_2D, texSurf);
  gl.activeTexture(gl.TEXTURE1);
  gl.bindTexture(gl.TEXTURE_2D, texFbSurfA);

  gl.uniform1i(gl.getUniformLocation(computeProgram, "iTexture"), 0);
  gl.uniform1i(gl.getUniformLocation(computeProgram, "iTexturePost"), 1);
  gl.uniform1f(gl.getUniformLocation(computeProgram, "iTime"), time);
  gl.uniform2f(
    gl.getUniformLocation(computeProgram, "iMouse"),
    mouse.x,
    mouse.y,
  );
  gl.uniform2f(
    gl.getUniformLocation(computeProgram, "iResolution"),
    postWidth,
    postHeight,
  );

  //glaze.setComputeUniforms(computeUniformLocations, gl);

  gl.bindVertexArray(vao);
  gl.drawElementsInstanced(gl.TRIANGLES, 6, gl.UNSIGNED_SHORT, 0, 1);

  //©️ Display Surface
  gl.useProgram(displayProgram);
  gl.bindFramebuffer(gl.FRAMEBUFFER, null);

  gl.activeTexture(gl.TEXTURE0);
  gl.bindTexture(gl.TEXTURE_2D, texSurf);

  gl.activeTexture(gl.TEXTURE1);
  gl.bindTexture(gl.TEXTURE_2D, texFbSurfB);

  gl.viewport(0, 0, gl.canvas.width, gl.canvas.height);

  gl.uniform1i(displayUniformLocations.iTexture, 0);
  gl.uniform1i(displayUniformLocations.iTexturePost, 1);
  gl.uniform2f(displayUniformLocations.iMouse, mouse.x, mouse.y);
  gl.uniform2f(
    displayUniformLocations.iResolution,
    gl.canvas.width,
    gl.canvas.height,
  );
  gl.uniform1f(displayUniformLocations.iTime, time);
  gl.drawElementsInstanced(gl.TRIANGLES, 6, gl.UNSIGNED_SHORT, 0, 1);

  // Only the prompt glaze writes a meaningful alpha; keep the rest opaque.
  if (glaze.type !== "prompt") {
    gl.colorMask(false, false, false, true);
    gl.clearColor(0, 0, 0, 1);
    gl.clear(gl.COLOR_BUFFER_BIT);
    gl.colorMask(true, true, true, true);
  }
}

export function clear(r = 0, g = 0, b = 0) {
  gl?.clearColor(r, g, b, 0);
  gl?.clear(gl.COLOR_BUFFER_BIT);
}

/*
function getSample(point, w = 1, h = 1) {
  const x = Math.floor(point[0] * gl.canvas.width);
  const y = Math.floor(point[1] * gl.canvas.height);
  const sample = new Uint8Array(3 * w * h); // A 1 pixel, RGB sample
  gl.readPixels(x, y, w, h, gl.RGB, gl.UNSIGNED_BYTE, sample);
  console.log("Glaze sample:", sample);
  return sample;
}
*/
