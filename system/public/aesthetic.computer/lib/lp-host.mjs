// lp-host.mjs
// The main-thread half of the libprocessing runtime (.lp pieces).
//
// Takes the frames lp.mjs writes in the piece worker and plays them into
// libprocessing's WebAssembly build, which draws through WebGPU on a canvas
// of its own. The build is some 60 MB (15 MB gzipped), so it is fetched the
// first time a frame arrives and never before.

// Sketch call → libprocessing call, where the two differ in name.
const RENAMED = {
  background: "backgroundColor",
  fill: "setFill",
  stroke: "setStrokeColor",
  strokeWeight: "setStrokeWeight",
  strokeCap: "setStrokeCap",
  strokeJoin: "setStrokeJoin",
  blendMode: "setBlendMode",
};

const COLORED = new Set(["background", "fill", "stroke"]);

// `canvas` must be in the document and have an id: libprocessing looks it up
// by that id. `url` is the wasm-pack module, processing_wasm.js.
export function createHost({ canvas, url }) {
  let p = null; // the module, once loaded
  let loading = null;
  let surface = null, graphics = null;
  let width = 0, height = 0;
  let space = 0; // the sketch's colorMode space; colors carry it
  let failed = null;

  async function load() {
    if (!navigator.gpu) throw new Error("libprocessing needs WebGPU, which this browser does not have.");
    // navigator.gpu can be there with no adapter behind it: Chrome on Linux
    // gives none until WebGPU is switched on (seen on jastow, 2026-12-09:
    // Chrome 158 and an RTX 3070 answer only with --enable-unsafe-webgpu
    // --enable-features=Vulkan). Ask first, rather than fetch a 60 MB build
    // that would fail inside its own start-up with a vaguer message.
    if (!(await navigator.gpu.requestAdapter())) {
      throw new Error("libprocessing needs WebGPU: this browser has it but no graphics adapter answered. In Chrome on Linux, turn on chrome://flags/#enable-unsafe-webgpu and #enable-vulkan.");
    }
    const mod = await import(url);
    await mod.default(); // instantiate the wasm
    await mod.init(); // start libprocessing
    p = mod;
  }

  function fit(w, h) {
    if (w === width && h === height) return;
    canvas.width = w;
    canvas.height = h;
    if (surface === null) {
      surface = p.surfaceCreateFromCanvas(canvas.id, w, h);
    } else {
      p.surfaceResize(surface, w, h);
      p.graphicsDestroy(graphics);
    }
    graphics = p.graphicsCreate(surface, w, h);
    width = w;
    height = h;
  }

  function play(cmds) {
    const g = graphics;
    p.beginDraw(g);
    // libprocessing counts color from 0 to 1 until told otherwise; a sketch
    // expects Processing's 0 to 255.
    p.colorMode(g, 0, 255, 255, 255, 255);
    space = 0;
    for (const [name, ...args] of cmds) {
      const fn = p[RENAMED[name] || name];
      if (!fn) { console.warn("[lp] no such call:", name); continue; }
      try {
        if (name === "colorMode") space = args[0];
        if (COLORED.has(name)) fn(g, ...args, space);
        else fn(g, ...args);
      } catch (err) {
        console.warn(`[lp] ${name}:`, err);
      }
    }
    p.endDraw(g);
  }

  return {
    // One frame from the worker: { width, height, cmds }. Frames that arrive
    // while the build is still loading are dropped, all but the newest.
    frame(content) {
      if (failed) return;
      if (!p) {
        this.pending = content;
        loading ??= load().then(
          () => { if (this.pending) this.frame(this.pending); },
          (err) => { failed = err; console.error("[lp]", err); this.onfail?.(err); },
        );
        return;
      }
      this.pending = null;
      fit(content.width, content.height);
      play(content.cmds);
    },

    // The piece left. The surface is kept: a second surface on one canvas is
    // not something libprocessing is known to allow.
    leave() {
      this.pending = null;
    },

    get ready() { return !!p; },
    get error() { return failed; },
    pending: null,
    onfail: null,
  };
}
