// p5-worker.mjs
// Option B from reports/p5js-integration-exploration.md.
//
// Runs real p5.js inside the AC piece worker. The sketch draws into an
// OffscreenCanvas; each AC paint() we copy its pixel buffer into
// screen.pixels so AC's compositor handles recording/preview/share like any
// other piece. Requires DOM stubs because p5 was written for a browser
// document; the stubs are minimal — just enough to load p5.min.js and run
// 2D rendering. p5's createDiv/createSlider/etc. (the p5.dom side) are
// intentionally not supported yet (will throw clear errors).

let p5LoadPromise = null;
let stubsInstalled = false;

const P5_URL = "/aesthetic.computer/dep/p5/p5.min.js";

// Wrap OffscreenCanvas with the bits HTMLCanvasElement provides that p5
// touches: style/id/className containers, getBoundingClientRect,
// addEventListener no-ops, etc.
class CanvasShim {
  constructor(w = 100, h = 100) {
    this._oc = new OffscreenCanvas(w, h);
    // Lock the 2d context to a CPU-friendly backing store so per-frame
    // getImageData() reads don't trigger expensive GPU→CPU readback. Once
    // a context exists with these attributes, p5's later getContext('2d')
    // call returns the same context (per Canvas spec).
    this._ctx2d = this._oc.getContext("2d", { willReadFrequently: true, alpha: true });
    this.style = new Proxy({}, { get: () => "", set: () => true });
    this.dataset = {};
    this.attributes = [];
    this.id = "";
    this.className = "";
    this.classList = {
      add() {}, remove() {}, toggle() {},
      contains() { return false; },
      replace() {}, item() { return null; },
      length: 0,
    };
    this.tagName = "CANVAS";
    this.nodeName = "CANVAS";
    this.nodeType = 1;
    this.children = [];
    this.childNodes = [];
    this.innerHTML = "";
    this.textContent = "";
    // parentNode lazy-stubbed by document.body if appended; default to a
    // benign placeholder so p5 cleanup paths don't deref null.
    this.parentNode = null;
    this.parentElement = null;
    this.ownerDocument = null;
  }
  get width() { return this._oc.width; }
  set width(v) { this._oc.width = v; }
  get height() { return this._oc.height; }
  set height(v) { this._oc.height = v; }
  getContext(type, opts) {
    // Return the pre-created willReadFrequently 2d context when asked.
    if (type === "2d" && this._ctx2d) return this._ctx2d;
    return this._oc.getContext(type, opts);
  }
  getBoundingClientRect() {
    return {
      x: 0, y: 0, left: 0, top: 0,
      right: this._oc.width, bottom: this._oc.height,
      width: this._oc.width, height: this._oc.height,
    };
  }
  toDataURL() { return ""; }
  async toBlob(cb) { cb && cb(await this._oc.convertToBlob()); }
  addEventListener() {}
  removeEventListener() {}
  setAttribute() {}
  getAttribute() { return null; }
  removeAttribute() {}
  appendChild(c) { return c; }
  removeChild(c) { return c; }
  insertBefore(c) { return c; }
  cloneNode() { return new CanvasShim(this._oc.width, this._oc.height); }
  contains() { return false; }
  focus() {}
  blur() {}
  click() {}
  matches() { return false; }
  closest() { return null; }
  // Convenience for AC: get the underlying OffscreenCanvas
  get offscreen() { return this._oc; }
}

function makeElementStub(tag) {
  const t = (tag || "div").toLowerCase();
  return {
    tagName: t.toUpperCase(),
    nodeName: t.toUpperCase(),
    style: new Proxy({}, { get: () => "", set: () => true }),
    children: [],
    childNodes: [],
    classList: {
      add() {}, remove() {}, toggle() {},
      contains() { return false; },
      replace() {},
    },
    dataset: {},
    attributes: [],
    parentNode: null,
    parentElement: null,
    ownerDocument: null,
    innerHTML: "",
    textContent: "",
    setAttribute() {},
    getAttribute() { return null; },
    removeAttribute() {},
    hasAttribute() { return false; },
    appendChild(c) { return c; },
    removeChild(c) { return c; },
    insertBefore(c) { return c; },
    replaceChild(c) { return c; },
    cloneNode() { return makeElementStub(t); },
    addEventListener() {},
    removeEventListener() {},
    dispatchEvent() { return true; },
    getBoundingClientRect() {
      return { x: 0, y: 0, left: 0, top: 0, right: 0, bottom: 0, width: 0, height: 0 };
    },
    contains() { return false; },
    focus() {}, blur() {}, click() {},
    matches() { return false; },
    closest() { return null; },
    querySelector() { return null; },
    querySelectorAll() { return []; },
  };
}

function installDomStubs() {
  if (stubsInstalled) return;
  stubsInstalled = true;

  // Make `window` an alias of `self` so p5's `typeof window` branches pick us up.
  if (typeof self.window === "undefined") self.window = self;

  // Viewport dimensions — will be updated per-piece via setViewport()
  self.window.innerWidth = 256;
  self.window.innerHeight = 256;
  self.window.devicePixelRatio = 1;
  self.window.scrollX = 0;
  self.window.scrollY = 0;
  self.window.pageXOffset = 0;
  self.window.pageYOffset = 0;
  if (!self.window.screen) self.window.screen = { width: 256, height: 256, availWidth: 256, availHeight: 256 };
  if (!self.window.navigator) {
    self.window.navigator = self.navigator || {
      userAgent: "aesthetic-computer",
      platform: "AC",
      language: "en-US",
      languages: ["en-US"],
      onLine: true,
    };
  }
  if (!self.window.location) {
    self.window.location = self.location || { href: "https://aesthetic.computer/", hostname: "aesthetic.computer", protocol: "https:" };
  }

  // requestAnimationFrame is on workers in modern browsers; fall back if missing
  if (typeof self.requestAnimationFrame !== "function") {
    self.requestAnimationFrame = (cb) => setTimeout(() => cb(performance.now()), 16);
    self.cancelAnimationFrame = (id) => clearTimeout(id);
  }

  // Synthetic document
  const fakeBody = makeElementStub("body");
  const fakeHead = makeElementStub("head");
  const fakeHtml = makeElementStub("html");
  // Track canvases created during a piece boot so we can locate p5's canvas
  // even if p5's internals stash it somewhere we don't expect.
  self.__acP5CreatedCanvases = [];
  self.document = {
    readyState: "complete",
    visibilityState: "visible",
    hidden: false,
    title: "aesthetic.computer",
    body: fakeBody,
    head: fakeHead,
    documentElement: fakeHtml,
    location: self.window.location,
    cookie: "",
    createElement(tag) {
      if (typeof tag === "string" && tag.toLowerCase() === "canvas") {
        const c = new CanvasShim();
        self.__acP5CreatedCanvases.push(c);
        return c;
      }
      return makeElementStub(tag);
    },
    createElementNS(_ns, tag) { return this.createElement(tag); },
    createTextNode(s) {
      return { nodeValue: String(s), textContent: String(s), nodeType: 3 };
    },
    getElementById() { return null; },
    getElementsByTagName(tag) {
      const t = String(tag || "").toLowerCase();
      if (t === "head") return [fakeHead];
      if (t === "body" || t === "html") return [fakeBody];
      // p5.createCanvas looks for <main> to host the canvas; if we return an
      // empty list it creates one then re-queries (which would also be empty
      // with a naive stub). Return a usable container for any tag so the
      // canvas just ends up "in body" semantically.
      return [fakeBody];
    },
    getElementsByClassName() { return [fakeBody]; },
    querySelector() { return fakeBody; },
    querySelectorAll() { return [fakeBody]; },
    addEventListener() {}, removeEventListener() {}, dispatchEvent() { return true; },
    hasFocus() { return true; },
    exitFullscreen() { return Promise.resolve(); },
    contains() { return false; },
  };

  // Class stubs — p5 sometimes does instanceof / typeof checks
  self.HTMLCanvasElement = CanvasShim;
  if (typeof self.HTMLElement === "undefined") self.HTMLElement = function HTMLElement() {};
  if (typeof self.Node === "undefined") self.Node = function Node() {};
  if (typeof self.Element === "undefined") self.Element = function Element() {};
  if (typeof self.Image === "undefined") {
    self.Image = class { constructor() { this.src = ""; this.crossOrigin = ""; this.complete = false; } addEventListener() {} removeEventListener() {} };
  }
  if (typeof self.Audio === "undefined") {
    self.Audio = class { constructor() {} play() { return Promise.resolve(); } pause() {} addEventListener() {} };
  }

  // p5 occasionally touches getComputedStyle
  if (typeof self.getComputedStyle === "undefined") {
    self.getComputedStyle = () => new Proxy({}, { get: () => "" });
  }
}

async function ensureP5Loaded() {
  if (p5LoadPromise) return p5LoadPromise;
  p5LoadPromise = (async () => {
    installDomStubs();
    const res = await fetch(P5_URL, { cache: "force-cache" });
    if (!res.ok) throw new Error(`failed to fetch p5: ${res.status}`);
    const code = await res.text();
    // Eval at global scope so p5 attaches to self.p5
    (0, eval)(code);
    if (typeof self.p5 !== "function") {
      throw new Error("p5 did not attach to global after eval");
    }
  })();
  return p5LoadPromise;
}

function setViewport(w, h) {
  if (typeof self.window === "undefined") return;
  self.window.innerWidth = w;
  self.window.innerHeight = h;
  self.window.windowWidth = w;
  self.window.windowHeight = h;
  self.window.displayWidth = w;
  self.window.displayHeight = h;
  if (self.window.screen) {
    self.window.screen.width = w;
    self.window.screen.height = h;
    self.window.screen.availWidth = w;
    self.window.screen.availHeight = h;
  }
}

// p5 keyCode mappings — match the values p5 uses so `keyCode === UP_ARROW`
// etc. works without surprise.
const NAMED_KEYS = {
  arrowup: 38, arrowdown: 40, arrowleft: 37, arrowright: 39,
  enter: 13, escape: 27, tab: 9, backspace: 8, delete: 46,
  shift: 16, control: 17, alt: 18, meta: 91, capslock: 20,
  space: 32, " ": 32,
  pageup: 33, pagedown: 34, home: 36, end: 35,
  insert: 45,
  f1: 112, f2: 113, f3: 114, f4: 115, f5: 116, f6: 117,
  f7: 118, f8: 119, f9: 120, f10: 121, f11: 122, f12: 123,
};

function keyToKeyCode(key) {
  if (!key) return 0;
  const lower = String(key).toLowerCase();
  if (NAMED_KEYS[lower] !== undefined) return NAMED_KEYS[lower];
  if (key.length === 1) return key.toUpperCase().charCodeAt(0);
  return 0;
}

function normalizeKey(key) {
  if (!key) return "";
  // p5's `key` is the printed char for single chars; leave named keys as-is
  // (e.g. "Enter", "ArrowUp") since most sketches check key/keyCode by name.
  return key;
}

// Clean up globals so a previously-loaded sketch can't leak into the next.
const SKETCH_GLOBALS = [
  "setup", "draw", "preload", "mousePressed", "mouseReleased", "mouseClicked",
  "mouseMoved", "mouseDragged", "mouseWheel", "doubleClicked",
  "keyPressed", "keyReleased", "keyTyped",
  "touchStarted", "touchMoved", "touchEnded",
  "windowResized", "deviceMoved", "deviceTurned", "deviceShaken",
];

function clearSketchGlobals() {
  for (const k of SKETCH_GLOBALS) {
    try { delete self[k]; } catch {}
  }
}

// A live push carries { piece, source } and no file extension, so a p5 sketch
// has to be recognised by its text. A global-mode sketch declares a top-level
// `setup` or `draw` and exports nothing; an AC piece always exports its
// lifecycle, and an L5 (Lua) piece opens with a `--` comment.
export function looksLikeP5Sketch(source) {
  if (typeof source !== "string") return false;
  if (source.trimStart().startsWith("--")) return false;
  if (/^\s*\/\/\s*(lp|libprocessing)\b/i.test(source)) return false; // A libprocessing sketch (lib/lp.mjs).
  if (/(?:^|\n)\s*export\s/.test(source)) return false;
  return /(?:^|\n)\s*function\s+(setup|draw)\s*\(/.test(source);
}

export async function makeP5WorkerModule({ slug, source }) {
  await ensureP5Loaded();

  let p5Instance = null;
  let canvasShim = null;
  let mouseDown = false;
  let bootError = null;
  let lastWidth = 0;
  let lastHeight = 0;
  // p5's own pixelDensity. A p5 sketch draws at native resolution into AC's
  // hd() layer — smooth, the way p5 looks everywhere else — while AC's corner
  // label and HUD stay at AC's density above it. 1 whenever there is no hd
  // layer (previews, icons), where the pixel buffer is what shows.
  let density = 1;
  // CSS pixels per AC screen pixel. AC's screen is the window divided by its
  // subdivisions; plain p5 sees the window in CSS pixels. The sketch is told
  // the CSS size, so a textSize(14) or strokeWeight(2) comes out as it would
  // on any web page, and its canvas is drawn back down onto AC's screen.
  let css = 1;
  const cssOf = (display) => { const s = Number(display?.subdivisions); return s > 0 ? s : 1; };

  // 📊 Perf instrumentation — logs every ~60 paints (~1s @ 60fps).
  let paintCount = 0;
  let lastPaintTime = 0;
  let drainTimeTotal = 0;
  let blitTimeTotal = 0;
  let dtTotal = 0;
  let drainCountTotal = 0;
  let maxDt = 0;
  let maxBlit = 0;
  let maxDrain = 0;

  // 🎬 Frame timing: bios drives a single requestFrame per loop tick which
  // transfers screen.pixels to the worker and waits for response before
  // dispatching the next frame. p5's own rAF loop fights this — two clocks
  // → choppy / 60-frame-then-stall artifacts. Instead, after p5's setup runs
  // we call noLoop() to stop its internal draw loop, then call redraw()
  // from AC's paint hook each frame. One draw per AC frame, no rAF override.
  let p5Looping = true;

  // Cached context — avoids per-frame getContext() overhead.
  let cachedCtx = null;
  // At density > 1 the sketch's backing store is larger than AC's screen, so
  // the pixel buffer (what tapes, previews and icons read) gets a downscaled
  // copy, drawn through this screen-sized canvas.
  let small = null, smallCtx = null;
  const blitPixelsToScreen = (screen) => {
    if (!canvasShim) return;
    const oc = canvasShim.offscreen;
    if (!cachedCtx) cachedCtx = canvasShim.getContext("2d");
    const k = density * css; // backing-store pixels per AC screen pixel
    if (k !== 1) {
      if (!small || small.width !== screen.width || small.height !== screen.height) {
        small = new OffscreenCanvas(screen.width, screen.height);
        smallCtx = small.getContext("2d", { willReadFrequently: true });
      }
      smallCtx.clearRect(0, 0, screen.width, screen.height);
      smallCtx.drawImage(oc, 0, 0, oc.width / k, oc.height / k);
      screen.pixels.set(smallCtx.getImageData(0, 0, screen.width, screen.height).data);
      return;
    }
    if (oc.width !== screen.width || oc.height !== screen.height) {
      // Sketch canvas size differs from AC screen — blit the overlap region.
      const w = Math.min(oc.width, screen.width);
      const h = Math.min(oc.height, screen.height);
      const img = cachedCtx.getImageData(0, 0, w, h);
      const dst = screen.pixels;
      const stride = screen.width * 4;
      const srcStride = w * 4;
      for (let row = 0; row < h; row++) {
        dst.set(img.data.subarray(row * srcStride, (row + 1) * srcStride), row * stride);
      }
    } else {
      const img = cachedCtx.getImageData(0, 0, oc.width, oc.height);
      screen.pixels.set(img.data);
    }
  };

  // The window changed size (or AC's subdivisions did): tell the sketch the
  // new CSS size, resize its canvas, and let it lay itself out again.
  const relayout = (w, h) => {
    lastWidth = w;
    lastHeight = h;
    const W = Math.round(w * css), H = Math.round(h * css);
    setViewport(W, H);
    try {
      p5Instance?.resizeCanvas?.(W, H);
      // Hard-reset the OffscreenCanvas as a fallback for any p5 path
      // that doesn't propagate the resize to the underlying canvas.
      const bw = Math.round(W * density), bh = Math.round(H * density);
      if (canvasShim && (canvasShim.offscreen.width !== bw || canvasShim.offscreen.height !== bh)) {
        canvasShim._oc.width = bw;
        canvasShim._oc.height = bh;
      }
    } catch (err) { console.warn("[p5-worker] resizeCanvas:", err); }
    if (typeof self.windowResized === "function") {
      try { self.windowResized(); } catch (err) { console.warn("[p5-worker] windowResized:", err); }
    }
  };

  return {
    boot: async ({ screen, display }) => {
      css = cssOf(display);
      console.log(`[p5-worker] 🟢 BOOT START v5 screen=${screen.width}x${screen.height} css=${css} slug=${slug}`);
      try {
        clearSketchGlobals();
        if (self.__acP5CreatedCanvases) self.__acP5CreatedCanvases.length = 0;
        setViewport(Math.round(screen.width * css), Math.round(screen.height * css));
        lastWidth = screen.width;
        lastHeight = screen.height;

        // Eval the sketch into the worker global — defines window.setup, etc.
        try {
          (0, eval)(source);
        } catch (err) {
          bootError = `sketch eval: ${err && err.message || err}`;
          console.error("[p5-worker]", bootError, err);
          return;
        }

        // Construct p5 in global mode. It will call window.setup() shortly.
        // Note: p5 schedules setup via setTimeout — we don't await here.
        try {
          p5Instance = new self.p5(undefined, undefined);
        } catch (err) {
          bootError = `new p5(): ${err && err.message || err}`;
          console.error("[p5-worker]", bootError, err);
          return;
        }

        // Find the canvas p5 created. p5 stores it on _renderer.canvas / .elt,
        // or we fall back to whatever document.createElement('canvas')
        // produced during boot.
        const tryCanvas = () => {
          const candidates = [
            p5Instance?._renderer?.canvas,
            p5Instance?.canvas,
            p5Instance?._renderer?.elt,
            ...(self.__acP5CreatedCanvases || []),
          ];
          for (const c of candidates) {
            if (c instanceof CanvasShim) { canvasShim = c; return true; }
            if (c && c.offscreen instanceof OffscreenCanvas) { canvasShim = c; return true; }
          }
          return false;
        };

        // p5 schedules setup via setTimeout(0); poll until setup completes
        // AND the canvas exists.
        const start = performance.now();
        while ((!tryCanvas() || !p5Instance?._setupDone) && performance.now() - start < 1000) {
          await new Promise((r) => setTimeout(r, 10));
        }
        if (!canvasShim) {
          bootError = "could not locate sketch canvas after 1000ms — did setup() call createCanvas()?";
          console.warn("[p5-worker]", bootError);
        } else {
          // Stop p5's free-running rAF loop. We drive draw from AC's paint.
          try {
            p5Instance.noLoop();
            p5Looping = false;
          } catch (err) {
            console.warn("[p5-worker] noLoop failed:", err);
          }
          console.log(`[p5-worker] 🟢 canvas=${canvasShim.offscreen.width}x${canvasShim.offscreen.height} setupDone=${p5Instance?._setupDone} looping=${p5Looping}`);
        }
      } catch (err) {
        bootError = String(err);
        console.error("[p5-worker] boot crash:", err);
      }
    },

    paint: ({ screen, ink, wipe, hd, display }) => {
      if (bootError) {
        wipe(20, 0, 0);
        ink(255, 120, 120).write(`p5 boot error:`, { x: 8, y: 12 });
        ink(255, 200, 200).write(bootError.slice(0, 200), { x: 8, y: 28 });
        return true; // keep repainting so the error stays visible
      }
      // 📊 instrumentation
      const t0 = performance.now();
      const dt = lastPaintTime ? t0 - lastPaintTime : 0;
      lastPaintTime = t0;

      // A screen that changed size, or a display whose subdivisions changed,
      // since the sketch last laid itself out: lay it out again. (AC's
      // `reframed` event carries no size, so the screen is the one to ask.)
      const nowCss = cssOf(display);
      if (p5Instance && p5Instance._setupDone && (nowCss !== css || screen.width !== lastWidth || screen.height !== lastHeight)) {
        css = nowCss;
        relayout(screen.width, screen.height);
      }

      // The native-resolution layer, when this display has one. Its scale
      // over the CSS factor is the sketch's pixel density (the device's own
      // ratio); null (previews, icons) means density 1.
      const layer = typeof hd === "function" ? hd() : null;
      const want = layer ? Math.max(0.25, layer.scale / css) : 1;
      if (p5Instance && p5Instance._setupDone && want !== density) {
        try { p5Instance.pixelDensity(want); density = want; }
        catch (err) { console.warn("[p5-worker] pixelDensity:", err); }
      }

      // Drive p5's draw loop from AC's paint hook.
      // p5 is noLoop'd; redraw() runs draw() exactly once.
      if (p5Instance && p5Instance._setupDone) {
        try { p5Instance.redraw(); } catch (err) { console.warn("[p5-worker] redraw:", err); }
      }
      const t1 = performance.now();
      if (layer && canvasShim) {
        // hd()'s context is pre-scaled, so logical coordinates fill it at
        // native resolution. Cleared first: a sketch that never paints its
        // background must not smear over the last frame.
        // Drawn at its own size, as p5 draws on a page: a full-window canvas
        // fills the screen, a fixed createCanvas(400, 400) stays 400 CSS
        // pixels square in the corner rather than stretching.
        const oc = canvasShim.offscreen, k = density * css;
        layer.ctx.clearRect(0, 0, layer.width, layer.height);
        layer.ctx.drawImage(oc, 0, 0, oc.width / k, oc.height / k);
      }
      blitPixelsToScreen(screen);
      const t2 = performance.now();

      const drawMs = t1 - t0;
      const blitMs = t2 - t1;
      drainTimeTotal += drawMs;
      blitTimeTotal += blitMs;
      dtTotal += dt;
      if (dt > maxDt) maxDt = dt;
      if (blitMs > maxBlit) maxBlit = blitMs;
      if (drawMs > maxDrain) maxDrain = drawMs;
      paintCount++;
      const shouldLog = paintCount <= 3 || paintCount % 30 === 0;
      if (shouldLog) {
        const N = paintCount <= 3 ? 1 : 30;
        const fps = dtTotal > 0 ? (N * 1000) / dtTotal : 0;
        const cw = canvasShim && canvasShim.offscreen ? canvasShim.offscreen.width : "?";
        const ch = canvasShim && canvasShim.offscreen ? canvasShim.offscreen.height : "?";
        console.log(
          `[p5-worker] frame=${paintCount} fps=${fps.toFixed(1)} ` +
            `dt=${(dtTotal/N).toFixed(1)}ms(max ${maxDt.toFixed(1)}) ` +
            `draw=${(drainTimeTotal/N).toFixed(2)}ms(max ${maxDrain.toFixed(2)}) ` +
            `blit=${(blitTimeTotal/N).toFixed(2)}ms(max ${maxBlit.toFixed(2)}) ` +
            `canvas=${cw}x${ch} screen=${screen.width}x${screen.height}`
        );
        drainTimeTotal = blitTimeTotal = dtTotal = 0;
        maxDt = maxBlit = maxDrain = 0;
      }
      // Returning truthy signals AC to repaint next frame (false would mark
      // the frame as cacheable and throttle us to needsPaint-only updates,
      // which for a continuously-animating p5 sketch is exactly wrong).
      return true;
    },

    // sim is intentionally empty — reframe is handled via the `reframed`
    // event in act() (AC's canonical channel for screen-size changes).

    act: ({ event: e, jump, handle, notice, display, screen }) => {
      // Lazy-expose an `ac` global so sketches can navigate / read AC state.
      if (!self.ac && jump) {
        self.ac = {
          jump: (path, opts) => jump(path, opts),
          handle: () => (typeof handle === "function" ? handle() : null),
          notice: (msg, color) => notice && notice(msg, color),
        };
      }

      if (!p5Instance) return;

      // 📐 Reframe → resize p5 canvas + fire windowResized
      if (e.is("reframed")) {
        if (display) css = cssOf(display);
        const w = screen?.width ?? lastWidth;
        const h = screen?.height ?? lastHeight;
        relayout(w, h);
        console.log(`[p5-worker] 📐 reframed → ${w}x${h} (css ${css})`);
        return;
      }

      // AC screen coords → p5 coords: the canvas is drawn from the corner at
      // one AC pixel per `css` CSS pixels, so the mouse scales the same way.
      const updateMouse = (x, y) => {
        const mx = x * css;
        const my = y * css;
        self.window.pmouseX = self.window.mouseX ?? mx;
        self.window.pmouseY = self.window.mouseY ?? my;
        self.window.mouseX = mx;
        self.window.mouseY = my;
        self.window.winMouseX = mx;
        self.window.winMouseY = my;
        self.window.pwinMouseX = self.window.winMouseX;
        self.window.pwinMouseY = self.window.winMouseY;
        if (p5Instance) {
          p5Instance.pmouseX = p5Instance.mouseX;
          p5Instance.pmouseY = p5Instance.mouseY;
          p5Instance.mouseX = mx;
          p5Instance.mouseY = my;
          p5Instance.winMouseX = mx;
          p5Instance.winMouseY = my;
        }
      };

      if (e.is("move") || e.is("draw")) {
        updateMouse(e.x, e.y);
        const fn = mouseDown ? self.mouseDragged : self.mouseMoved;
        if (typeof fn === "function") { try { fn(); } catch (err) { console.warn(err); } }
      } else if (e.is("touch")) {
        mouseDown = true;
        self.window.mouseIsPressed = true;
        // p5 LEFT=37 RIGHT=39 CENTER=3 — we only get plain "touch" from AC
        self.window.mouseButton = self.LEFT || "left";
        if (p5Instance) {
          p5Instance.mouseIsPressed = true;
          p5Instance.mouseButton = p5Instance.LEFT;
        }
        updateMouse(e.x, e.y);
        if (typeof self.mousePressed === "function") { try { self.mousePressed(); } catch (err) { console.warn(err); } }
        if (typeof self.touchStarted === "function") { try { self.touchStarted(); } catch (err) { console.warn(err); } }
      } else if (e.is("lift")) {
        mouseDown = false;
        self.window.mouseIsPressed = false;
        if (p5Instance) p5Instance.mouseIsPressed = false;
        if (typeof self.mouseReleased === "function") { try { self.mouseReleased(); } catch (err) { console.warn(err); } }
        if (typeof self.mouseClicked === "function") { try { self.mouseClicked(); } catch (err) { console.warn(err); } }
        if (typeof self.touchEnded === "function") { try { self.touchEnded(); } catch (err) { console.warn(err); } }
      } else if (e.device === "wheel") {
        // AC wheel events → p5 mouseWheel({delta: ...})
        if (typeof self.mouseWheel === "function") {
          try { self.mouseWheel({ delta: e.y ?? e.deltaY ?? 0, deltaX: e.x ?? 0, deltaY: e.y ?? 0 }); }
          catch (err) { console.warn(err); }
        }
      } else if (e.is("keyboard:down")) {
        const k = e.key || "";
        self.window.key = normalizeKey(k);
        self.window.keyCode = keyToKeyCode(k);
        self.window.keyIsPressed = true;
        if (p5Instance) {
          p5Instance.key = self.window.key;
          p5Instance.keyCode = self.window.keyCode;
          p5Instance.keyIsPressed = true;
        }
        if (typeof self.keyPressed === "function") { try { self.keyPressed(); } catch (err) { console.warn(err); } }
        // keyTyped fires only for "printable" character keys
        if (k.length === 1 && typeof self.keyTyped === "function") {
          try { self.keyTyped(); } catch (err) { console.warn(err); }
        }
      } else if (e.is("keyboard:up")) {
        self.window.keyIsPressed = false;
        if (p5Instance) p5Instance.keyIsPressed = false;
        if (typeof self.keyReleased === "function") { try { self.keyReleased(); } catch (err) { console.warn(err); } }
      }
    },

    leave: () => {
      try { p5Instance?.remove?.(); } catch {}
      p5Instance = null;
      canvasShim = null;
      cachedCtx = null;
      clearSketchGlobals();
    },
  };
}
