// lp.mjs
// The worker half of the libprocessing runtime (.lp pieces).
//
// libprocessing is the Processing Foundation's Rust core
// (github.com/processing/libprocessing). Its WebAssembly build finds its
// canvas through `document`, so it cannot run in this worker. A sketch runs
// here and each Processing call is written to a list; the list goes to the
// main thread once a frame, where lp-host.mjs plays it into libprocessing.
//
// Calls that answer with a value (textWidth, pixels) need the main thread and
// are not here yet.

// libprocessing's enums, by their numbers.
const CONSTANTS = {
  // ShapeMode (rectMode, ellipseMode)
  CORNER: 0, CORNERS: 1, CENTER: 2, RADIUS: 3,
  // ArcMode
  OPEN: 0, CHORD: 1, PIE: 2,
  // ShapeKind (beginShape)
  POLYGON: 0, POINTS: 1, LINES: 2, TRIANGLES: 3,
  TRIANGLE_FAN: 4, TRIANGLE_STRIP: 5, QUADS: 6, QUAD_STRIP: 7,
  // ColorSpace (colorMode)
  RGB: 0, HSL: 2, HSB: 3,
  CLOSE: true,
  PI: Math.PI, TWO_PI: Math.PI * 2, HALF_PI: Math.PI / 2, QUARTER_PI: Math.PI / 4,
};

// Calls that pass their arguments on as they are.
const PLAIN = [
  "strokeWeight", "strokeCap", "strokeJoin", "noFill", "noStroke",
  "rectMode", "ellipseMode", "blendMode",
  "pushMatrix", "popMatrix", "resetMatrix", "translate", "rotate", "shearX", "shearY",
  "ellipse", "circle", "line", "triangle", "quad", "point", "square", "bezier", "curve",
  "vertex", "bezierVertex", "quadraticVertex", "curveVertex", "beginContour", "endContour",
  "text", "textSize", "textAlign", "textLeading",
];

const MATH = {
  sin: Math.sin, cos: Math.cos, tan: Math.tan, atan2: Math.atan2, sqrt: Math.sqrt,
  abs: Math.abs, floor: Math.floor, ceil: Math.ceil, round: Math.round, pow: Math.pow,
  min: Math.min, max: Math.max,
  radians: (d) => (d * Math.PI) / 180,
  degrees: (r) => (r * 180) / Math.PI,
  dist: (x1, y1, x2, y2) => Math.hypot(x2 - x1, y2 - y1),
  lerp: (a, b, t) => a + (b - a) * t,
  constrain: (v, lo, hi) => Math.min(hi, Math.max(lo, v)),
  map: (v, a, b, c, d) => c + ((v - a) / (b - a)) * (d - c),
  random: (a, b) =>
    a === undefined ? Math.random() : b === undefined ? Math.random() * a : a + Math.random() * (b - a),
};

const LIFECYCLE = ["setup", "draw", "mousePressed", "mouseReleased", "mouseMoved", "mouseDragged", "keyPressed", "keyReleased"];

// A `.lp` sketch is known by its extension. A live push has none, so there it
// is known by its first line: `// lp` or `// libprocessing`.
export function looksLikeLpSketch(source) {
  return typeof source === "string" && /^\s*\/\/\s*(lp|libprocessing)\b/i.test(source);
}

// `scope` is where the sketch's globals live (the worker's `self`); `send`
// posts a message to the main thread.
export function module(source, { send, scope = globalThis }) {
  let cmds = [];
  let max = [255, 255, 255, 255]; // colorMode's ranges; a lone gray needs them
  let sized = null; // what size() asked for, if it was called
  const defined = [];

  const set = (name, value) => {
    scope[name] = value;
    if (!defined.includes(name)) defined.push(name);
  };
  const put = (...cmd) => cmds.push(cmd);

  // fill(gray) · fill(gray, a) · fill(a, b, c) · fill(a, b, c, alpha)
  const color = (args) => {
    if (args.length <= 2) return [args[0], args[0], args[0], args[1] ?? max[3]];
    return [args[0], args[1], args[2], args[3] ?? max[3]];
  };

  const api = {
    ...CONSTANTS,
    ...MATH,
    size: (w, h) => { sized = { w, h }; },
    background: (...a) => put("background", ...color(a)),
    fill: (...a) => put("fill", ...color(a)),
    stroke: (...a) => put("stroke", ...color(a)),
    colorMode: (space, m1 = 255, m2 = m1, m3 = m1, ma = m1) => {
      max = [m1, m2, m3, ma];
      put("colorMode", space, m1, m2, m3, ma);
    },
    rect: (x, y, w, h, tl = 0, tr = tl, br = tl, bl = tl) => put("rect", x, y, w, h, tl, tr, br, bl),
    arc: (x, y, w, h, start, stop, mode = CONSTANTS.OPEN) => put("arc", x, y, w, h, start, stop, mode),
    scale: (x, y = x) => put("scale", x, y),
    beginShape: (kind = CONSTANTS.POLYGON) => put("beginShape", kind),
    endShape: (close = false) => put("endShape", !!close),
    push: () => put("pushMatrix"),
    pop: () => put("popMatrix"),
  };
  for (const name of PLAIN) api[name] = (...a) => put(name, ...a);

  const call = (name) => {
    if (typeof scope[name] !== "function") return;
    try { scope[name](); } catch (err) { console.error(`[lp] ${name}:`, err); }
  };

  // CSS pixels per AC screen pixel. AC's screen is the window divided by its
  // subdivisions; a sketch is told the window in CSS pixels, as p5 sketches
  // are, so textSize(14) is the size it is on any page.
  let css = 1;
  const fit = (screen, display) => {
    const s = Number(display?.subdivisions);
    if (s > 0) css = s;
    set("width", sized?.w ?? Math.round(screen.width * css));
    set("height", sized?.h ?? Math.round(screen.height * css));
  };

  return {
    boot: ({ screen, display }) => {
      for (const [name, value] of Object.entries(api)) set(name, value);
      for (const name of LIFECYCLE) set(name, undefined);
      set("frameCount", 0);
      set("mouseX", 0); set("mouseY", 0); set("pmouseX", 0); set("pmouseY", 0);
      set("mouseIsPressed", false);
      set("key", ""); set("keyIsPressed", false);
      fit(screen, display);
      try {
        (0, eval)(source); // Global mode, as p5-worker does: defines setup, draw.
      } catch (err) {
        console.error("[lp] sketch:", err);
        return;
      }
      call("setup");
      fit(screen, display); // setup may have called size()
    },

    paint: ({ screen, display, wipe, ink }) => {
      // What shows under libprocessing's canvas until it has loaded, and for
      // good where there is no WebGPU.
      wipe(16);
      ink(150).write("libprocessing (needs WebGPU)", { center: "xy" });
      if (!sized) fit(screen, display);
      scope.frameCount += 1;
      call("draw");
      // What setup drew is in the first frame's list too.
      send({ type: "lp-frame", content: { width: scope.width, height: scope.height, cmds } });
      cmds = [];
      scope.pmouseX = scope.mouseX;
      scope.pmouseY = scope.mouseY;
      return true; // Paint again next frame.
    },

    act: ({ event: e }) => {
      if (e.is("move") || e.is("draw") || e.is("touch") || e.is("lift")) {
        scope.mouseX = e.x * css;
        scope.mouseY = e.y * css;
      }
      if (e.is("touch")) { scope.mouseIsPressed = true; call("mousePressed"); }
      else if (e.is("lift")) { scope.mouseIsPressed = false; call("mouseReleased"); }
      else if (e.is("draw")) call("mouseDragged");
      else if (e.is("move")) call("mouseMoved");
      else if (e.is("keyboard:down") && !e.repeat) {
        scope.key = e.key; scope.keyIsPressed = true; call("keyPressed");
      } else if (e.is("keyboard:up")) {
        scope.keyIsPressed = false; call("keyReleased");
      }
    },

    leave: () => {
      send({ type: "lp-leave" });
      for (const name of defined) { try { delete scope[name]; } catch {} }
    },
  };
}
