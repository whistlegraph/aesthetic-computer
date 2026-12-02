// Whistlegraph Recorder, 22.12.27.19.30 · revisited 26.12.01
// Draw while you sing; the take becomes a tape (a reel) with its score inside.
// 📖 wgr                 practice: draw and sing, nothing is kept
//    wgr record [secs]   a take of `secs` (default 15), then `video` to post
//    wgr record 30 still keep the camera where your hands leave it
//    wgr replay          play the last take back from its score
//    wgr !code           play a posted tape's score back

/* #region 📚 Notes
  The score is the act events, kept in world space with times from the start
  of the take: strokes (touch:1 → draw:1 → lift:1) and a camera track
  (pinch, alt-pan, shift/control zoom, q/e rotate). It travels inside the tape
  as score.json (bios: `recorder:score`), so a tape can be played back or
  rendered again with another ink or another camera.

  Strokes paint through the GPU frame (lib/gpu-frame.mjs, WebGPU in bios)
  when it is up, and through the CPU rasterizer otherwise. Both read the
  same frame of commands.

  The reel camera: between strokes the view eases to frame what is drawn so
  far, pushing in on a small drawing and pulling out as it grows. It never
  moves while a pen is down or a pinch is held, so it never fights a hand.
#endregion */

/* #region 🏁 todo
  - [] Replay with the tape's sound, and record a replay as a new reel.
  - [] Ink from the voice: pitch → hue, amplitude → spread (amplitude is in).
  - [] whistlegraph.org/sing serves this piece; `wgr` and that address alias.
#endregion */

import { GpuFrame, readFrame } from "../lib/gpu-frame.mjs";
import { zipEntry } from "../lib/zip-entry.mjs";

const { floor, max, min, hypot, random } = Math;

const THICKNESSES = [1, 2, 4, 8, 16];
const REFRAME_EASE = 0.03; // Per sim tick, toward the framing.
const REFRAME_FILL = 0.7; // The share of the short screen side a drawing fills.

let mode = "practice"; // or "record", "replay"
let duration = 15; // Seconds in a recorded take.
let follow = true; // The reel camera reframes between strokes.

let bg, fg; // Background and starting ink.
let mic;
let view; // The performer's camera: what pinch, pan, zoom and rotate move.
let score; // Everything drawn, in world space, with times.
let current = null; // The stroke under the pen.
let frame; // A frame of drawing commands (GPU or CPU).

let startedAt = null; // performance.now() at the start of the take.
let progress = 0;
let cutting = false;
let bop = false;
let lastTwoTouch = null;
let keys = { alt: false, shift: false, control: false, q: false, e: false };
let replay = null; // { score, at, message } while playing a score back.

// 🥾 Boot
function boot({ params, num, help, rec, wipe, gpuFrame, store, hud }) {
  // A module can outlive a visit, so every visit starts clean.
  mode = "practice"; duration = 15; follow = true;
  startedAt = null; progress = 0; cutting = false; bop = false;
  current = null; lastTwoTouch = null; replay = null; mic = undefined;
  for (const key of Object.keys(keys)) keys[key] = false;
  if (params[0] === "record" || params[0] === "r") mode = "record";
  const code = params.find((p) => p.startsWith("!"));
  if (params[0] === "replay" || code) mode = "replay";
  if (mode === "record") duration = parseInt(params[1]) || duration;
  if (params.includes("still")) follow = false;

  rec.slate(); // Clear any earlier take.
  gpuFrame?.probe();
  frame = new GpuFrame();

  bg = num.randIntArr(64, 3);
  fg = num.randIntArr(255, 3).map((c) => max(200, c));
  view = new View();
  score = {
    v: 1,
    piece: "wgr",
    made: new Date().toISOString(),
    bg,
    strokes: [],
    camera: [],
  };
  if (mode === "practice") startedAt = performance.now();
  if (mode === "replay") startReplay(code, store, hud);
  wipe(bg);
}

// 🎨 Paint
function paint($) {
  const { wipe, ink, pen, screen, gpuFrame, rec } = $;

  if (mode === "record" && !rec.recording && !rec.recorded) {
    wipe(127)
      .ink(64)
      .write(mic ? "GET READY" : "TAP TO RECORD", { center: "xy" });
    return;
  }
  if (rec.recorded) return void wipe(bg);
  if (mode === "replay" && !replay?.score)
    return void wipe(bg).ink(160).write(replay?.message || "LOADING", { center: "xy" });

  frame.reset();
  frame.clear(...bg);
  drawStrokes(pen);
  // A take keeps its picture clean: the tape is the reel, and `video` has its own bar.
  if (mode === "replay") {
    frame.ink(0, 0, 0);
    frame.box(0, 0, screen.width, 3);
    frame.ink(255, 0, 0);
    if (progress > 0) frame.box(0, 0, progress * screen.width, 3);
  }

  if (gpuFrame?.available) {
    wipe(0, 0, 0, 0); // Marks this paint as changed; the GPU canvas shows it.
    gpuFrame.send(frame.take(), false);
    return;
  }
  readFrame(frame.buffer.subarray(0, frame.length), {
    clear: (r, g, b) => wipe(r, g, b),
    line: (x1, y1, x2, y2, t, r, g, b, a) => ink(r, g, b, a).line(x1, y1, x2, y2),
    oval: (x, y, rx, ry, fill, r, g, b, a) => ink(r, g, b, a).circle(x, y, rx, true),
    box: (x, y, w, h, fill, r, g, b, a) => w > 0 && ink(r, g, b, a).box(x, y, w, h),
  });
}

// Chalk: each segment jitters a little every frame, joints are round, and a
// few sparkles land beside the line. The stroke being drawn spreads with the
// voice at its start.
function drawStrokes(pen) {
  const strokes = score.strokes;
  for (let s = strokes.length - 1; s >= 0; s -= 1) {
    const stroke = strokes[s];
    const points = stroke.points.map((p) => view.project(p[1], p[2]));
    if (stroke === current && pen) points.push({ x: pen.x, y: pen.y });
    const th = max(1, floor(stroke.thickness * view.scale));
    let spread = th > 1 ? 4 : 1;
    if (stroke === current && mic) spread = max(spread, mic.amplitude * 80);
    const [r, g, b] = stroke.color;

    let last = null;
    for (let i = 0; i < points.length; i += 1) {
      const p = jitter(points[i], i < 3 ? spread : th > 1 ? 4 : 1);
      const lift = stroke === current && mic ? mic.amplitude * 255 : 0;
      frame.ink(r, (g + lift) / (lift ? 2 : 1), (b + lift) / (lift ? 2 : 1));
      if (last) frame.line(last.x, last.y, p.x, p.y, th);
      if (th >= 3) frame.oval(p.x, p.y, th / 2, th / 2, 1);
      if (random() > 0.96) {
        frame.ink(rand255(), rand255(), rand255());
        const q = jitter(p, th + 2);
        frame.line(q.x, q.y, q.x + 1, q.y + 1, 1);
      }
      last = p;
    }
  }
}

// 🧮 Sim
function sim({ pen, pens, screen, rec, jump, send, store }) {
  if (mode === "replay") return void stepReplay(screen);
  mic?.poll();

  // Keyboard navigation.
  if (pen && (keys.alt || keys.shift || keys.control || keys.q || keys.e)) view.anchor(pen);
  if (keys.shift || keys.control) view.zoom(keys.control ? 0.998 : 1.002);
  if (keys.q || keys.e) view.rotate(keys.q ? -0.02 : 0.02);

  // The reel camera.
  const handsFree = !current && !lastTwoTouch && (pens?.().length || 0) < 2 &&
    !keys.alt && !keys.shift && !keys.control && !keys.q && !keys.e;
  if (follow && handsFree && score.strokes.length) reframe(screen);

  if (startedAt !== null) recordCamera();

  if (mode !== "record") return;
  if (rec.recording && startedAt === null) {
    startedAt = performance.now();
    bop = true;
  }
  if (!rec.recording || startedAt === null) return;
  progress = (performance.now() - startedAt) / 1000 / duration;
  if (cutting || progress < 1) return;

  lift(); // End any stroke the take cut through.
  cutting = true;
  score.duration = duration;
  score.screen = { width: screen.width, height: screen.height };
  send({ type: "recorder:score", content: score });
  store["wgr:score"] = score; // The latest take, for `wgr replay`.
  store.persist("wgr:score", "local:db");
  rec.cut(() => jump("video"));
}

// ✒ Act
function act($) {
  const { event: e, pen, pens, rec, num } = $;
  if (rec.printProgress > 0 || mode === "replay") return; // Rendering, or watching.

  if (e.is("microphone-connect:success"))
    rec.rolling({ type: "video", pieceName: "wgr", pieceParams: `record~${duration}`, intendedDuration: duration, cleanMode: true });
  if (e.is("microphone-connect:failure")) console.warn("🎤 Microphone refused.");
  if (mode === "record" && !rec.recording) return; // Nothing before the take.

  // 🪐 Keyboard: alt pans, shift and control zoom, q and e rotate.
  for (const key of Object.keys(keys)) {
    if (e.is(`keyboard:down:${key}`)) keys[key] = true;
    if (e.is(`keyboard:up:${key}`)) keys[key] = false;
  }
  if (keys.alt && e.delta && pen) {
    view.anchor(pen);
    view.move(e.delta);
  }

  // 🤏 Two fingers zoom, rotate and pan.
  if (e.is("touch:2")) {
    lift();
    lastTwoTouch = twoTouch($);
    view.anchor(num.p2.floor(lastTwoTouch.mid));
  }
  if ((e.is("draw:1") || e.is("draw:2")) && pen?.multipen) {
    const next = twoTouch($);
    view.anchor(num.p2.floor(next.mid));
    if (lastTwoTouch) {
      view.zoom(next.dist / lastTwoTouch.dist);
      view.rotate(next.rot - lastTwoTouch.rot);
      view.move(num.p2.sub(next.mid, lastTwoTouch.mid));
    }
    lastTwoTouch = next;
    return;
  }
  if (e.is("lift") && pens().length < 2) lastTwoTouch = null;

  // ✏️ One finger draws.
  if (e.is("touch:1") && !lastTwoTouch) {
    const thickness = THICKNESSES[floor(random() * THICKNESSES.length)];
    const color = num.randIntArr(255, 3);
    current = { t: now(), thickness, color, points: [] };
    score.strokes.push(current);
    addPoint(e);
  }
  if (e.is("draw:1") && current) addPoint(e);
  if (e.is("lift:1")) lift();

  if (e.is("keyboard:down:u")) {
    score.strokes.length = 0; // Clear the drawing; the camera track stays.
    current = null;
  }
}

// 💗 Beat
function beat({ sound: { microphone, synth } }) {
  if (!mic && mode === "record") mic = microphone.connect();
  if (!bop) return;
  synth({ tone: 250, beats: 1 / 16, attack: 0.01, decay: 0.1, volume: 1 });
  bop = false;
}

export { boot, paint, sim, act, beat };

// 📚 Library

// ⏯️ Replay: strokes appear when they were drawn and the camera moves as it
// did, fitted to this screen. It loops, with a beat of rest at the end.
function startReplay(code, store, hud) {
  replay = { score: null, at: 0, message: "LOADING" };
  const loaded = (s) => {
    if (!s?.strokes) return void (replay.message = code ? `NO SCORE IN ${code}` : "NO TAKE YET");
    replay.score = s;
    bg = s.bg || bg;
    replay.started = performance.now();
  };
  if (code) {
    hud?.label?.(`wgr ${code}`);
    fetch(`/media/tapes/${code.slice(1)}`)
      .then((r) => (r.ok ? r.arrayBuffer() : Promise.reject(r.status)))
      .then((zip) => zipEntry(zip, "score.json"))
      .then((bytes) => loaded(bytes && JSON.parse(new TextDecoder().decode(bytes))))
      .catch(() => (replay.message = `NO TAPE ${code}`));
  } else if (store["wgr:score"]) loaded(store["wgr:score"]);
  else store.retrieve("wgr:score", "local:db").then(loaded);
}

function stepReplay(screen) {
  const s = replay?.score;
  if (!s) return;
  const length = (s.duration || 15) * 1000;
  const t = (performance.now() - replay.started) % (length + 1000);

  // Strokes so far, cut to the points drawn by `t`.
  score = {
    ...s,
    strokes: s.strokes
      .filter((k) => k.t <= t)
      .map((k) => ({ ...k, points: k.points.filter((p) => p[0] <= t) })),
  };
  current = null;

  // The camera as it was at `t`, then fitted from the take's screen to this one.
  let cam = s.camera[0];
  for (const c of s.camera) if (c[0] <= t) cam = c; else break;
  const from = s.screen || screen;
  const fit = min(screen.width / from.width, screen.height / from.height);
  const [, px, py, scale, rotation, ax, ay] = cam || [0, 0, 0, 1, 0, from.width / 2, from.height / 2];
  view.pan = { x: px, y: py };
  view.scale = scale * fit;
  view.rotation = rotation;
  view.anchorPoint = {
    x: (screen.width - from.width * fit) / 2 + ax * fit,
    y: (screen.height - from.height * fit) / 2 + ay * fit,
  };
  progress = min(1, t / length);
}

function now() {
  return startedAt === null ? 0 : floor(performance.now() - startedAt);
}

function addPoint({ x, y, pressure }) {
  const w = view.unproject(x, y);
  const last = current.points[current.points.length - 1];
  // Points closer than half the stroke's width add nothing.
  if (last && hypot(w.x - last[1], w.y - last[2]) <= current.thickness / 2) return;
  current.points.push([now(), round2(w.x), round2(w.y), round2(pressure ?? 1)]);
}

function lift() {
  if (!current) return;
  if (current.points.length < 2) score.strokes.splice(score.strokes.indexOf(current), 1);
  current = null;
}

let lastCamera = "";
function recordCamera() {
  const c = [view.pan.x, view.pan.y, view.scale, view.rotation, view.anchorPoint.x, view.anchorPoint.y].map(round2);
  const key = c.join();
  if (key === lastCamera) return;
  lastCamera = key;
  score.camera.push([now(), ...c]);
}

// Ease the view so the drawing so far sits centred, filling REFRAME_FILL of
// the short side of the screen.
function reframe(screen) {
  let x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity;
  for (const s of score.strokes)
    for (const p of s.points) {
      x0 = min(x0, p[1]); y0 = min(y0, p[2]);
      x1 = max(x1, p[1]); y1 = max(y1, p[2]);
    }
  if (x0 === Infinity) return;
  const side = min(screen.width, screen.height) * REFRAME_FILL;
  const target = clamp(side / max(x1 - x0, y1 - y0, 1), 0.5, 3);
  view.anchor({ x: floor(screen.width / 2), y: floor(screen.height / 2) });
  // With the anchor at the centre, a pan of -centre puts the drawing there.
  view.pan.x += (-(x0 + x1) / 2 - view.pan.x) * REFRAME_EASE;
  view.pan.y += (-(y0 + y1) / 2 - view.pan.y) * REFRAME_EASE;
  view.scale += (target - view.scale) * REFRAME_EASE;
}

function twoTouch({ pens, num: { p2 } }) {
  const a = pens(1);
  const b = Object.keys(pens()).length > 1 ? pens(2) : a;
  return { mid: p2.mid(a, b), dist: p2.dist(a, b), rot: p2.angle(a, b) };
}

function jitter(p, spread) {
  return { x: p.x + (random() * 2 - 1) * spread, y: p.y + (random() * 2 - 1) * spread };
}

const rand255 = () => floor(random() * 256);
const round2 = (n) => Math.round(n * 100) / 100;
const clamp = (n, lo, hi) => min(hi, max(lo, n));

// The performer's camera. screen = anchor + scale · rotate(world + pan)
class View {
  pan = { x: 0, y: 0 };
  scale = 1;
  rotation = 0;
  anchorPoint = { x: 0, y: 0 };

  // Pan by a screen-space amount.
  move({ x, y }) {
    const c = Math.cos(-this.rotation), s = Math.sin(-this.rotation);
    this.pan.x += (x * c - y * s) / this.scale;
    this.pan.y += (x * s + y * c) / this.scale;
  }

  rotate(angle) {
    this.rotation += angle;
  }

  zoom(amount) {
    this.scale *= amount;
  }

  // Move the pivot without moving the picture.
  anchor({ x, y }) {
    this.move({ x: floor(this.anchorPoint.x - x), y: floor(this.anchorPoint.y - y) });
    this.anchorPoint = { x, y };
  }

  project(x, y) {
    const wx = (x + this.pan.x) * this.scale, wy = (y + this.pan.y) * this.scale;
    const c = Math.cos(this.rotation), s = Math.sin(this.rotation);
    return { x: this.anchorPoint.x + wx * c - wy * s, y: this.anchorPoint.y + wx * s + wy * c };
  }

  unproject(x, y) {
    const dx = (x - this.anchorPoint.x) / this.scale, dy = (y - this.anchorPoint.y) / this.scale;
    const c = Math.cos(-this.rotation), s = Math.sin(-this.rotation);
    return { x: dx * c - dy * s - this.pan.x, y: dx * s + dy * c - this.pan.y };
  }
}
