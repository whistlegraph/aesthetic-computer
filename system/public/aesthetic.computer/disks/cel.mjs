// Cel, 2026.12.27
// Draw one part of a toon by hand. The strokes save as a symbol the toon
// player loads, so `cel~wing` draws and keeps the symbol called wing.

import {
  SIZE, INK, LIMITS, thin, drawMarks, perform, symbolProblems, writeSymbol, readSymbol,
} from "../lib/toon-marks.mjs";

const { min, max, floor, round, PI } = Math;
const paper = "#fff6df", milk = "#fffef4", gold = "#ffdc31", red = "#ff4054";
const palette = [INK, paper, milk, gold, "#ff953d", red, "#ff90b0", "#3257ec", "#9be9ff", "#88dfbf", "#339e9c"];
const sizes = [4, 7, 12];
const tools = ["fill", ...sizes, "undo", "clear", "pivot", "play", "save"];
const centre = () => [SIZE / 2, SIZE / 2];

// `cel~Left Wing` keeps left-wing: a symbol's name is a short lowercase word.
export function named(word = "") {
  return String(word).toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-+|-+$/g, "").slice(0, LIMITS.name) || "cel";
}

// The 640 stage is a centred square in whatever the controls leave free.
export function fit(w, h, bar = 0) {
  const side = max(1, min(w, h - bar));
  return { x: (w - side) / 2, y: (h - bar - side) / 2, k: side / SIZE };
}
export const toStage = ({ x, y, k }, px, py) => [(px - x) / k, (py - y) / k];
export const onStage = ([x, y]) => x >= 0 && y >= 0 && x <= SIZE && y <= SIZE;

// Heading up the page whistles higher: G4 at the foot, G6 at the top.
export const pitch = y => 392 * 4 ** (1 - min(1, max(0, y / SIZE)));

// One row of controls along the bottom, or swatches over tools on a phone.
// The line above them is for a word about what just happened.
export function layout(w, h, rows = [palette.length, tools.length]) {
  const all = rows.reduce((a, b) => a + b, 0), pad = 2, word = 12;
  if ((w - pad * 2) / all >= 16) rows = [all];
  const tall = max(16, min(26, round(w / 8)));
  const bar = word + rows.length * (tall + pad) + pad;
  const boxes = [];
  rows.forEach((count, row) => {
    const wide = max(1, min(30, floor((w - pad * 2) / count)));
    const x = round((w - wide * count) / 2), y = h - bar + word + row * (tall + pad);
    for (let i = 0; i < count; i++) boxes.push([x + i * wide, y, wide, tall]);
  });
  return { bar, boxes, word: h - bar };
}

let name, parts, pivot, color, fill, width; // The drawing, and the pen that draws it.
let stroke, t0, lifted; // The stroke under the pen, when the drawing began, when the pen last left.
let aiming, sure, playing, ends, note;
let stage, wordY, controls, voice, fallback;

export function meta() {
  return {
    title: "Cel · AC Toons",
    desc: "Draw a toon part by hand in bold ink and flat colour, then save it as a symbol.",
  };
}

export function boot({ params = [], store, ui, geo, screen, needsPaint }) {
  name = named(params[0]);
  parts = [];
  pivot = centre();
  color = INK;
  width = 7;
  fill = aiming = sure = false;
  stroke = t0 = playing = fallback = null;
  lifted = -Infinity;
  note = "";
  controls = [...palette, ...tools].map(id => ({ id, btn: new ui.Button(0, 0, 1, 1) }));
  for (const { btn } of controls) btn.noRolloverActivation = true; // A drag that slides onto a control is not a tap.
  place(screen, geo);
  const key = "cel:" + name;
  const open = saved => {
    if (saved?.name !== name || parts.length || stroke) return; // Never draw over a hand that has begun.
    try { ({ parts, pivot } = readSymbol(saved)); } catch { return; } // An old save is no drawing.
    needsPaint();
  };
  if (store[key]) open(store[key]);
  else store.retrieve(key).then(open, () => {});
}

function place({ width: w, height: h }, geo) {
  const { bar, boxes, word } = layout(w, h);
  stage = fit(w, h, bar);
  wordY = word;
  controls.forEach((c, i) => (c.btn.box = new geo.Box(...boxes[i])));
}

// Kept after every stroke, not only on save: a stray tap on the corner label loses nothing.
function keep(store) {
  const key = "cel:" + name;
  if (!parts.length) return store.delete(key);
  store[key] = JSON.parse(writeSymbol({ name, pivot, parts }));
  store.persist(key);
}

// A mark is a gesture that sounds: one quiet whistle follows the pen.
function sing(sound, y) {
  if (voice) return voice.update?.({ tone: pitch(y), duration: 0.06 });
  voice = sound?.synth?.({ type: "whistle", tone: pitch(y), duration: "🔁", attack: 0.04, volume: 0.15 });
}
function hush() {
  voice?.kill?.(0.08);
  voice = null;
}

function mark(e) {
  const [x, y] = toStage(stage, e.preciseX ?? e.x, e.preciseY ?? e.y);
  // Only a pen reports how hard it presses. A mouse says 1 and a finger says anything.
  const p = e.device === "pen" && e.pressure > 0 ? e.pressure : 0.5;
  return [min(SIZE, max(0, x)), min(SIZE, max(0, y)), p, round(performance.now() - t0)];
}

function begin(e, sound) {
  // A drawing reopened or undone picks its clock up a beat after its last mark.
  if (!parts.length) t0 = performance.now();
  else if (t0 === null) t0 = performance.now() - parts.at(-1).marks.at(-1)[3] - 350;
  stroke = { marks: [mark(e)], color: fill ? INK : color, width, fill: fill ? color : null };
  sure = false;
  playing = null;
  note = "";
  sing(sound, stroke.marks[0][1]);
}

function end(store) {
  hush();
  let marks = thin(stroke.marks);
  for (let apart = 2; marks.length > LIMITS.points; apart *= 1.5) marks = thin(stroke.marks, apart); // A very long scribble.
  parts.push({ ...stroke, marks });
  stroke = null;
  lifted = performance.now();
  keep(store);
}

const tool = {
  fill() { fill = !fill; },
  undo({ store }) {
    parts.pop();
    t0 = null;
    keep(store);
  },
  clear({ store }, was) {
    sure = !was.sure;
    if (sure) return (note = "tap clear again to erase");
    parts = [];
    pivot = centre();
    t0 = null;
    keep(store);
  },
  pivot() {
    aiming = !aiming;
    if (aiming) note = "tap the page to set the pivot";
  },
  play(_, was) {
    if (was.playing !== null || !parts.length) return;
    playing = performance.now();
    ends = Infinity; // Until the first painted frame says how long the drawing runs.
  },
  save({ download, store }) {
    const text = writeSymbol({ name, pivot, parts });
    const [problem] = symbolProblems(JSON.parse(text));
    if (problem) return (note = problem);
    download(name + ".toon-symbol.json", text);
    keep(store);
    note = "saved " + name + ".toon-symbol.json";
  },
};

function press(id, $) {
  const was = { sure, playing };
  sure = false;
  playing = null;
  note = "";
  if (typeof id === "number") width = id;
  else if (id[0] === "#") color = id;
  else tool[id]($, was);
}

export function act({ event: e, screen, sound, pens, needsPaint, download, store, geo }) {
  if (e.is("reframed")) {
    place(screen, geo);
    return needsPaint();
  }
  // A stroke that wanders over the controls belongs to the stroke.
  if (!stroke) for (const { id, btn } of controls) {
    btn.act(e, {
      down: () => { needsPaint(); },
      push: () => {
        press(id, { download, store });
        needsPaint();
      },
      cancel: () => { needsPaint(); },
    }, pens?.());
  }
  if (stroke && (e.is("lift:1") || e.is("ui:cancel-interactions"))) {
    end(store);
    return needsPaint();
  }
  if (stroke && e.is("draw:1")) {
    stroke.marks.push(mark(e));
    sing(sound, stroke.marks.at(-1)[1]);
    return needsPaint();
  }
  if (!e.is("touch:1") || e.hudButtonActive) return;
  const [x, y] = toStage(stage, e.x, e.y);
  if (!onStage([x, y])) return;
  if (aiming) {
    pivot = [round(x), round(y)];
    aiming = false;
    note = "";
    keep(store);
  } else begin(e, sound);
  needsPaint();
}

export function sim({ needsPaint }) {
  const now = performance.now();
  if (playing !== null && now - playing > ends) playing = null;
  else if (playing === null && now - lifted > 500) return; // Dry and still.
  needsPaint();
}

// Icons in a 20 unit box around the middle of a control.
const icons = {
  fill(g) { // A closed shape in the chosen colour, or an open line.
    if (fill) g.arc(0, 0, 5.5, 0, 2 * PI), (g.fillStyle = color), g.fill();
    else g.moveTo(-7, 3), g.quadraticCurveTo(-3.5, -9, 0, 0), g.quadraticCurveTo(3.5, 9, 7, -3);
    g.stroke();
  },
  undo(g) {
    g.moveTo(6, 5);
    g.lineTo(6, -1);
    g.quadraticCurveTo(6, -4, 3, -4);
    g.lineTo(-5, -4);
    g.moveTo(-2, -7.5);
    g.lineTo(-5.5, -4);
    g.lineTo(-2, -0.5);
    g.stroke();
  },
  clear(g) {
    for (const s of [1, -1]) g.moveTo(-5, -5 * s), g.lineTo(5, 5 * s);
    g.stroke();
  },
  pivot(g) {
    g.moveTo(-7, 0), g.lineTo(7, 0), g.moveTo(0, -7), g.lineTo(0, 7);
    g.moveTo(3.2, 0), g.arc(0, 0, 3.2, 0, 2 * PI);
    g.stroke();
  },
  play(g) {
    if (playing !== null) g.rect(-4.5, -4.5, 9, 9);
    else g.moveTo(-4, -6), g.lineTo(6, 0), g.lineTo(-4, 6), g.closePath();
    g.fill();
    g.stroke();
  },
  save(g) {
    g.moveTo(0, -7), g.lineTo(0, 2), g.moveTo(-4, -2), g.lineTo(0, 2), g.lineTo(4, -2);
    g.moveTo(-6, 6.5), g.lineTo(6, 6.5);
    g.stroke();
  },
};

function control(g, { id, btn }) {
  const { x, y, w, h } = btn.box, swatch = id[0] === "#";
  const on = id === color || id === width || (id === "pivot" && aiming) || (id === "play" && playing !== null);
  const raise = swatch && on ? 3 : 0, sink = btn.down ? 1 : 0;
  g.save();
  g.lineWidth = 1;
  g.strokeStyle = milk; // The ink swatch has to show on the dark.
  g.fillStyle = swatch ? id : id === "clear" && sure ? red : on ? gold : milk;
  g.beginPath();
  g.rect(x + 1, y + 1 - raise + sink, w - 2, h - 2 + raise);
  g.fill();
  g.stroke();
  g.translate(x + w / 2, y + h / 2 - raise / 2 + sink);
  g.scale(min(w, h) / 20, min(w, h) / 20);
  g.lineWidth = 2.4;
  g.strokeStyle = INK;
  g.fillStyle = id === INK ? milk : INK;
  g.beginPath();
  if (typeof id === "number") g.arc(0, 0, id * 0.5, 0, 2 * PI), g.fill();
  else if (!swatch) icons[id](g);
  else if (on) g.arc(0, 0, 2.6, 0, 2 * PI), g.fill();
  g.restore();
}

function picture(g, { width: w, height: h }) {
  const { x, y, k } = stage, now = performance.now();
  g.save();
  g.lineCap = g.lineJoin = "round";
  g.fillStyle = INK;
  g.fillRect(0, 0, w, h);
  g.fillStyle = paper;
  g.fillRect(x, y, SIZE * k, SIZE * k);

  g.save();
  g.beginPath();
  g.rect(x, y, SIZE * k, SIZE * k);
  g.clip();
  g.translate(x, y);
  g.scale(k, k);
  if (playing !== null) ends = perform(g, { parts }, now - playing);
  else {
    // The last stroke stays wet for a moment after the pen leaves it.
    const wet = max(0, 1 - (now - lifted) / 400);
    parts.forEach((part, i) => drawMarks(g, part, { wet: i === parts.length - 1 ? wet : 0 }));
    if (stroke) drawMarks(g, { ...stroke, fill: null }, { wet: 1 });
  }
  const [px, py] = pivot;
  g.globalAlpha = aiming ? 1 : 0.3;
  g.strokeStyle = aiming ? red : INK;
  g.lineWidth = aiming ? 4 : 2.5;
  g.beginPath();
  g.moveTo(px - 20, py), g.lineTo(px + 20, py), g.moveTo(px, py - 20), g.lineTo(px, py + 20);
  g.stroke();
  g.restore();

  for (const c of controls) control(g, c);
  g.fillStyle = milk;
  g.font = "9px monospace";
  g.textBaseline = "middle";
  g.fillText(note || name + (parts.length ? " · " + parts.length : " · draw on the page"), 4, wordY + 6, w - 8);
  g.restore();
}

// Without the HD layer (a preview, an old device) the same picture goes to the pixel buffer.
function pixels(screen, paintCel) {
  const { width: w, height: h } = screen;
  if (!fallback || fallback.canvas.width !== w || fallback.canvas.height !== h) {
    fallback = new OffscreenCanvas(w, h).getContext("2d", { willReadFrequently: true });
  }
  paintCel(fallback);
  screen.pixels.set(fallback.getImageData(0, 0, w, h).data);
}

export function paint({ hd, screen, wipe }) {
  const layer = hd?.();
  if (layer) {
    wipe(25, 24, 53);
    picture(layer.ctx, screen);
  } else pixels(screen, g => picture(g, screen));
  return false; // The picture holds until act or sim asks for another.
}

export function leave() {
  hush();
  stroke = fallback = null;
}
