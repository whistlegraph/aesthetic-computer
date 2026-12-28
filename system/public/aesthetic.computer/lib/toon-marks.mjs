// Marks: strokes drawn by hand into a toon.
//
// A symbol is a drawing with a pivot, saved as data and reused like a Flash
// symbol. Its parts are strokes in the bold cel look: an even ink line with
// round ends, and a flat colour inside when the stroke closes a shape.
//
//   { format: "ac.toon.symbol", version: 1, name, size: 640, pivot: [x, y],
//     parts: [{ marks: [[x, y, p, ms], …], color, width, fill }] }
//
// marks   Where the pen went, in stage units (a 640 square), with pressure
//         0–1 and milliseconds since the first touch of the whole drawing.
//         The time is what lets a drawing be performed again at its own pace.
// color   The line. `fill` is the colour inside a closed shape, or null for
//         an open line. A filled part closes back to its first point.
//
// Nothing here runs code from a file, and it imports nothing, so the same
// module draws in the piece, the offline player and the movie renderer.

export const SYMBOL = "ac.toon.symbol", VERSION = 1, SIZE = 640;
export const INK = "#191835";
export const LIMITS = Object.freeze({ parts: 400, points: 2000, name: 40 });

const hex = /^#[0-9a-f]{6}$/i;
const round = n => Math.round(n * 10) / 10;

/** Drop points that crowd the one before them. The ends always stay. */
export function thin(marks, apart = 1.2) {
  if (marks.length < 3) return marks.slice();
  const out = [marks[0]];
  for (let i = 1; i < marks.length - 1; i++) {
    const [x, y] = out[out.length - 1];
    if (Math.hypot(marks[i][0] - x, marks[i][1] - y) >= apart) out.push(marks[i]);
  }
  out.push(marks[marks.length - 1]);
  return out;
}

/** Lay a smooth path through the marks: curves that pass through each midpoint. */
export function trace(g, marks, closed = false, count = marks.length) {
  const n = Math.max(1, Math.min(marks.length, count));
  g.beginPath();
  g.moveTo(marks[0][0], marks[0][1]);
  if (n === 1) g.lineTo(marks[0][0] + 0.01, marks[0][1]);
  for (let i = 1; i < n - 1; i++) {
    const [x, y] = marks[i], [nx, ny] = marks[i + 1];
    g.quadraticCurveTo(x, y, (x + nx) / 2, (y + ny) / 2);
  }
  if (n > 1) g.lineTo(marks[n - 1][0], marks[n - 1][1]);
  if (closed) g.closePath();
}

/**
 * Draw one part. `upto` is how much of the stroke has been drawn, 0–1.
 * `wet` darkens the line while the pen is still on it; the colour comes up as
 * it dries. A fill appears once its outline is whole.
 */
export function drawMarks(g, part, { upto = 1, wet = 0 } = {}) {
  const marks = part.marks;
  if (!marks?.length || upto <= 0) return;
  const whole = upto >= 1, count = whole ? marks.length : Math.max(1, Math.ceil(marks.length * upto));
  g.save();
  g.lineCap = g.lineJoin = "round";
  if (part.fill && whole) {
    trace(g, marks, true);
    g.globalAlpha = 1 - wet;
    g.fillStyle = part.fill;
    g.fill();
    g.globalAlpha = 1;
  }
  trace(g, marks, Boolean(part.fill) && whole, count);
  g.lineWidth = part.width ?? 7;
  g.strokeStyle = part.color || INK;
  g.stroke();
  if (wet > 0) {
    g.globalAlpha = wet * 0.55;
    g.strokeStyle = "#000";
    g.stroke();
  }
  g.restore();
}

/** When each part starts and ends, in ms, with long pauses between strokes closed up. */
export function schedule(parts, { pause = 350 } = {}) {
  let clock = 0, last = null;
  return parts.map(part => {
    const first = part.marks[0]?.[3] ?? 0, final = part.marks[part.marks.length - 1]?.[3] ?? first;
    if (last !== null) clock += Math.min(pause, Math.max(0, first - last));
    const from = clock;
    clock += Math.max(60, final - first);
    last = final;
    return { from, to: clock };
  });
}

/** Draw a symbol as it was drawn: `ms` since the performance began. Past the end it is simply the drawing. */
export function perform(g, symbol, ms = Infinity, { dry = 400 } = {}) {
  const times = schedule(symbol.parts);
  symbol.parts.forEach((part, i) => {
    const { from, to } = times[i];
    if (ms <= from) return;
    const upto = Math.min(1, (ms - from) / (to - from));
    const wet = upto < 1 ? 1 : Math.max(0, 1 - (ms - to) / dry);
    drawMarks(g, part, { upto, wet });
  });
  return times.length ? times[times.length - 1].to + dry : 0;
}

/** Everything wrong with a symbol, as sentences a person or a model can act on. Empty when it is sound. */
export function symbolProblems(raw) {
  if (!raw || typeof raw !== "object" || Array.isArray(raw)) return ["A symbol is a JSON object."];
  const problems = [];
  if (raw.format !== SYMBOL) problems.push(`format must be "${SYMBOL}".`);
  if (raw.version !== VERSION) problems.push(`version must be ${VERSION}.`);
  if (typeof raw.name !== "string" || !/^[a-z0-9][a-z0-9-]*$/.test(raw.name) || raw.name.length > LIMITS.name) {
    problems.push("name is a short lowercase word: letters, digits and hyphens.");
  }
  if (!Array.isArray(raw.pivot) || raw.pivot.length !== 2 || !raw.pivot.every(Number.isFinite)) problems.push("pivot is [x, y].");
  if (!Array.isArray(raw.parts) || !raw.parts.length) return [...problems, "parts is empty: a symbol has at least one stroke."];
  if (raw.parts.length > LIMITS.parts) problems.push(`At most ${LIMITS.parts} parts.`);
  raw.parts.slice(0, LIMITS.parts).forEach((part, i) => {
    const where = `parts[${i}]`;
    if (!Array.isArray(part?.marks) || !part.marks.length) return problems.push(`${where} has no marks.`);
    if (part.marks.length > LIMITS.points) problems.push(`${where} has more than ${LIMITS.points} marks.`);
    if (!part.marks.every(m => Array.isArray(m) && m.length >= 2 && m.slice(0, 4).every(Number.isFinite))) {
      problems.push(`${where}: every mark is [x, y, pressure, ms] in numbers.`);
    }
    if (part.color !== undefined && !hex.test(part.color)) problems.push(`${where}: color is a #rrggbb hex.`);
    if (part.fill != null && !hex.test(part.fill)) problems.push(`${where}: fill is a #rrggbb hex or null.`);
    if (part.width !== undefined && !(part.width > 0 && part.width <= 60)) problems.push(`${where}: width is between 0 and 60.`);
  });
  return problems;
}

/** A symbol as the text of its file. Numbers are rounded; nothing else is touched. */
export function writeSymbol({ name, pivot = [SIZE / 2, SIZE / 2], parts }) {
  return JSON.stringify({
    format: SYMBOL, version: VERSION, name, size: SIZE, pivot: pivot.map(round),
    parts: parts.map(({ marks, color = INK, width = 7, fill = null }) => ({
      color, width, fill, marks: marks.map(([x, y, p = 0.5, ms = 0]) => [round(x), round(y), Math.round(p * 100) / 100, Math.round(ms)]),
    })),
  });
}

/** Read a symbol file, or throw with what is wrong with it. */
export function readSymbol(text) {
  const raw = typeof text === "string" ? JSON.parse(text) : text;
  const problems = symbolProblems(raw);
  if (problems.length) throw Error(problems.join(" "));
  return raw;
}
