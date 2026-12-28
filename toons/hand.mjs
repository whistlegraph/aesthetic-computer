// A drawing hand for AC Toons, read from @jeffrey's own pages: one thin wobbly
// pencil contour that overshoots where it closes, colour scribbled inside the
// line and stopping short of it, bare paper everywhere else, and lettering in
// the same stroke as the picture. Every mark takes a seed. Hold the seed and
// the line holds; change it on twos and the line boils.

const { PI, sin, cos, hypot, atan2, floor, min, max } = Math;

export const graphite = "#2a2a33", red = "#e8262b", yellow = "#ffe81a", blue = "#2b46d8";
export const green = "#2f9e44", pink = "#ff7fb2", orange = "#ff8a1f", lilac = "#b79bf0";

export function rng(seed) {
  let a = (seed * 2654435761) >>> 0 || 1;
  return () => {
    a = (a + 0x6d2b79f5) >>> 0;
    let t = a;
    t = Math.imul(t ^ (t >>> 15), t | 1);
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

// A smooth path through the given points, sampled every few pixels.
export function curve(points, closed = false, step = 5) {
  const n = points.length, out = [];
  const at = i => closed ? points[(i % n + n) % n] : points[min(n - 1, max(0, i))];
  for (let i = 0; i < (closed ? n : n - 1); i++) {
    const [p0, p1, p2, p3] = [at(i - 1), at(i), at(i + 1), at(i + 2)];
    const count = max(2, Math.ceil(hypot(p2[0] - p1[0], p2[1] - p1[1]) / step));
    for (let k = 0; k < count; k++) {
      const t = k / count, t2 = t * t, t3 = t2 * t;
      out.push([0, 1].map(j => 0.5 * (2 * p1[j] + (p2[j] - p0[j]) * t +
        (2 * p0[j] - 5 * p1[j] + 4 * p2[j] - p3[j]) * t2 + (3 * p1[j] - p0[j] - 3 * p2[j] + p3[j]) * t3)));
    }
  }
  out.push(closed ? out[0].slice() : points[n - 1].slice());
  return out;
}

// Straight runs between corners, sampled so they can wobble too.
export function line(points, step = 5) {
  const out = [];
  for (let i = 0; i < points.length - 1; i++) {
    const [a, b] = [points[i], points[i + 1]];
    const count = max(1, Math.ceil(hypot(b[0] - a[0], b[1] - a[1]) / step));
    for (let k = 0; k < count; k++) out.push([a[0] + (b[0] - a[0]) * k / count, a[1] + (b[1] - a[1]) * k / count]);
  }
  out.push(points[points.length - 1].slice());
  return out;
}

// The hand drifts slowly (held by `seed`) and trembles quickly (`boil`).
export function wobble(path, { seed = 1, boil = 0, amp = 1.7, calm = false } = {}) {
  const r = rng(seed), b = rng(seed * 31 + boil * 7919 + 5);
  const p1 = r() * 6.28, p2 = r() * 6.28, f1 = 0.045 + r() * 0.03, f2 = 0.16 + r() * 0.08;
  const q1 = b() * 6.28, q2 = b() * 6.28;
  let s = 0;
  return path.map((p, i) => {
    const a = path[max(0, i - 1)], c = path[min(path.length - 1, i + 1)];
    const dx = c[0] - a[0], dy = c[1] - a[1], d = hypot(dx, dy) || 1;
    if (i) s += hypot(p[0] - a[0], p[1] - a[1]);
    const off = calm ? amp * (sin(s * f1 * 0.4 + p1) + 0.3 * sin(s * 0.03 + q1))
      : amp * (sin(s * f1 + p1) + 0.45 * sin(s * f2 + p2)) + amp * 0.42 * (sin(s * 0.21 + q1) + sin(s * 0.083 + q2));
    return [p[0] - dy / d * off, p[1] + dx / d * off];
  });
}

// One pencil stroke. Pressure rises and falls along it, and a lighter second
// pass sits a hair off the first the way graphite does on toothy paper.
export function pencil(g, path, { color = graphite, width = 3, seed = 1, boil = 0, amp = 1.7, alpha = 0.9, upto = 1 } = {}) {
  const w = wobble(path, { seed, boil, amp });
  const end = max(2, floor(w.length * upto));
  const r = rng(seed + 99), ph = r() * 6.28, fr = 0.05 + r() * 0.05;
  g.save();
  g.lineCap = g.lineJoin = "round";
  g.strokeStyle = color;
  for (let pass = 0; pass < 2; pass++) {
    const shift = pass ? 0.7 : 0;
    for (let i = 0; i < end - 1; i += 3) {
      const press = 0.78 + 0.22 * sin(i * fr + ph) + (pass ? -0.2 : 0);
      g.globalAlpha = alpha * (pass ? 0.35 : 1) * min(1, 0.8 + 0.2 * press);
      g.lineWidth = width * press;
      g.beginPath();
      g.moveTo(w[i][0] + shift, w[i][1] - shift);
      for (let k = i + 1; k <= min(end - 1, i + 3); k++) g.lineTo(w[k][0] + shift, w[k][1] - shift);
      g.stroke();
    }
  }
  g.restore();
  return w[end - 1];
}

// A closed outline the way it gets drawn: round once and on past the start.
export function outline(g, points, opts = {}) {
  const path = curve(points, true, opts.step);
  const past = path.slice(0, max(2, floor(path.length * (opts.past ?? 0.045))));
  return pencil(g, [...path, ...past.map(([x, y], i) => [x + 0.35 * i, y - 0.25 * i])], opts);
}

// Colour laid down in one back-and-forth scribble that stays inside the shape
// and leaves the paper showing between passes.
export function scribble(g, points, { color = red, gap = 7, angle = -0.9, seed = 1, boil = 0, alpha = 0.82,
  inset = 0.9, closed = true, weight = 0.72, cross = true } = {}) {
  const path = closed ? curve(points, true) : points;
  let cx = 0, cy = 0, x0 = 1e9, y0 = 1e9, x1 = -1e9, y1 = -1e9;
  for (const [x, y] of path) { cx += x; cy += y; x0 = min(x0, x); y0 = min(y0, y); x1 = max(x1, x); y1 = max(y1, y); }
  cx /= path.length; cy /= path.length;
  const reach = hypot(x1 - x0, y1 - y0) / 2 + gap;
  g.save();
  g.beginPath();
  path.forEach(([x, y], i) => g[i ? "lineTo" : "moveTo"](cx + (x - cx) * inset, cy + (y - cy) * inset));
  g.closePath();
  g.clip();
  g.lineCap = g.lineJoin = "round";
  g.strokeStyle = color;
  for (let pass = 0; pass < (cross ? 2 : 1); pass++) {
    const r = rng(seed + pass * 17 + boil * 13), a = angle + pass * 0.5;
    const ux = cos(a), uy = sin(a), vx = -uy, vy = ux;
    g.globalAlpha = alpha * (pass ? 0.4 : 1);
    g.lineWidth = gap * weight;
    g.beginPath();
    let k = 0;
    for (let t = -reach; t <= reach; t += gap, k++) {
      const jitter = (r() - 0.5) * gap * 0.7, side = k % 2 ? 1 : -1;
      const far = reach * (0.86 + r() * 0.14);
      const x = cx + vx * (t + jitter) + ux * far * side, y = cy + vy * (t + jitter) + uy * far * side;
      g[k ? "lineTo" : "moveTo"](x, y);
    }
    g.stroke();
  }
  g.restore();
}

import { glyphs, round, advance, inset, measure } from "../system/public/aesthetic.computer/lib/toon-letters.mjs";
export { measure };

// Letters bounce a little off the baseline and lean, like notes in a margin.
export function letter(g, text, x, y, size, opts = {}) {
  const unit = size / 6, seed = opts.seed ?? 1, r = rng(seed * 3 + 11);
  const anchor = opts.align === "center" ? -measure(text, size) / 2 : 0;
  let pen = x + anchor, n = 0;
  for (const ch of text.toUpperCase()) {
    const strokes = glyphs[ch];
    const lift = (r() - 0.5) * unit * 0.7, lean = (r() - 0.5) * 0.09;
    if (strokes) strokes.forEach((stroke, i) => {
      const pts = stroke.map(([u, v]) => [pen + (u + inset(ch) + (6 - v) * lean) * unit, y + lift + (v - 6) * unit]);
      const path = round.has(ch) && pts.length > 3 ? curve(pts, false, 4) : line(pts, 4);
      pencil(g, path, { amp: unit * 0.16, width: opts.width ?? max(2, size * 0.085), ...opts, seed: seed + n * 13 + i });
    });
    pen += advance(ch) * unit;
    n++;
  }
  return pen;
}

// The Whistlegraph wordmark's way: fat round marker letters, each its own
// colour, each inside a black line.
export function fat(g, text, x, y, size, { colors = [pink, red, blue, orange, lilac, "#19e3ff", green], seed = 1, boil = 0, align } = {}) {
  const unit = size / 6, r = rng(seed * 5 + 3);
  let pen = x + (align === "center" ? -measure(text, size) * 1.12 / 2 : 0), n = 0;
  for (const ch of text.toUpperCase()) {
    const strokes = glyphs[ch], lift = (r() - 0.5) * unit, turn = (r() - 0.5) * 0.12;
    if (strokes) for (const layer of [0, 1]) strokes.forEach((stroke, i) => {
      const pts = stroke.map(([u, v]) => {
        const lx = (u + inset(ch) - 2) * unit, ly = (v - 3) * unit;
        return [pen + 2 * unit + lx * cos(turn) - ly * sin(turn), y - 3 * unit + lift + lx * sin(turn) + ly * cos(turn)];
      });
      const path = wobble(round.has(ch) && pts.length > 3 ? curve(pts, false, 4) : line(pts, 4),
        { seed: seed + n * 13 + i, boil, amp: unit * 0.16, calm: true });
      g.save();
      g.lineCap = g.lineJoin = "round";
      g.strokeStyle = layer ? colors[n % colors.length] : "#111";
      g.lineWidth = unit * (layer ? 1.25 : 1.95);
      g.beginPath();
      path.forEach(([px, py], k) => g[k ? "lineTo" : "moveTo"](px, py));
      g.stroke();
      g.restore();
    });
    pen += advance(ch) * unit * 1.12;
    n++;
  }
}

// A ruled notebook sheet as it comes off a scanner: blue rules that are not
// quite level, a soft grey edge, and the last page showing through.
export function notebook(g, w, h, { seed = 4, rule = 44, top = 96 } = {}) {
  const r = rng(seed);
  g.fillStyle = "#fbfbf7";
  g.fillRect(0, 0, w, h);
  g.save();
  g.globalAlpha = 0.03;
  g.lineCap = g.lineJoin = "round";
  for (let i = 0; i < 7; i++) {
    const pts = Array.from({ length: 6 }, () => [r() * w, r() * h]);
    g.strokeStyle = [blue, green, red, graphite][i % 4];
    g.lineWidth = 9 + r() * 14;
    g.beginPath();
    curve(pts, false, 9).forEach(([x, y], k) => g[k ? "lineTo" : "moveTo"](x, y));
    g.stroke();
  }
  g.restore();
  for (let y = top, i = 0; y < h - 20; y += rule, i++) {
    g.save();
    g.globalAlpha = 0.5 + r() * 0.25;
    g.strokeStyle = "#8fa3ea";
    g.lineWidth = 1.6;
    g.beginPath();
    g.moveTo(0, y + (r() - 0.5) * 1.4);
    g.lineTo(w, y + (r() - 0.5) * 1.4 + w * 0.0012);
    g.stroke();
    g.restore();
  }
  const edge = g.createRadialGradient(w / 2, h / 2, min(w, h) * 0.5, w / 2, h / 2, hypot(w, h) * 0.56);
  edge.addColorStop(0, "rgba(120,120,130,0)");
  edge.addColorStop(1, "rgba(120,120,130,0.16)");
  g.fillStyle = edge;
  g.fillRect(0, 0, w, h);
}

// A caption box in the manner of the notebook pages: ruled twice in red
// pencil, words inside in graphite capitals.
export function caption(g, rows, cx, cy, size, { seed = 7, boil = 0, color = red, ink = graphite, fill = "#fbfbf7" } = {}) {
  const wide = max(...rows.map(row => measure(row, size))) + size * 1.6;
  const tall = rows.length * size * 1.55 + size * 0.9;
  const box = [[cx - wide / 2, cy - tall / 2], [cx + wide / 2, cy - tall / 2], [cx + wide / 2, cy + tall / 2],
    [cx - wide / 2, cy + tall / 2], [cx - wide / 2, cy - tall / 2], [cx - wide / 2 + 30, cy - tall / 2 - 3]];
  g.save();
  g.fillStyle = fill;
  g.globalAlpha = 0.93;
  g.fillRect(cx - wide / 2, cy - tall / 2, wide, tall);
  g.restore();
  pencil(g, line(box), { color, width: 4.2, seed, boil, amp: 2.2 });
  pencil(g, line(box.map(([x, y]) => [x + 4, y + 5])), { color, width: 2.6, seed: seed + 1, boil, amp: 2.6, alpha: 0.6 });
  rows.forEach((row, i) => letter(g, row, cx, cy - tall / 2 + size * 0.45 + (i + 1) * size * 1.5 - size * 0.25, size,
    { align: "center", color: ink, seed: seed + 40 + i * 9, boil }));
}

export const turn = ([x, y], a, [ox, oy] = [0, 0], s = 1) =>
  [ox + (x * cos(a) - y * sin(a)) * s, oy + (x * sin(a) + y * cos(a)) * s];
export const place = (points, origin, s = 1, a = 0) => points.map(p => turn(p, a, origin, s));
export const heading = (a, b) => atan2(b[1] - a[1], b[0] - a[0]);
export { PI };
