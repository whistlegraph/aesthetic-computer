import { SUN, MOON, MIRROR, noise, finished, duration } from "./meadow.mjs";
import {
  pen,
  ink,
  paper,
  peach,
  rose,
  lemon,
  olive,
  blue,
  violet,
  tau,
  unit,
  ease,
} from "./pen.mjs";

const { cos, sin, min, max, sqrt, PI } = Math;

// Sow each press where it happened in the minute. During play this is the
// hem of the progress line. On the print the seeds flower along the edge.
export function rhythm(p, g, left, y, width, r) {
  const { line, oval, cross, poly, curve } = p;
  const done = finished(g);
  let i = 0;
  for (const tick of g.taps) {
    const m = g.marks[i],
      x = left + (width * tick) / duration;
    if (m?.tick !== tick) {
      cross(x, y, r * 0.62, paper, 0.73, r * 0.3);
      continue;
    }
    i++;
    const dye = [lemon, violet, olive][m.kind];
    if (!done) {
      oval(x, y, r * 1.2, r * 1.2, dye, 0, 1, 0.48 * r);
      continue;
    }
    const tip = y - r * (3.8 + 1.4 * m.turn + 0.8 * sin(i * 2));
    const u = x + r * m.turn * 0.6;
    curve(x, y, x - r, tip + r * 1.8, u, tip, 0.37 * r, paper, 0.89);
    oval(x - 1.14 * r, y - r * 1.18, 1.2 * r, 0.54 * r, dye, 0.62);
    if (m.kind === MIRROR) {
      poly(
        [
          [u - r, tip],
          [u, tip - r * 1.8],
          [u + r, tip],
          [u, tip + r * 1.8],
        ],
        olive,
        1.2,
      );
      line(u, tip - r * 0.7, u + r * 0.4, tip - r * 0.2, 0.36 * r, paper);
    } else {
      for (let j = 0; j < 5; j++) {
        const a = (j * tau) / 5 + m.turn;
        oval(u + r * 0.9 * cos(a), tip + r * 0.9 * sin(a), r * 0.84, r * 0.6, dye, a, 1, 0.61);
      }
      oval(u, tip, r * 0.8, r * 0.8, m.kind === MOON ? paper : rose, 0, 1, 1);
    }
  }
}

// A walk writes a loose spiral. Its turns depend on when she reached,
// so even two perfect walks through today's meadow make different pictures.
function position(g, m, i, width, height) {
  const a = i * 2.39996 + noise(g.seed) * tau + m.turn * 0.43;
  const band = min(width, height);
  const radius = min(0.435, 0.098 + sqrt(i) * 0.058);
  const size = (0.084 + 0.066 * m.size) * band * (i % 4 ? 0.8 : 1.19);
  return {
    x: width * (0.5 + cos(a) * radius),
    y: height * (0.49 + sin(a) * radius - m.mood * 0.00043),
    r: size,
    angle: m.turn * 1.88 + i * 0.14,
  };
}

function impression(p, m, pose, progress) {
  const { ctx, oval, line, cross, mark } = p;
  const { x, y, r, angle } = pose;
  const sun = m.kind === SUN,
    moon = m.kind === MOON;
  const dye = sun ? rose : moon ? blue : olive;
  ctx.save();
  ctx.translate(x, y);
  ctx.rotate(angle);
  if (m.reverse) ctx.scale(-1, 1);
  const s = ease(progress);
  ctx.scale(s, s);
  oval(0, 0, r * 0.91, r * 0.84, dye, 0.2, 0.23);
  if (moon) {
    for (let j = 0; j < 6; j++) {
      const b = (tau * j) / 6;
      oval(0.56 * r * cos(b), 0.56 * r * sin(b), r * 0.5, r * 0.32, violet, b, 0.32);
    }
  } else if (sun) {
    for (let j = 0; j < 9; j++) {
      const b = (tau * j) / 9;
      line(cos(b) * r * 0.54, sin(b) * r * 0.54, cos(b) * r, sin(b) * r, r * 0.16, peach, 0.7);
    }
  }
  oval(0, 0, 0.7 * r, 0.69 * r, paper, 0, 0.88);
  mark(m.kind, 0, 0, 0.66 * r, 0, 1, min(1, progress * 1.65));
  const previous = m.previous;
  if (previous !== undefined && progress > 0.3) {
    // Plant the previous glyph in the heart of this one. Mirror also
    // sends a reflected pair out to either side of the stamp.
    const f = unit((progress - 0.3) / 0.7);
    oval(0, 0, r * 0.24, r * 0.23, paper, 0, 0.97);
    mark(previous, 0, 0, r * 0.21, -2 * angle, 1, f, true);
    if (m.kind === MIRROR || previous === MIRROR) {
      for (let side of [-1, 1]) {
        ctx.save();
        ctx.scale(side, 1);
        mark(m.kind === MIRROR ? previous : MIRROR, r * 1.34, -r * 0.4, r * 0.58, 0.2, 0.92, f);
        ctx.restore();
      }
    }
  }
  for (let j = 0; j < 3; j++) {
    const b = angle + j * 2.1;
    const X = r * 1.21 * cos(b),
      Y = r * 1.16 * sin(b);
    if (j === 0) mark(m.kind, X, Y, r * 0.29, 0.75, 0.92, progress);
    else cross(X, Y, r * 0.086, j === 1 ? lemon : ink, 0.9, r * 0.046);
  }
  ctx.restore();
}

// Freeze each settled mark once. A resize or a replay rebuilds the memory
// from the journal, never from a screenshot of a previous screen.
export function printing(makeCanvas) {
  let sheet, brush, game, printed;
  return function sky(p, g, x, y, w, h, scale, faceX, faceY) {
    if (!g.marks.length) return;
    const W = max(1, Math.ceil(w * scale)),
      H = max(1, Math.ceil(h * scale));
    if (game !== g || W !== sheet.width || H !== sheet.height || printed > g.marks.length) {
      game = g;
      printed = 0;
      sheet = makeCanvas(W, H);
      brush = pen(sheet.getContext("2d"));
      brush.ctx.scale(W / w, H / h);
    }
    const done = finished(g);
    const age = (m) => (done ? 100 : g.tick - m.tick);
    while (printed < g.marks.length && age(g.marks[printed]) >= 61) {
      const m = g.marks[printed];
      impression(brush, m, position(g, m, printed, w, h), 1);
      printed++;
    }
    p.ctx.drawImage(sheet, x, y, w, h);
    for (let i = printed; i < g.marks.length; i++) {
      const m = g.marks[i],
        t = unit((age(m) - 11) / 50);
      if (t <= 0) continue;
      const pose = position(g, m, i, w, h),
        lift = ease(t);
      pose.x = faceX + (x + pose.x - faceX) * lift;
      pose.y = faceY + (y + pose.y - faceY) * lift - sin(PI * lift) * h * 0.14;
      impression(p, m, pose, t);
    }
  };
}
