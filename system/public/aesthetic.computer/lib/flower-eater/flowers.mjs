import { SUN, MOON, MIRROR, bloomX, travel, reachable, finished } from "./meadow.mjs";
import {
  ink,
  paper,
  lemon,
  leaf,
  olive,
  peach,
  vermillion,
  rose,
  blue,
  violet,
  tau,
  ease,
  unit,
} from "./pen.mjs";

const { cos, sin, PI } = Math;
const skyInk = "#211d48";

// Sun has a broken stem and a drop of milk. Moon's petals are full
// of stars. The red ribbons make Mirror legible before she reaches it.
function head(p, kind, t) {
  const { ctx, line, oval, curve, stroke, cross, mark } = p;
  ctx.save();
  if (kind === MIRROR) {
    for (let j = 0; j < 2; j++) {
      ctx.beginPath();
      ctx.moveTo(0, 36);
      ctx.bezierCurveTo(-20, 31, -38, 57 + j * 6, -70, 38 + sin(t * 0.08 + j) * 10 + j * 8);
      stroke(ink, 5);
      stroke(vermillion, 3);
    }
    ctx.rotate(0.11 * sin(t * 0.047));
    oval(0, 0, 37, 52, lemon, -0.05, 1, 3.2);
    oval(0, 0, 31, 46, "#9ce7e2", -0.05, 1, 2);
    line(-21, -20, -8, -36, 4, paper);
    line(-22, -9, -5, -30, 1.6, paper);
    line(11, 34, 21, 19, 3, paper);
    mark(kind, 1, 0, 23, 0, 1, 1, true);
  } else {
    const moon = kind === MOON;
    const count = moon ? 6 : 9;
    for (let j = 0; j < count; j++) {
      const a = (j * tau) / count + 0.13 * sin(t * 0.05);
      const d = 34 + 3 * sin(j * 7.7);
      const X = cos(a) * d,
        Y = sin(a) * d;
      const c = moon ? skyInk : j % 2 ? rose : "#ff937c";
      oval(X, Y, moon ? 23 : 20, moon ? 19 : 13, c, a, 1, 2.5);
      if (moon) {
        cross(X * 1.24, Y * 1.24, 3.7, paper, 0.98, 1.9);
        oval(X * 1.11 + 7, Y * 1.13 - 4, 2, 2, violet);
      } else line(X * 0.76, Y * 0.76, X * 1.18, Y * 1.18, 2.5, vermillion, 0.7);
    }
    oval(0, 0, 29, 28, moon ? "#ede9ff" : lemon, 0, 1, 2.7);
    mark(kind, 0, -3, 17, 0.08 * sin(t * 0.04), 1, 1, true);
    oval(-18, 11, 2.7, 3.3, ink);
    oval(18, 11, 2.7, 3.3, ink);
    curve(-7, 17, 0, moon ? 13 : 24, 8, 16, 2.5);
    if (!moon) {
      curve(14, -44, 31, -69, 10, -77, 5, ink);
      curve(14, -44, 31, -69, 10, -77, 2.4, vermillion);
      oval(10, -74 + unit((t % 80) / 23) * 19, 4, 6, paper, 0, 1 - unit(((t % 80) - 8) / 16));
    }
  }
  ctx.restore();
}

function stem(p, flower, x, tipX, tipY, wilt) {
  const { ctx, stroke, line, fill } = p;
  const c = flower.kind === MOON ? violet : flower.kind === MIRROR ? lemon : leaf;
  ctx.beginPath();
  ctx.moveTo(x, 0);
  ctx.bezierCurveTo(x - 17, tipY * 0.36, tipX + 14, tipY * 0.71, tipX, tipY);
  stroke(ink, 6.2);
  stroke(c, 3.2);
  for (let j = 0; j < 2; j++) {
    const side = j ? 1 : -1,
      y = tipY * (0.15 + 0.16 * j),
      len = 34 * (1 - wilt);
    ctx.beginPath();
    ctx.moveTo(x - 3, y);
    ctx.quadraticCurveTo(x + side * 13, y - len * 0.94, x + side * len, y - len * 0.74);
    ctx.quadraticCurveTo(x + side * len * 0.72, y, x - 3, y);
    fill(c);
    stroke(ink, 2);
    line(x - 3, y, x + side * len * 0.72, y - len * 0.57, 1.4);
  }
}

export function flowers(p, g, w, time) {
  const { ctx, line, oval, cross } = p;
  if (g.regrowth) {
    const { tick, at } = g.regrowth;
    const dx = travel(g) - at;
    if (dx < 950) {
      const growth = ease((g.tick - tick) / 23);
      const size = 0.54 * growth;
      ctx.save();
      ctx.translate(-97 - dx * 0.21, -7);
      stem(p, { kind: MOON }, 0, -5, -94 * growth, 1 - growth);
      ctx.translate(-5, -94 * growth);
      ctx.scale(size, size);
      head(p, MOON, time);
      ctx.restore();
    }
  }
  const near = reachable(g);
  for (let i = g.first; i < g.flowers.length; i++) {
    const flower = g.flowers[i];
    const x = flower.x - travel(g);
    if (x > w + 78) break;
    const picked = flower.picked !== undefined,
      age = g.tick - flower.picked;
    const wilt = picked ? ease(age / 33) : 0;
    const top = -flower.height + (flower.height - 11) * wilt,
      tip = bloomX(g, flower);
    if (flower.kind === MOON && !picked) {
      oval(x - 83, 4, 83, 9, skyInk, 0, 0.87);
      for (let j = 0; j < 7; j++)
        cross(x - 14 - j * 23, 3 + 3 * sin(j * 7), 2 + (j % 2), paper, 0.78);
    } else oval(x, 4, 24, 4, ink, 0, 0.23);
    stem(p, flower, x, tip - 22 * sin(PI * wilt), top, wilt);
    if (picked && age >= 16) continue;
    const f = picked ? ease(age / 15) : 0;
    const from = picked ? g.marks.at(-1).x : tip;
    const X = from + (34 - from) * f,
      Y = -flower.height + (flower.height - 163) * f - 17 * sin(PI * f);
    ctx.save();
    ctx.translate(X, Y);
    const s = (1 - 0.85 * f) * (near === flower || picked ? 1.05 : 0.91);
    ctx.scale(s, s);
    head(p, flower.kind, time + flower.phase);
    if (near === flower) {
      for (let j = -1; j <= 1; j++) {
        const a = -1.66 + j * 0.3;
        line(66 * cos(a) - 10, 66 * sin(a), 78 * cos(a) - 10, 78 * sin(a), 5, paper);
        line(66 * cos(a) - 10, 66 * sin(a), 78 * cos(a) - 10, 78 * sin(a), 2.7, ink);
      }
    }
    ctx.restore();
  }
}

export function crumbs(p, g) {
  const age = g.tick - g.plucked - 13;
  if (age < 0 || age > 40 || finished(g)) return;
  const kind = g.marks.at(-1).kind;
  const c = [rose, blue, olive][kind];
  for (let j = 0; j < 13; j++) {
    const a = (tau * j) / 13,
      d = age * (1.3 + ((j * 31) % 11) * 0.14);
    const x = 34 + cos(a) * d,
      y = -164 + sin(a) * d - 2.5 * age + age * age * 0.074;
    if (j % 3) p.oval(x, y, 7, 3, c, a + age * 0.13, 1 - age / 41);
    else p.cross(x, y, 5, kind === SUN ? peach : lemon, 1 - age / 41, 2.4);
  }
}
