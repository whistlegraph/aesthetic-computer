import { finished, travel, bloomX, reachable, duration } from "./meadow.mjs";
import { ink, paper, blue, rose, vermillion, lemon, tones, tau, unit, ease } from "./pen.mjs";

const { abs, PI, sin, cos, max } = Math;
// Draw relative to the resting eye at x=192 and the heel at y=292.
// All distances here and in the sim are in the same units.
export function girl(p, g, time) {
  const { ctx, line, oval, cross, curve, poly, fill, stroke } = p;
  const ground = 292;
  function shoe(x, y, angle) {
    ctx.save();
    ctx.translate(x, y);
    ctx.rotate(angle);
    ctx.beginPath();
    ctx.moveTo(-8, -12);
    ctx.lineTo(5, -12);
    ctx.bezierCurveTo(9, -6, 33, -11, 32, 0);
    ctx.lineTo(-9, 0);
    ctx.closePath();
    fill(lemon);
    stroke(ink, 3);
    line(-8, -3, 31, -3, 1.6);
    line(5, -11, 9, -6, 1.6);
    line(11, -10, 14, -6, 1.5);
    ctx.restore();
  }

  const { tick, marks } = g;
  const age = finished(g) ? 100 : tick - g.plucked,
    empty = finished(g) ? 100 : tick - g.missed;
  const off = empty < 20 ? sin((empty * PI) / 20) : 0;
  const jaw = age < 23 ? sin((PI * age) / 23) : empty < 11 ? sin((PI * empty) / 11) : 0;
  const moving = g.started && !finished(g);
  const look = unit((tick - duration + 36) / 36);
  const walk = travel(g);
  const phase = moving ? walk * 0.023 + 1.4 : 1.4;
  const bob = moving ? 4 * abs(sin(phase)) : finished(g) ? 0 : sin(time * 0.04) * 1.8;
  const x = 192 + 8 * off + 5 * jaw,
    y = 115 - bob + 9 * off;
  const wind = moving ? sin(phase * 0.85) * 5 : sin(time * 0.09) * 3;
  const blink = finished(g) ? 1 : 0.08 + 0.92 * unit(abs((time % 227) - 168) / 4);
  oval(171, ground + 3, 87, 5, ink, 0, 0.11);
  // Two planted feet, a swinging knee and a trailing heel.
  for (let j = 0; j < 2; j++) {
    const theta = phase + j * PI,
      step = sin(theta) * 55;
    const rise = moving ? max(0, cos(theta)) * 22 : 0,
      footX = 166 + step,
      footY = ground - rise;
    const kneeX = 164 + step * 0.52 + rise * 0.72,
      kneeY = 249 - rise * 0.52;
    line(163 + j * 10, 202 - bob, kneeX, kneeY, 17);
    line(kneeX, kneeY, footX, footY - 9, 15);
    line(162 + j * 10, 207 - bob, kneeX - 3, kneeY, 1.1, paper, 0.84);
    line(kneeX - 3, kneeY, footX - 3, footY - 11, 1, paper, 0.72);
    shoe(footX, footY, cos(theta) * 0.2);
  }

  // Her hands and the caught bloom travel on the same arc.
  const near = reachable(g),
    pluck = age < 30 && !near;
  let handX = near ? 192 + bloomX(g, near) : 267 + 2 * wind;
  let handY = near ? ground - near.height + 37 : 182 + wind;
  if (pluck) {
    const m = marks.at(-1);
    const f = ease(age / 15),
      back = ease((age - 17) / 13),
      stem = 192 + m.x;
    handX = stem + (225 - stem) * f + 47 * back;
    const base = ground - m.height + 37;
    handY = base + (149 - base) * f - 21 * sin(f * PI) + 32 * back;
  }
  if (off) {
    handX += 26 * off;
    handY += 23 * off;
  }
  if (look) {
    handX -= 62 * look;
    handY += 21 * look;
  }
  function sleeve(d) {
    const X = handX - d * 19,
      Y = handY + d * 18,
      elbow = 158 + (X - 158) * 0.49;
    const bend = Y + 11 + 18 * (1 - unit((X - 214) / 80));
    curve(158, y + 44, elbow, bend, X - 15, Y, 22);
    curve(158, y + 44, elbow, bend, X - 15, Y, 16, d === 0 ? "#293159" : "#343452");
    for (let m = 0; m < 3; m++)
      curve(
        160,
        y + 39 + m * 2.5,
        elbow,
        bend - 6 + m * 3,
        X - 17,
        Y - 6 + 2.4 * m,
        0.94,
        paper,
        0.66,
      );
    for (let m = -2; m <= 2; m++) {
      const end = X + 5 - abs(m) * 3;
      curve(X - 9, Y + m * 3, end + 6, Y + m * 4, end + 3, Y + m * 4 - (pluck ? 6 : 2), 1.75);
    }
  }
  sleeve(1);
  poly(
    [
      [170, y + 21],
      [187, y + 22],
      [181, y + 50],
      [164, y + 42],
    ],
    paper,
    2.6,
  );
  ctx.beginPath();
  ctx.moveTo(177, y + 43);
  ctx.bezierCurveTo(153, y + 10, 119, y + 42, 137, y + 67);
  ctx.lineTo(123, y + 77);
  ctx.quadraticCurveTo(155, y + 102, 195, y + 80);
  ctx.lineTo(186, y + 62);
  ctx.lineTo(177, y + 43);
  fill(vermillion);
  stroke(ink, 2.8);
  for (let i = 0; i < 4; i++)
    curve(135, y + 62 + 4 * i, 144, y + 76 + 4 * i, 169, y + 74 + 3 * i, 2.9 - i * 0.6);
  poly(
    [
      [132, 188 - bob],
      [187, 194 - bob],
      [207, 220 - bob],
      [160, 230 - bob],
      [153, 219 - bob],
      [139, 234 - bob],
      [95, 215 - bob],
    ],
    vermillion,
    2.7,
  );
  for (const [u, v] of [
    [120, 211],
    [135, 201],
    [138, 220],
    [151, 209],
    [164, 219],
    [177, 204],
    [189, 214],
  ])
    cross(u, v - bob, 3.2, paper, 1, 2.2);
  sleeve(0);
  ctx.save();
  ctx.translate(x, y);
  ctx.rotate(-0.39 * look + off * 0.21);
  // Loose brush lines tied up in two knots.
  ctx.beginPath();
  ctx.moveTo(-6, -30);
  ctx.bezierCurveTo(-76, -48, -64, 22, -147, 2 + wind);
  ctx.bezierCurveTo(-98, 39 + wind, -53, -2, -28, 27);
  ctx.lineTo(-6, -30);
  fill(ink);
  for (let n = 0; n < 4; n++)
    curve(-29, -14 + n * 6, -73, 18 + n * 4, -119 + 6 * n, 13 + wind + n, 1, paper, 0.84);
  for (const [u, v] of [
    [-106, -18 + wind],
    [-102, 33 + wind],
  ]) {
    curve(-13, -26, -69, -38 + v, u, v, 2.4);
    oval(u, v, 10, 7, rose, 0.6, 1, 2.5);
    oval(u + 2, v, 6, 9, lemon, -0.46, 1, 1.7);
    curve(u - 6, v + 3, u + 6, v - 11, u + 7, v, 1.6);
  }
  ctx.beginPath();
  ctx.moveTo(-26, -25);
  ctx.bezierCurveTo(-4, -46, 26, -32, 30, -9);
  ctx.lineTo(40, 2);
  ctx.lineTo(29, 5);
  ctx.lineTo(31, 11);
  ctx.lineTo(20, 14);
  ctx.lineTo(33, 17 + jaw * 10);
  ctx.quadraticCurveTo(10, 43, -25, 21);
  ctx.quadraticCurveTo(-46, 0, -26, -25);
  fill(paper);
  stroke(ink, 2.8);
  ctx.beginPath();
  ctx.moveTo(-36, 5);
  ctx.quadraticCurveTo(-45, -42, -1, -35);
  ctx.lineTo(14, -27);
  ctx.lineTo(-19, -15);
  ctx.lineTo(-12, -20);
  ctx.lineTo(-29, 10);
  ctx.closePath();
  fill(ink);
  curve(-34, -11, -25, -33, -4, -30, 1.3, paper, 0.81);
  oval(-26, 6, 7, 8, paper, -0.4, 1, 2);
  curve(-29, 6, -26, -1, -23, 8, 1.5);
  ctx.save();
  ctx.translate(0, -6);
  ctx.scale(1, blink);
  ctx.translate(0, 6);
  oval(11, -6, 15, 16, paper, 0.2, 1, 2.4);
  // The MOOD stamp turned the pupil 45 degrees. Follow the head in her
  // hands, then look up at the sky when she stops.
  const gaze = near ? (180 - near.height) * 0.07 : pluck ? 4 : 0;
  ctx.save();
  ctx.translate(17 - look * 2, -6 - 6 * look + gaze);
  poly(
    [
      [-7.7, -1],
      [0.5, -11],
      [8, 0],
      [-1, 11],
    ],
    ink,
    1.4,
  );
  oval(2, -4, 2.1, 2.5, paper);
  ctx.restore();
  ctx.restore();
  for (let m = 0; m < 5; m++) {
    const a = -2.8 + m * 0.6;
    curve(
      11 + 14 * cos(a),
      -6 + 15 * blink * sin(a),
      11 + 25 * cos(a),
      -6 + 23 * sin(a),
      5 + 34 * cos(a),
      -11 + 30 * sin(a),
      2.2,
    );
  }
  for (let i = 0; i < 3; i++) line(1 + i * 4, 11, 4 + i * 4, 7, 1.6, rose);
  if (g.mood > 45) line(-2, -27, 26, -17, 4);
  if (g.mood < -30) oval(8, 18 + 3 * sin(time * 0.12), 2.3, 4.3, blue, 0.2);
  poly(
    [
      [19, 14],
      [34, 10 - jaw * 7],
      [32, 18 + jaw * 10],
    ],
    ink,
  );
  if (jaw > 0.2) oval(29, 17 + jaw * 5, 4, 2.1, rose, 0.32);

  const worn = marks.at(age >= 13 || finished(g) ? -1 : -2);
  if (worn) {
    for (let n = 0; n < 5; n++)
      oval(
        -27 + 7 * cos((n * tau) / 5),
        -26 + 7 * sin((n * tau) / 5),
        5.8,
        4,
        tones[worn.kind],
        (n * tau) / 5,
        1,
        1.1,
      );
    oval(-27, -26, 4.3, 4, lemon, 0, 1, 1.2);
  }
  ctx.restore();
}
