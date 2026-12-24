// 🎄 The holiday bowl's dress (2026-12-24, @jeffrey: "lets put christmas
// lights on edge of rax bowl and add some snow"): strings of coloured bulbs
// round the rail, the lip and up to the mast, snow lying on the court and
// the walkway, and snow in the air as a volume. The flakes hang in the
// room and not on the eye, so a body runs through them and parts them.
import { model, tint, rgb } from './paint.mjs';
import { screen } from './project.mjs';
import { WALK } from './bowl-walk.mjs';
import { bowlHeight, bowlRings, BOWL_SIDES, BOWL_LIP } from './skate-bowl.mjs';
import { RAXBOWLPOLE } from './raxbowlpole.mjs';
import { readBall, snowAt, SNOW } from './snowball.mjs';
import { HZ } from './world.mjs';

const TURN = Math.PI * 2;
const at = (a, r, y) => [Math.sin(a) * r, y, Math.cos(a) * r];
const hash = n => { const s = Math.sin(n * 12.9898 + 4.137) * 43758.5453; return s - Math.floor(s); };
const smooth = t => { t = Math.max(0, Math.min(1, t)); return t * t * (3 - 2 * t); };

// --- The lights
export const BULBS = Object.freeze([0xff3b30, 0x35e06a, 0x3f8cff, 0xffb930, 0xff5fd0]);
const SECTORS = 12, STEP = 420, NEAR = 11, GLOW = 17;

// Every string as a list of cords ([from, to]) and bulbs ({ p, i }).
function strings() {
  const cords = [], bulbs = [];
  let n = 0;
  const hang = (a, b, sag, count) => {
    const point = t => a.map((v, j) => v + (b[j] - v) * t - (j === 1 ? 4 * sag * t * (1 - t) : 0));
    const cuts = Math.max(4, count);
    for (let k = 0; k < cuts; k++) cords.push([point(k / cuts), point((k + 1) / cuts)]);
    for (let k = 0; k < count; k++) { const p = point((k + .5) / count); bulbs.push({ p: [p[0], p[1] - .05, p[2]], i: n++ }); }
  };
  // Along the rail: a swag to each pane, inside the glass.
  const rail = WALK.railAt - .06, top = WALK.y + WALK.rail - .02;
  for (let k = 0; k < 48; k++) hang(at(k * TURN / 48, rail, top), at((k + 1) * TURN / 48, rail, top), .24, 5);
  // Along the lip, laid on the coping, where the bowl's edge is seen from the court.
  for (let k = 0; k < 48; k++) hang(at(k * TURN / 48, BOWL_LIP + .16, WALK.y + .13), at((k + 1) * TURN / 48, BOWL_LIP + .16, WALK.y + .13), .03, 4);
  // From the masthead out to the rail.
  for (let k = 0; k < 8; k++) hang(at(k * TURN / 8, RAXBOWLPOLE.radius, RAXBOWLPOLE.height - .5), at(k * TURN / 8, rail, top), 1.1, 16);
  return { cords, bulbs };
}
// A bulb is a small lozenge, eight faces near and four far.
function bulb(tri, [x, y, z], ink, far) {
  const w = far ? .11 : .06, h = far ? .14 : .1, sides = far ? 2 : 4, a = [];
  if (far) { // two crossed lozenges: from any side one of them is seen
    for (const [u, v] of [[w, 0], [0, w]]) {
      tri([x, y + h, z], [x + u, y, z + v], [x - u, y, z - v], ink);
      tri([x, y - h, z], [x - u, y, z - v], [x + u, y, z + v], ink);
    }
    return;
  }
  for (let k = 0; k < sides; k++) a.push([x + w * Math.cos(k * TURN / sides), y, z + w * Math.sin(k * TURN / sides)]);
  for (let k = 0; k < sides; k++) {
    const b = a[(k + 1) % sides];
    tri([x, y + h, z], b, a[k], ink);
    tri([x, y - h, z], a[k], b, ink);
  }
}
const sectorOf = ([x, , z]) => Math.floor(((Math.atan2(x, z) / TURN + 1) % 1) * SECTORS) % SECTORS;

// --- The snow that lies
const lump = (a, r) => .5 + .5 * Math.sin(a * 7 + r * 1.9) * Math.sin(a * 3 - r * 2.7 + 1.1);
const ragged = a => 11.7 + .5 * Math.sin(a * 5 + .6) + .34 * Math.sin(a * 11 + 2) + .2 * Math.sin(a * 23);
const WHITE = 0xd2deef; // (the sun's light brings it up to white: lighter than this it goes flat)
function lying({ quad, tri }) {
  const W = WALK.inner, sides = BOWL_SIDES;
  // The court and the foot of the bank: a hand of snow on the stone's own rings, running out raggedly up the slope.
  const rings = [...new Set([0, 1.6, 3.4, 5.2, 7, 8.7, ...bowlRings(W).filter(r => r <= 13), 11, 11.9, 12.5])].sort((a, b) => a - b);
  const grid = rings.map(r => Array.from({ length: sides }, (_, k) => {
    const a = k * TURN / sides, edge = ragged(a), lies = smooth((edge - r) / 1.1);
    return [Math.sin(a) * r, bowlHeight(r, 0, W) - .05 + lies * (.09 + .06 * lump(a, r)), Math.cos(a) * r];
  }));
  const ink = (a, r) => tint(WHITE, .74 + .26 * lump(a + .3, r));
  for (let j = 1; j < rings.length; j++) for (let k = 0; k < sides; k++) {
    const n = (k + 1) % sides, a = k * TURN / sides, b = (k + 1) * TURN / sides, r = rings[j], q = rings[j - 1];
    if (ragged(a) < q && ragged(b) < q) continue;
    if (j === 1) tri(grid[0][k], grid[1][k], grid[1][n], [ink(a, 0), ink(a, r), ink(b, r)]);
    else quad(grid[j - 1][k], grid[j][k], grid[j][n], grid[j - 1][n], [ink(a, q), ink(a, r), ink(b, r), ink(b, q)]);
  }
  // A drift against the foot of the rail, and a cap along its top.
  for (let k = 0; k < sides; k++) {
    const a = k * TURN / sides, b = (k + 1) * TURN / sides, y = WALK.y;
    const foot = t => WALK.railAt - .55 - .35 * lump(t, 3), high = t => y + .1 + .16 * lump(t * 2, 7);
    quad(at(a, foot(a), y - .01), at(a, WALK.railAt - .05, high(a)), at(b, WALK.railAt - .05, high(b)), at(b, foot(b), y - .01), [ink(a, 1), WHITE, WHITE, ink(b, 1)]);
    const top = y + WALK.rail + .015, cap = t => top + .035 + .05 * lump(t * 3, 5), r = WALK.railAt;
    quad(at(a, r - .07, top), at(a, r, cap(a)), at(b, r, cap(b)), at(b, r - .07, top), WHITE);
    quad(at(a, r, cap(a)), at(a, r + .07, top), at(b, r + .07, top), at(b, r, cap(b)), tint(WHITE, .9));
  }
}
const ball = ({ tri }) => { // (an octahedron cut once: round enough at a hand's width)
  const unit = v => { const d = Math.hypot(...v); return v.map(n => n / d); }, mid = (a, b) => unit(a.map((v, i) => v + b[i]));
  for (const x of [1, -1]) for (const y of [1, -1]) for (const z of [1, -1]) {
    let a = [x, 0, 0], b = [0, y, 0], c = [0, 0, z];
    if (x * y * z < 0) [b, c] = [c, b];
    const ab = mid(a, b), bc = mid(b, c), ca = mid(c, a);
    for (const face of [[a, ab, ca], [ab, b, bc], [ca, bc, c], [ab, bc, ca]])
      tri(...face, tint(WHITE, .84 + .16 * (face[0][1] + face[1][1] + face[2][1]) / 3));
  }
};

// --- The snow in the air
// Two lattices, one inside the other: the snow all round, and more of it close by, where it is run through.
const BOXES = [{ span: 26, tall: 15 }, { span: 10, tall: 8 }], HALF = BOXES[0].span / 2;
const wrap = (n, span) => n - span * Math.floor(n / span);

// One per view: the flakes, the powder that is kicked and burst, and the lights' meshes.
export class Holiday {
  #lit = new Map();
  #flakes = null;
  #powder = [];
  #at = 0;
  #steps = new Map(); // seat → when this body last kicked up powder
  #seen = new Map(); // ball id → where it was last drawn

  #strings() { return this.dress ??= strings(); }
  #sector(s, phase, far) {
    const key = s + ':' + phase + ':' + far;
    if (!this.#lit.has(key)) this.#lit.set(key, screen(model(({ tri }) => {
      for (const { p, i } of this.#strings().bulbs) {
        if (sectorOf(p) !== s) continue;
        const ink = BULBS[i % BULBS.length];
        bulb(tri, p, phase < 3 && i % 3 === phase ? tint(ink, .38) : ink, far);
      }
    })));
    return this.#lit.get(key);
  }

  // The lights and the lying snow. `night` 0 by day to 1; `volumes` lets the bulbs near the eye glow.
  scenery(draw, { eye, now, still, night, volumes }) {
    draw(this.cover ??= model(lying));
    draw(this.cord ??= model(({ quad }) => {
      for (const [a, b] of this.#strings().cords) for (const [u, w] of [[0, .011], [.011, 0]])
        quad([a[0] - w, a[1] - u, a[2] - w], [b[0] - w, b[1] - u, b[2] - w], [b[0] + w, b[1] + u, b[2] + w], [a[0] + w, a[1] + u, a[2] + w], 0x1d3a26);
    }), 0, 0, 0, 0, 0, 1, 0, false);
    const phase = still ? 3 : Math.floor(now / STEP) % 3;
    for (let s = 0; s < SECTORS; s++) {
      const a = (s + .5) * TURN / SECTORS, far = Math.hypot(Math.sin(a) * BOWL_LIP - eye.x, Math.cos(a) * BOWL_LIP - eye.z, WALK.y - eye.y) > NEAR;
      draw(this.#sector(s, phase, far), 0, 0, 0, 0, 0, 1, 0, false);
    }
    if (!volumes || volumes.quality >= 2) return;
    let lamps = 0;
    for (const { p, i } of this.#strings().bulbs) {
      if (phase < 3 && i % 3 === phase) continue;
      const d = Math.hypot(p[0] - eye.x, p[1] - eye.y, p[2] - eye.z);
      if (d > GLOW || (d > 7 && i % 2)) continue;
      volumes.point(p, .4, rgb(BULBS[i % BULBS.length]), (.14 + .42 * night) * (1 - d / GLOW));
      if (++lamps >= 140) break;
    }
  }

  // The snow packed into a window's mouth, heaped a little toward the court.
  plug({ rim }) {
    return model(({ quad, tri }) => {
      const rings = [[1.04, -.06], [.72, .02], [.36, .07]].map(([r, d]) => rim(r, d)), n = rings[0].length;
      const heart = rings[2].reduce((sum, p) => sum.map((v, i) => v + p[i] / n), [0, 0, 0]);
      const ink = (k, j) => tint(WHITE, .8 + .2 * hash(k * 3 + j * 17));
      for (let k = 0; k < n; k++) {
        const m = (k + 1) % n;
        for (let j = 0; j < 2; j++) quad(rings[j][k], rings[j][m], rings[j + 1][m], rings[j + 1][k], [ink(k, j), ink(m, j), ink(m, j + 1), ink(k, j + 1)]);
        tri(rings[2][k], rings[2][m], heart, [ink(k, 2), ink(m, 2), WHITE]);
      }
    });
  }

  // A burst of powder at a place, `power` 0 to 1.
  burst(p, power = 1, now = performance.now()) {
    const count = Math.round(8 + 18 * power);
    for (let k = 0; k < count; k++) {
      const a = Math.random() * TURN, out = (.6 + 2.4 * Math.random()) * power;
      this.#powder.push({ x: p.x, y: p.y, z: p.z, vx: Math.sin(a) * out, vy: .5 + 2.6 * Math.random() * power, vz: Math.cos(a) * out,
        s: .02 + .045 * Math.random(), born: now, life: 420 + 520 * Math.random() });
    }
    if (this.#powder.length > 420) this.#powder.splice(0, this.#powder.length - 420);
  }

  // The ball in a hand, growing as it is made.
  inHand(draw, x, y, z, scale, now) { draw(this.ballMesh ??= model(ball), x, y, z, now / 900, 0, .085 * scale); }

  // The balls in the air at `tick`, each with a little powder off its back.
  balls(draw, fight, tick, now) {
    const live = new Set();
    for (const row of fight?.balls || []) {
      const b = readBall(row), age = (tick - b.born) / HZ;
      if (age < 0 || age > SNOW.life / HZ) continue;
      live.add(b.id);
      const p = snowAt(b, age), last = this.#seen.get(b.id);
      draw(this.ballMesh ??= model(ball), p.x, p.y, p.z, age * 9, age * 7, .1);
      if (!last || Math.hypot(last.x - p.x, last.y - p.y, last.z - p.z) > .5) {
        this.#seen.set(b.id, p);
        if (last) this.#powder.push({ ...p, vx: b.vx * .08, vy: 0, vz: b.vz * .08, s: .03, born: now, life: 300 });
      }
    }
    for (const id of this.#seen.keys()) if (!live.has(id)) this.#seen.delete(id);
  }

  // The falling flakes and the loose powder as one half-clear mesh. A flake
  // is a point of an endless lattice that falls and drifts with the wind;
  // the box round the eye is where it is drawn. `density` 0 to 1. `eighths`
  // takes how solid each quad is.
  air({ eye, ride, right, up, now, wind, blown, density, still, players, soft, ground, quads = 1500 }) {
    const flakes = this.#flakes ??= Array.from({ length: 2600 }, (_, i) => {
      const box = BOXES[i % 5 < 2 ? 1 : 0];
      return { box, x: hash(i) * box.span, y: hash(i + .31) * box.tall, z: hash(i + .67) * box.span,
        v: .8 + .9 * hash(i + .13), p: hash(i + .47) * TURN, s: (box.span < 20 ? .012 : .026) + .028 * hash(i + .83) ** 2 };
    });
    const dt = Math.min(.1, (now - (this.#at || now)) / 1000), t = now / 1000;
    this.#at = now;
    this.fall = (this.fall || 0) + dt;
    this.driftX = (this.driftX || 0) + blown.x * wind * .42 * dt;
    this.driftZ = (this.driftZ || 0) + blown.z * wind * .42 * dt;
    const near = [];
    players.forEach((p, seat) => {
      if (!p || p.alive === false) return;
      const speed = Math.hypot(p.vx || 0, p.vz || 0);
      if (Math.hypot(p.x - eye.x, p.z - eye.z) < HALF) near.push({ p, speed });
      // Feet in the snow throw it up behind them.
      if (!still && p.onGround && speed > 2.2 && now - (this.#steps.get(seat) || 0) > 130 && ground(p.x, p.z) != null) {
        this.#steps.set(seat, now);
        for (let k = 0; k < 4; k++) this.#powder.push({ x: p.x + (Math.random() - .5) * .3, y: ground(p.x, p.z) + .06, z: p.z + (Math.random() - .5) * .3,
          vx: p.vx * .25 + (Math.random() - .5) * 1.4, vy: .8 + Math.random() * 1.5, vz: p.vz * .25 + (Math.random() - .5) * 1.4,
          s: .016 + .03 * Math.random(), born: now, life: 380 + 300 * Math.random() });
      }
    });
    const eighths = [], count = Math.min(flakes.length, Math.round(quads * Math.min(1, .3 + .8 * density)));
    const streak = ride && !still ? Math.min(1, Math.max(0, Math.hypot(ride.x, ride.y, ride.z) - 3) / 9) : 0;
    const mesh = model(({ quad }) => {
      const flake = (x, y, z, s, ink, k) => {
        const c = (u, v) => [x + (right[0] * u + up[0] * v) * s, y + (right[1] * u + up[1] * v) * s, z + (right[2] * u + up[2] * v) * s];
        quad(c(0, -1), c(1, 0), c(0, 1), c(-1, 0), ink);
        eighths.push(k);
      };
      for (let i = 0; i < count; i++) {
        const f = flakes[i], { span, tall } = f.box, half = span / 2;
        let x = wrap(f.x + this.driftX + .35 * Math.sin(t * .7 + f.p) - eye.x + half, span) - half;
        let z = wrap(f.z + this.driftZ + .3 * Math.cos(t * .57 + f.p * 1.7) - eye.z + half, span) - half;
        const y = wrap(f.y - this.fall * f.v - eye.y + tall * .4, tall) - tall * .4;
        const d = Math.hypot(x, y, z);
        if (d < .3 || d > half) continue;
        x += eye.x; z += eye.z;
        const wy = y + eye.y;
        // Under the stone it is already lying.
        const floor = ground(x, z, true);
        if (floor != null && wy < floor) continue;
        for (const { p, speed } of near) { // a body parts the snow it goes through, and pulls a little of it along
          const dx = x - p.x, dz = z - p.z, r = Math.hypot(dx, dz);
          if (r > 1.1 || wy > p.y + .5 || wy < p.y - 1.9) continue;
          const k = (1.1 - r) / 1.1, out = (.55 + .06 * speed) * k / (r || 1);
          x += dx * out + (p.vx || 0) * .07 * k; z += dz * out + (p.vz || 0) * .07 * k;
        }
        // Never under about a pixel across; fading into the depth of the fall.
        const s = Math.max(f.s, d * .0034), k = d > .8 * half ? 3 : d > 6 ? 6 : 7;
        if (streak && d < 6) { // run at it and the near snow draws out into lines
          const tail = .03 * streak * (1 - d / 6), ax = ride.x * tail, ay = ride.y * tail, az = ride.z * tail;
          quad([x - right[0] * s, wy - right[1] * s, z - right[2] * s], [x + right[0] * s, wy + right[1] * s, z + right[2] * s],
            [x + ax + right[0] * s, wy + ay + right[1] * s, z + az + right[2] * s], [x + ax - right[0] * s, wy + ay - right[1] * s, z + az - right[2] * s], 0xf2f7ff);
          eighths.push(4);
        }
        flake(x, wy, z, s, 0xf2f7ff, k);
        if (soft && d < 5) flake(x, wy, z, s * 2.1, 0xe4eeff, 1);
      }
      this.#powder = this.#powder.filter(g => now - g.born < g.life);
      for (const g of this.#powder) {
        const a = (now - g.born) / 1000, k = 1 - (now - g.born) / g.life, slow = (1 - Math.exp(-2.2 * a)) / 2.2;
        flake(g.x + g.vx * slow, g.y + g.vy * slow - 2.2 * a * a, g.z + g.vz * slow, g.s * (1 + a), 0xffffff, Math.max(1, Math.round(6 * k)));
      }
    });
    // (A quad is two triangles, six corners of six numbers: the red is the fourth, and 2k more says k - 1 eighths.)
    if (soft) for (let n = 0; n < eighths.length; n++) for (let v = 0; v < 6; v++) mesh[(n * 6 + v) * 6 + 3] += 2 * (eighths[n] + 1);
    return mesh;
  }
}
// The stone under a place on the bowl, or null off it. `whole` takes in the walkway.
export function snowGround(x, z, whole = false) {
  const r = Math.hypot(x, z);
  if (r <= (whole ? WALK.inner : ragged(Math.atan2(x, z)) - .4)) return bowlHeight(x, z, WALK.inner);
  return r <= WALK.outer && (whole || r > WALK.inner) ? WALK.y : null;
}
