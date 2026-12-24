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

const dab = ({ tri }) => ball({ tri: (a, b, c, ink) => tri(...[a, b, c].map(([x, y, z]) => [x * (1 + .2 * Math.sin(z * 5)), y * (.8 + .2 * Math.sin(x * 4)), z]), ink) });
const SPLAT = 1.35; // how much larger it is drawn on stone, to be seen across the bowl
const STONE = 40, BODY = 9, WORK = 1.3; // seconds snow stays on stone and on a body, and how long it goes on moving after a hit
// Which way the thing at a place faces: the mast, the bowl's own slope, or back the way the ball came.
function faceOf(at, dir) {
  const r = Math.hypot(at.x, at.z);
  if (r < RAXBOWLPOLE.radius + .12 && at.y > .3) return [at.x / (r || 1), 0, at.z / (r || 1)];
  if (r < WALK.outer && Math.abs(at.y - (r > WALK.inner ? WALK.y : bowlHeight(at.x, at.z, WALK.inner))) < .35) {
    const e = .08, y = (x, z) => snowGround(x, z, true) ?? at.y, n = [y(at.x - e, at.z) - y(at.x + e, at.z), 2 * e, y(at.x, at.z - e) - y(at.x, at.z + e)], d = Math.hypot(...n);
    return n.map(v => v / d);
  }
  return dir.map(v => -v);
}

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

  // A lump of real snow (snow-sim.mjs) where the card has it, `reach` metres
  // round its middle, and a mesh of the same size where it does not.
  #lump(draw, s, x, y, z, { yaw = 0, pitch = 0, big = 1, reach = .2, iso = .4, size = .1, flat = false }) {
    if (!s) return draw(flat ? this.dabMesh ??= model(dab) : this.ballMesh ??= model(ball), x, y, z, yaw, pitch, size);
    const mesh = s.mesh ??= model(({ tri }) => ball({ tri: (a, b, c, ink) => tri(...[a, b, c].map(p => p.map(v => v * .1)), ink) }));
    mesh.snow = Object.assign(s.look ??= {}, { n: s.n, reach, iso, tone: this.tone });
    draw(mesh, x, y, z, yaw, pitch, big, 0, false);
  }
  // Once a picture: the card that works the snow, or none, and how light it is.
  frame(card, now, night) {
    this.card = card || null;
    card?.warm(); // (its shaders are made before the first snowball asks for them)
    this.dt = Math.min(.05, Math.max(0, (now - (this.framed || now)) / 1000));
    this.framed = now;
    const k = 1.02 - .62 * night;
    this.tone = [.96 * k, .98 * k, 1.02 * k, .8 * (1 - .6 * night)];
  }

  // The ball in a hand. Being made it is loose snow drawn together and
  // squeezed between two palms, `packed` 0 to 1; made, it only sags and springs.
  inHand(draw, x, y, z, packed, now, seat, bounce = 0) {
    const key = 'h' + seat;
    if (this.made?.[seat] && packed < this.made[seat] - .2) this.card?.free(key); // (another one begun)
    (this.made ??= {})[seat] = packed;
    const s = this.card?.slot(key, now, packed < .5 ? 'loose' : 'ball');
    if (s && packed < 1) this.card.move(s, this.dt, { pull: [0, -3, 0], squeeze: 15 + 80 * packed, palms: .17 - .07 * packed + .02 * Math.cos(packed * Math.PI * 10) });
    else if (s && bounce) this.card.move(s, this.dt, { pull: [0, -bounce, 0], squeeze: 24, palms: .16 });
    this.#lump(draw, s, x, y, z, { yaw: s ? 0 : now / 900, size: .1 * (.25 + .75 * packed), reach: packed < 1 ? .34 : .17, iso: packed < 1 ? .22 + .16 * packed : .38 });
  }

  // The balls in the air at `tick`, each with a little powder off its back.
  // A ball is known until this picture's clock has it land, though the room,
  // a moment ahead, has already dropped it.
  balls(draw, fight, tick, now) {
    const air = this.flying ??= new Map();
    for (const row of fight?.balls || []) if (!air.has(row[0]) && !this.landed?.has(row[0])) air.set(row[0], readBall(row));
    for (const [id, b] of air) {
      const age = (tick - b.born) / HZ;
      if (age > SNOW.life / HZ || age < -2) { air.delete(id); this.card?.free('b' + id); continue; }
      if (age < 0) continue;
      const p = snowAt(b, age), last = this.#seen.get(id), key = 'b' + id;
      let s = this.card?.slot(key, now);
      if (!s && this.card) s = this.card.rename('h' + b.owner, key) || this.card.slot(key, now, 'ball');
      this.#lump(draw, s, p.x, p.y, p.z, { yaw: Math.atan2(b.vx, b.vz), pitch: age * 11, reach: .17, iso: .38 });
      if (!last || Math.hypot(last.x - p.x, last.y - p.y, last.z - p.z) > .5) {
        this.#seen.set(id, p);
        if (last) this.#powder.push({ ...p, vx: b.vx * .08, vy: 0, vz: b.vz * .08, s: .02, born: now, life: 300 });
      }
    }
    for (const id of this.#seen.keys()) if (!air.has(id)) this.#seen.delete(id);
  }

  // What has landed. `splats`: { id, tick, ball, at, seat, power }. It bursts,
  // and what sticks stays: on stone for a while, on a body until it melts,
  // going where the body goes. `self`: the seat whose own eye this is.
  hits(draw, splats, { tick, now, players, self = -1, still }) {
    const stuck = this.stuck ??= [], landed = this.landed ??= new Set();
    for (const e of splats || []) {
      if (landed.has(e.id) || tick < e.tick) continue;
      landed.add(e.id); landed.add(e.ball);
      if (tick - e.tick > 2 * HZ) continue;
      const b = this.flying?.get(e.ball), key = 's' + e.id;
      this.flying?.delete(e.ball);
      this.burst(e.at, e.power * (this.card ? .55 : 1), now);
      const v = b ? [b.vx, b.vy - SNOW.gravity * (e.tick - b.born) / HZ, b.vz] : [0, -8, 0], fast = Math.hypot(...v) || 1, dir = v.map(n => n / fast);
      const s = this.card && (this.card.rename('b' + e.ball, key) || this.card.slot(key, now, 'ball'));
      const p = e.seat === undefined ? null : players[e.seat], hold = { key, s, born: now, seat: p ? e.seat : null, life: p ? BODY : STONE, strike: null, box: { pull: [0, -9.8, 0] } };
      const hit = Math.min(fast, p ? 9 : 7), kick = dir.map(n => n * hit);
      if (p) {
        // Round a chest, or round a head: the snow wraps what it met.
        const head = e.at.y > p.y - .2, r = head ? .235 : .2, cy = head ? p.y - .02 : Math.max(p.y - 1.1, Math.min(p.y - .45, e.at.y));
        let out = [e.at.x - p.x, head ? e.at.y - cy : 0, e.at.z - p.z]; const far = Math.hypot(...out) || 1; out = out.map(n => n / far);
        const face = [p.x + out[0] * r, cy + out[1] * r, p.z + out[2] * r], mid = face.map((n, i) => n + out[i] * .08);
        Object.assign(hold, { off: [mid[0] - p.x, mid[1] - p.y, mid[2] - p.z], yaw: p.yaw || 0, head, n: out });
        hold.box.bone = [p.x - mid[0], cy - (head ? 0 : .5) - mid[1], p.z - mid[2], r];
        hold.box.end = [p.x - mid[0], cy + (head ? .01 : .5) - mid[1], p.z - mid[2]];
        hold.strike = { shift: out.map(n => n * .06), kick };
      } else {
        const n = faceOf(e.at, dir), deep = .2;
        Object.assign(hold, { mid: [e.at.x + n[0] * deep * SPLAT, e.at.y + n[1] * deep * SPLAT, e.at.z + n[2] * deep * SPLAT], n });
        hold.box.plane = [...n, -deep - .015];
        hold.strike = { shift: n.map(k => k * (.11 - deep)), kick };
      }
      stuck.push(hold);
      if (stuck.length > 16) this.card?.free(stuck.shift().key);
    }
    this.stuck = stuck.filter(q => {
      const age = (now - q.born) / 1000, p = q.seat === null ? null : players[q.seat];
      if (age > q.life || (q.seat !== null && !p?.alive) || (q.s && q.s.key !== q.key)) { this.card?.free(q.key); return false; }
      if (q.s) {
        q.s.used = now;
        if (q.strike || age < WORK) { this.card.move(q.s, this.dt, q.box, q.strike); q.strike = null; }
      }
      const melt = Math.max(0, (age - q.life + 2.5) / 2.5), look = { reach: .46, iso: .3 + .75 * melt, size: .16 * (1 - melt), flat: true };
      if (!p) this.#lump(draw, q.s, ...q.mid.map((v, i) => q.s ? v : v - q.n[i] * .2 * SPLAT), { ...look, big: SPLAT });
      else if (!(q.head && q.seat === self)) {
        const t = ((p.yaw || 0) - q.yaw) * Math.PI / 180, c = Math.cos(t), n = Math.sin(t);
        this.#lump(draw, q.s, p.x + q.off[0] * c + q.off[2] * n, p.y + q.off[1], p.z - q.off[0] * n + q.off[2] * c, { ...look, yaw: t });
      }
      return true;
    });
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
        const s = Math.max(Math.min(f.s, d * .009), d * .0034), // (nor so near the eye that it is seen to be a lozenge)
          k = d > .8 * half ? 3 : d > 6 ? 6 : 7;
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
        const x = g.x + g.vx * slow, y = g.y + g.vy * slow - 2.2 * a * a, z = g.z + g.vz * slow;
        flake(x, y, z, Math.min(g.s * (1 + a), .012 * Math.hypot(x - eye.x, y - eye.y, z - eye.z)), 0xffffff, Math.max(1, Math.round(6 * k)));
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
