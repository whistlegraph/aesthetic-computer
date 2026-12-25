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
import { SnowBed, lump, ragged } from './snowbed.mjs';
import { readBall, snowAt, SNOW } from './snowball.mjs';
import { HZ } from './world.mjs';
import { blastAt, drawGeyser, gathered } from './geyser.mjs';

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
const WHITE = 0xd2deef; // (the sun's light brings it up to white: lighter than this it goes flat)
// (A mesh of it, for a screen whose card cannot keep the real one: snowbed.mjs.)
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

// 🥽 Snow on the glass before your own eyes, when you are hit (as the spray's
// drops are: spray-particles.mjs SprayVisor). Clumps stick for a moment, slip
// and thin from the edge; the middle, where one aims, is kept clear.
export class SnowGlass {
  clumps = [];
  hit(side, power, now) {
    const count = Math.round(4 + 9 * power), x0 = side * .3, y0 = .1 * (Math.random() - .3);
    for (let k = 0; k < count; k++) {
      const a = Math.random() * TURN, d = k ? .1 + .34 * Math.random() : .06;
      let x = x0 + Math.cos(a) * d * 1.25, y = y0 + Math.sin(a) * d;
      const size = (k ? .022 + .05 * Math.random() ** 2 : .12) * (.55 + .5 * power), near = Math.hypot(x, y), clear = size + .07;
      if (near < clear) { const m = clear / Math.max(near, .01), w = near < .01 ? 1 : 0; x = x * m + w * clear; y *= m; }
      this.clumps.push({ x, y, size, seed: Math.random() * 99, born: now, life: 2600 + 2600 * Math.random() * (k ? 1 : 1.4), slip: .05 + .2 * Math.random() });
    }
    if (this.clumps.length > 26) this.clumps.splice(0, this.clumps.length - 26);
  }
  // Those still there at `now`; none when the glass is off (`on` false) or it is another life.
  frame(now, on, life) {
    if (!on || this.life !== life) this.clumps.length = 0;
    this.life = life;
    this.clumps = this.clumps.filter(c => now - c.born < c.life);
    return this.clumps.length;
  }
  draw({ tri }, size, now, still) {
    for (const c of this.clumps) {
      const age = (now - c.born) / c.life, land = Math.min(1, (now - c.born) / 70), left = land * (1 - smooth((age - .35) / .65) * .92), down = still ? 0 : c.slip * Math.max(0, age - .15) ** 1.7;
      const x = -size * c.x, y = size * (c.y - down), blob = (grow, ox, oy, ink, z) => {
        const rim = k => { const a = k * TURN / 24, rag = .82 + .15 * Math.sin(a * 2 + c.seed) + .08 * Math.sin(a * 5 + c.seed * 2.3) + .035 * Math.sin(a * 11 + c.seed), r = size * c.size * left * grow * rag, run = still ? 0 : 1 + 1.6 * age * Math.max(0, -Math.sin(a)) ** 4;
          return [x + size * c.size * ox * left + r * Math.cos(a), y + size * c.size * oy * left + r * Math.sin(a) * (run || 1), z]; };
        const mid = [x + size * c.size * ox * left, y + size * c.size * oy * left, z];
        for (let k = 0; k < 24; k++) tri(mid, rim(k), rim(k + 1), ink);
      };
      blob(1.06, .05, -.09, 0x9db2d1, .000005); blob(1, 0, 0, 0xdbe7f6, .000004); blob(.72, -.07, .1, 0xfafcff, .000003);
    }
  }
}

// One per view: the flakes, the powder that is kicked and burst, and the lights' meshes.
export class Holiday {
  #lit = new Map();
  #flakes = null;
  #powder = [];
  #at = 0;
  #steps = new Map(); // seat → where its feet were (tread)
  glass = new SnowGlass();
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
  scenery(draw, { eye, now, utc = Date.now() / 1000, still, night, volumes }) {
    this.eye = eye; this.utc = utc;
    this.cover ??= model(lying);
    const began = performance.now(), lies = this.bed?.lay();
    if (this.card && this.bed) this.card.spent = (this.card.spent || 0) + performance.now() - began;
    if (lies) {
      const began = performance.now(), blast = blastAt(utc);
      if (this.blast !== undefined && blast.n !== this.blast && blast.t < 1) this.bed.dig(0, 0, 1.1, .8, .3); // (it blows its own hole)
      this.blast = blast.n; this.bed.lift = gathered(utc);
      this.bed.step(now);
      if (this.card) this.card.spent = (this.card.spent || 0) + performance.now() - began;
      const r = Math.hypot(eye.x, eye.z), ground = snowGround(eye.x, eye.z, true);
      this.cover.snow = Object.assign(this.bedLook ??= { bed: this.bed }, { tone: this.tone, near: ground === null ? Math.max(.1, r - WALK.outer) : Math.max(.1, eye.y - ground - .55), lift: this.bed.lift });
    } else delete this.cover.snow;
    draw(this.cover, 0, 0, 0, 0, 0, 1, 0, false);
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
  plug({ rim, normal: out }) {
    const mesh = model(({ quad, tri }) => {
      const rings = [[1.04, -.06], [.72, .02], [.36, .07]].map(([r, d]) => rim(r, d)), n = rings[0].length;
      const heart = rings[2].reduce((sum, p) => sum.map((v, i) => v + p[i] / n), [0, 0, 0]);
      const ink = (k, j) => tint(WHITE, .8 + .2 * hash(k * 3 + j * 17));
      for (let k = 0; k < n; k++) {
        const m = (k + 1) % n;
        for (let j = 0; j < 2; j++) quad(rings[j][k], rings[j][m], rings[j + 1][m], rings[j + 1][k], [ink(k, j), ink(m, j), ink(m, j + 1), ink(k, j + 1)]);
        tri(rings[2][k], rings[2][m], heart, [ink(k, 2), ink(m, 2), WHITE]);
      }
    });
    if (out) { this.plugged = [...this.plugged || [], [mesh, Array.isArray(out) ? out : [out.x, out.y, out.z]]]; this.bed?.plug(...this.plugged.at(-1)); }
    mesh.snow = { plug: true };
    return mesh;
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
    if (card && !this.bed) { this.bed = new SnowBed(); for (const p of this.plugged || []) this.bed.plug(...p); }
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
    if (packed < .3 && !(this.made?.[seat] <= packed) && snowGround(x, z) !== null) { // (and taken out of what lies there)
      this.bed?.dig(x, z, .17, .75, .35);
      this.burst({ x, y: snowGround(x, z) + .1, z }, .25, now);
    }
    (this.made ??= {})[seat] = packed;
    const s = this.card?.slot(key, now, packed < .5 ? 'loose' : 'ball');
    if (s && packed < 1) this.card.move(s, this.dt, { pull: [0, -3, 0], squeeze: 15 + 80 * packed, palms: .17 - .07 * packed + .02 * Math.cos(packed * Math.PI * 10) }, null, this.#far(x, y, z));
    else if (s && bounce) this.card.move(s, this.dt / 2, { // (only held, it sags half as fast for half the card's time)
       pull: [0, -bounce, 0], squeeze: 24, palms: .16 }, null, this.#far(x, y, z));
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
      if (e.seat !== undefined && e.seat === self && players[self]) { // (in your own face: on the glass, from the side it came)
        const p = players[self], { right = [1, 0, 0] } = this.axes || {}, side = ((e.at.x - p.x) * right[0] + (e.at.z - p.z) * right[2]) / .25;
        this.glass.hit(Math.max(-1, Math.min(1, side)), e.at.y > p.y - .2 ? 1 : .45, now);
      }
      if (e.cat) { this.card?.free('b' + e.ball); if (!still) this.kick(e.at.x, e.at.y - .1, e.at.z, 24, 2, [0, 0], now, .16); continue; }
      const v = b ? [b.vx, b.vy - SNOW.gravity * (e.tick - b.born) / HZ, b.vz] : [0, -8, 0], fast = Math.hypot(...v) || 1, dir = v.map(n => n / fast);
      const s = this.card && (this.card.rename('b' + e.ball, key) || this.card.slot(key, now, 'ball'));
      const p = e.seat === undefined ? null : players[e.seat], hold = { key, s, born: now, seat: p ? e.seat : null, life: p ? BODY : STONE, strike: null, box: { pull: [0, -9.8, 0] } };
      const lies = !p && this.#under(e.at);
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
        if (lies) { hold.life = 6; hold.heap = [e.at.x, e.at.z]; this.bed.dig(e.at.x, e.at.z, .15 + .06 * e.power, .6, .5); }
        else this.#knock(e.at);
        if (lies) e.at = { ...e.at, y: e.at.y + lies * .6 };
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
        // (Most of it is over in half a second: after that, and far away, it is worked every other picture, and not for as long.)
        const far = this.#far(...(p ? [p.x, p.y, p.z] : q.mid)), turn = age < (far > 9 ? .25 : .5) || (q.turn = !q.turn);
        if (q.strike || (turn && age < (far > 9 ? WORK / 2 : WORK))) { this.card.move(q.s, this.dt, q.box, q.strike, far); q.strike = null; }
      }
      if (q.heap && age > q.life - 2.5) { this.bed.heap(...q.heap, .19, .05); q.heap = null; } // (what fell on snow is snow lying there)
      const melt = Math.max(0, (age - q.life + 2.5) / 2.5), look = { reach: .46, iso: .3 + .75 * melt, size: .16 * (1 - melt), flat: true };
      if (!p) this.#lump(draw, q.s, ...q.mid.map((v, i) => q.s ? v : v - q.n[i] * .2 * SPLAT), { ...look, big: SPLAT });
      else if (!(q.head && q.seat === self)) {
        const t = ((p.yaw || 0) - q.yaw) * Math.PI / 180, c = Math.cos(t), n = Math.sin(t);
        this.#lump(draw, q.s, p.x + q.off[0] * c + q.off[2] * n, p.y + q.off[1], p.z - q.off[0] * n + q.off[2] * c, { ...look, yaw: t });
      }
      return true;
    });
  }

  // How deep the snow is under a place on it, or 0 where the place is not on the snow.
  #under(at) {
    const ground = snowGround(at.x, at.z, true);
    return this.bed && ground !== null && Math.abs(at.y - ground) < .3 ? Math.max(0, this.bed.depth(at.x, at.z) - .01) : 0;
  }
  #far(x, y, z) { return this.eye ? Math.hypot(x - this.eye.x, y - this.eye.y, z - this.eye.z) : 0; }
  #knock(at) {
    const top = WALK.y + WALK.rail;
    if (this.bed && Math.abs(Math.hypot(at.x, at.z) - WALK.railAt) < .3 && Math.abs(at.y - top) < .3) this.bed.knock(at.x, at.z);
  }

  // A body's feet in the snow, once a picture. `feet`: gait.mjs's two, or
  // nothing on a wheel or a board; `sole`: how high the ground under it is.
  // Gives true where it stands on snow.
  tread(seat, p, feet, sole, now, still) {
    const ground = snowGround(p.x, p.z, true), on = ground !== null && Math.abs(sole - ground) < .35 && this.depthAt(p.x, p.z) > .012;
    let was = this.#steps.get(seat);
    if (!was) this.#steps.set(seat, was = { x: p.x, z: p.z, vy: 0, air: false, feet: [{}, {}], at: 0 });
    if (was.at === now) return on;
    // (How fast it goes is measured: a friend's row may not say.)
    const dt = Math.min(.1, Math.max(.004, (now - was.at) / 1000)), dx = p.x - (was.px ?? p.x), dy = p.y - (was.py ?? p.y), dz = p.z - (was.pz ?? p.z), ease = 1 - Math.exp(-dt * 18), jumped = Math.hypot(dx, dz) > 2;
    was.vx = jumped ? 0 : (was.vx || 0) + (dx / dt - (was.vx || 0)) * ease; was.vz = jumped ? 0 : (was.vz || 0) + (dz / dt - (was.vz || 0)) * ease;
    Object.assign(was, { at: now, px: p.x, py: p.y, pz: p.z });
    if (jumped) { was.x = p.x; was.z = p.z; }
    const speed = Math.hypot(was.vx, was.vz), run = Math.max(0, Math.min(1, (speed - 2.6) / 5)), way = speed > .3 ? [was.vx / speed, was.vz / speed] : [0, 0];
    if (!p.onGround) { was.air = true; was.vy = Math.min(was.vy, p.vy ?? (Math.abs(dy) < 2 ? dy / dt : 0)); was.feet[0].down = was.feet[1].down = false; return on; }
    if (was.air) { // down again
      const hard = Math.min(1, Math.max(0, -was.vy - 3) / 12);
      if (on && hard > .1) { this.bed?.dig(p.x, p.z, .2 + .16 * hard, .55 + .3 * hard, .5); if (!still) this.kick(p.x, ground, p.z, 12 + 34 * hard, 1.4 + 2.4 * hard, [0, 0], now, .24); }
      was.air = false; was.vy = 0;
    }
    if (!on) { was.feet[0].down = was.feet[1].down = false; was.x = p.x; was.z = p.z; return on; }
    if (feet) feet.forEach((f, i) => {
      const w = was.feet[i];
      if (f.down && (!w.down || Math.hypot(f.x - w.x, f.z - w.z) > .11)) {
        this.bed?.print(f.x, f.z, f.yaw, .74 + .16 * run, run);
        if (!still && speed > 1.2) this.kick(f.x, ground, f.z, 3 + 14 * run, .7 + 1.5 * run, [way[0] * speed * .3, way[1] * speed * .3], now, .07);
        Object.assign(w, { x: f.x, z: f.z });
      } else if (!f.down && w.down && !still && speed > 1.8) // the toe goes, and throws snow back and up
        this.kick(w.x, ground, w.z, 7 + 30 * run, 1.3 + 2.5 * run, [way[0] * speed * .12, way[1] * speed * .12], now, .12);
      w.down = f.down;
    });
    else {
      const gone = Math.hypot(p.x - was.x, p.z - was.z);
      if (gone > .07) {
        const cuts = Math.min(8, Math.ceil(gone / .07));
        for (let k = 1; k <= cuts; k++) this.bed?.dig(was.x + (p.x - was.x) * k / cuts, was.z + (p.z - was.z) * k / cuts, .06, .6, .3);
        if (!still && speed > 2) this.kick(p.x, ground, p.z, 2 + 5 * run, .5 + 1.4 * run, [way[0] * speed * .15, way[1] * speed * .15], now, .1);
        was.x = p.x; was.z = p.z;
      }
      return on;
    }
    was.x = p.x; was.z = p.z;
    return on;
  }
  // 🐈 Raxcat in the snow: the track she leaves, the powder she throws, and how high on it she stands.
  // (`flung`: thrown, she comes down whole, lies on top of it and leaves a crater at every bounce.)
  paws(at, speed, now, still, flung = false) {
    const ground = snowGround(at.x, at.z, true), up = ground === null ? 9 : at.y - ground, deep = this.depthAt(at.x, at.z), was = this.trail ??= { x: at.x, z: at.z, up: 0 };
    if (up < .16 && deep > .012) {
      const gone = Math.hypot(at.x - was.x, at.z - was.z), landed = was.up > .3;
      if (landed) { this.bed?.dig(at.x, at.z, flung ? .34 : .2, .6, .5); if (!still) this.kick(at.x, ground, at.z, flung ? 70 : 26, flung ? 3.4 : 2.2, [0, 0], now, flung ? .4 : .22); }
      else if (gone > .2) { this.bed?.dig(at.x, at.z, .06, .7, .35); if (!still && speed > 2) this.kick(at.x, ground, at.z, 5, 1.3, [0, 0], now, .1); }
      if (landed || gone > .2) { was.x = at.x; was.z = at.z; was.up = 0; }
    } else was.up = Math.max(was.up, up);
    return (flung ? .92 : .6) * deep * Math.max(0, 1 - up);
  }
  depthAt(x, z) { return this.bed?.rows ? this.bed.depth(x, z) : snowGround(x, z) === null ? 0 : .06; }
  // Powder thrown up from a place: grains that fall, and a little cloud of it that hangs.
  kick(x, ground, z, count, up, [bx, bz], now, wide) {
    const y = Math.max(ground + .11, ground + this.depthAt(x, z) - .04);
    for (let k = 0; k < count; k++) {
      const a = Math.random() * TURN, out = Math.random() * up * .55, haze = k % 3 === 0;
      this.#powder.push({ x: x + Math.sin(a) * wide * Math.random(), y, z: z + Math.cos(a) * wide * Math.random(),
        vx: bx * (.5 + Math.random()) + Math.sin(a) * out, vy: up * (haze ? .25 + .3 * Math.random() : .4 + .9 * Math.random()), vz: bz * (.5 + Math.random()) + Math.cos(a) * out,
        s: haze ? .08 + .09 * Math.random() : .010 + .034 * Math.random() ** 2, haze, shade: k % 2, born: now, life: haze ? 700 + 600 * Math.random() : 380 + 420 * Math.random() });
    }
    if (this.#powder.length > 700) this.#powder.splice(0, this.#powder.length - 700);
  }

  // The falling flakes and the loose powder as one half-clear mesh. A flake
  // is a point of an endless lattice that falls and drifts with the wind;
  // the box round the eye is where it is drawn. `density` 0 to 1. `eighths`
  // takes how solid each quad is. `misses` (project.mjs) passes over a flake
  // outside the picture: the box goes all the way round the eye.
  air({ eye, ride, right, up, now, wind, blown, density, still, players, soft, ground, quads = 1500, misses = null }) {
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
    players.forEach(p => {
      if (!p || p.alive === false) return;
      const speed = Math.hypot(p.vx || 0, p.vz || 0);
      if (Math.hypot(p.x - eye.x, p.z - eye.z) < HALF) near.push({ p, speed });
    });
    const eighths = [], count = Math.min(flakes.length, Math.round(quads * Math.min(1, .3 + .8 * density)));
    const streak = ride && !still ? Math.min(1, Math.max(0, Math.hypot(ride.x, ride.y, ride.z) - 3) / 9) : 0;
    const trail = streak ? .03 * streak * Math.hypot(ride.x, ride.y, ride.z) : 0;
    const puffs = this.bed?.puffs; // (a card without the lying snow has the grains and no clouds)
    if (puffs) this.bed.puffing = 0;
    this.axes = { right, up };
    const mesh = model(({ quad }) => {
      const flake = (x, y, z, s, ink, k) => {
        const c = (u, v) => [x + (right[0] * u + up[0] * v) * s, y + (right[1] * u + up[1] * v) * s, z + (right[2] * u + up[2] * v) * s];
        quad(c(0, -1), c(1, 0), c(0, 1), c(-1, 0), ink);
        eighths.push(k);
      };
      const line = (p, q, w, v, ink, k) => { // (between two places, as wide at each as told, square to the eye)
        quad([p[0] - right[0] * w, p[1], p[2] - right[2] * w], [p[0] + right[0] * w, p[1], p[2] + right[2] * w], [q[0] + right[0] * v, q[1], q[2] + right[2] * v], [q[0] - right[0] * v, q[1], q[2] - right[2] * v], ink);
        eighths.push(k);
      };
      const puff = (x, y, z, size, much, own) => { if (puffs && this.bed.puffing < puffs.length / 8 && Math.hypot(x - eye.x, y - eye.y, z - eye.z) > .5) puffs.set([x, y, z, size, much, own, 0, 0], this.bed.puffing++ * 8); };
      if (this.utc && this.dress) drawGeyser({ utc: this.utc, count: quads > 1000 ? 420 : 180, still, puff, floor: (x, z) => (ground(x, z, true) ?? 0) + this.depthAt(x, z),
        streak: (p, vy, w, ink, k) => line([p.x, p.y - Math.max(.05, vy * .035), p.z], [p.x, p.y, p.z], w * .4, w, ink, k),
        flake: (x, y, z, s, ink, k) => { const d = Math.hypot(x - eye.x, y - eye.y, z - eye.z); if (d > .4) flake(x, y, z, Math.max(Math.min(s, d * .009), .0034 * d), ink, k); },
        strip: (y0, y1, w0, w1, ink, k) => line([0, y0, 0], [0, y1, 0], w0, w1, ink, k) });
      // (What bodies throw up first: should the picture run out of room, the far flakes go.)
      this.#powder = this.#powder.filter(g => now - g.born < g.life);
      for (const g of this.#powder) {
        const a = (now - g.born) / 1000, k = 1 - (now - g.born) / g.life, slow = (1 - Math.exp(-2.2 * a)) / 2.2;
        if (g.haze) { // (a puff: it spreads, hangs and thins, and the wind has it)
          const x = g.x + g.vx * slow + blown.x * wind * .3 * a, y = g.y + g.vy * slow - .12 * a * a, z = g.z + g.vz * slow + blown.z * wind * .3 * a, size = g.s * (1 + 3.2 * a);
          puff(x, y, z, size * 1.7, Math.min(1, 1.5 * k), g.born % 7 + g.s);
          continue;
        }
        const x = g.x + g.vx * slow, y = g.y + g.vy * slow - 4.2 * a * a, z = g.z + g.vz * slow;
        if (a > .15 && y < g.y - .06) continue;
        flake(x, y, z, Math.min(g.s * (1 + a), .012 * Math.hypot(x - eye.x, y - eye.y, z - eye.z)), g.shade ? 0x9fb3d2 : 0xffffff, Math.max(1, Math.round(7 * Math.min(1, 1.6 * k))));
      }
      for (let i = 0; i < count; i++) {
        const f = flakes[i], { span, tall } = f.box, half = span / 2;
        let x = wrap(f.x + this.driftX + .35 * Math.sin(t * .7 + f.p) - eye.x + half, span) - half;
        let z = wrap(f.z + this.driftZ + .3 * Math.cos(t * .57 + f.p * 1.7) - eye.z + half, span) - half;
        const y = wrap(f.y - this.fall * f.v - eye.y + tall * .4, tall) - tall * .4;
        const d = Math.hypot(x, y, z);
        if (d < .3 || d > half) continue;
        x += eye.x; z += eye.z;
        const wy = y + eye.y;
        if (misses) { // (room about it for its own size, and beside a body for the push that may bring it into the picture)
          let room = .2 + trail;
          for (const { p } of near) if (Math.abs(x - p.x) < 1.1 && Math.abs(z - p.z) < 1.1) { room = 2 + trail; break; }
          if (misses(x, wy, z, room)) continue;
        }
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
        if (misses?.(x, wy, z, s * 2.2 + trail)) continue;
        if (streak && d < 6) { // run at it and the near snow draws out into lines
          const tail = .03 * streak * (1 - d / 6), ax = ride.x * tail, ay = ride.y * tail, az = ride.z * tail;
          quad([x - right[0] * s, wy - right[1] * s, z - right[2] * s], [x + right[0] * s, wy + right[1] * s, z + right[2] * s],
            [x + ax + right[0] * s, wy + ay + right[1] * s, z + az + right[2] * s], [x + ax - right[0] * s, wy + ay - right[1] * s, z + az - right[2] * s], 0xf2f7ff);
          eighths.push(4);
        }
        flake(x, wy, z, s, 0xf2f7ff, k);
        if (soft && d < 5) flake(x, wy, z, s * 2.1, 0xe4eeff, 1);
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
