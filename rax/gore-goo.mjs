// 🫠 Gore that sticks (2026-12-26, @jeffrey: "make it rlly gooey … gooball style
// rendering … nassssssty, sticky bonks"). gore.mjs throws the pieces; this makes
// them wet. A piece slaps what it meets and holds, a string of slime between them:
// a heavy one is yanked back on it, a small one stays, slides down the wall and
// lets go. It sticks to bodies too. Strings thin as they stretch, and snap into beads.
//
// `gooModel` hands the picture smooth unions of spheres (goo.mjs), with a few
// plain triangles for each where a host has no pass for them. Only the live view
// asks for any of it: a printed shirt (gib-print.mjs) keeps the gore it was made of.
import { STEP, wounds } from './gore-body.mjs';
const v = (x = 0, y = 0, z = 0) => ({ x, y, z });
const add = (a, b, k = 1) => v(a.x + b.x * k, a.y + b.y * k, a.z + b.z * k);
const sub = (a, b) => add(a, b, -1);
const dot = (a, b) => a.x * b.x + a.y * b.y + a.z * b.z;
const len = a => Math.hypot(a.x, a.y, a.z);
const unit = a => { const l = len(a); return l > 1e-6 ? v(a.x / l, a.y / l, a.z / l) : v(0, 1, 0); };
const clamp = (x, lo, hi) => Math.max(lo, Math.min(hi, x));

export const GOO = Object.freeze({ strings: 40, fields: 152, balls: 8, far: 45, worn: 5, pull: 34, heavy: ['torso', 'head', 'limb'] });
const BLOOD = [150, 6, 16], DEEP = [84, 2, 10], FLESH = [206, 52, 58], FAT = [236, 176, 128], SLIME = [178, 14, 24];
// A gob's lumps about its middle, and what each is made of.
const LUMPS = [[0, 0, 0, .075, SLIME], [.06, .025, .02, .05, FLESH], [-.055, .03, -.03, .052, BLOOD], [.01, -.05, .05, .046, DEEP], [-.02, .05, .045, .036, FAT]];
// Where a part was torn: how far along its own length (gore.mjs centres them), and how thick.
const TORN = { 'gib-torso': [[.31, .085], [-.31, .1]], 'gib-head': [[-.2, .07]], 'gib-limb': [[.23, .06]], 'gib-hand': [[.03, .035]] };

export function turned(p, { yaw = 0, pitch = 0, roll = 0 }) {
  const rx = p.x * Math.cos(roll) - p.y * Math.sin(roll), ry = p.x * Math.sin(roll) + p.y * Math.cos(roll);
  const py = ry * Math.cos(pitch) - p.z * Math.sin(pitch), pz = ry * Math.sin(pitch) + p.z * Math.cos(pitch);
  return v(rx * Math.cos(yaw) + pz * Math.sin(yaw), py, -rx * Math.sin(yaw) + pz * Math.cos(yaw));
}

export class Sticky {
  constructor(gore) { this.gore = gore; this.strings = []; this.bodies = []; }
  clear() { this.strings = []; }

  // A string from `from`, a place or a piece, to the piece `to`. Past `snap` metres, or `life` seconds, it parts.
  string(from, to, { r = .03, snap = 1.5, life = 5, rest = .15, doll = null } = {}) {
    if (this.strings.length >= GOO.strings) this.strings.shift();
    this.strings.push({ from, to, doll, r, snap: snap * (.7 + this.gore.random() * .6), life, rest, born: this.gore.time });
  }

  // A body that has just come apart is still strung together.
  tie(pieces) {
    const torso = pieces.find(g => g.kind === 'torso');
    if (!torso) return;
    for (const g of pieces) if (g !== torso && g.kind !== 'hand')
      this.string(torso, g, { r: g.kind === 'meat' ? .024 : .042, snap: g.kind === 'meat' ? 1.4 : 2.1, life: 2.5 });
  }

  // A piece has met something. True when it is dealt with here.
  bonk(g, { normal: n }, speed) {
    const gore = this.gore;
    if (g.kind === 'dry') return false;
    const foot = add(g.at, n, -.02), heavy = GOO.heavy.includes(g.kind);
    g.wobble = clamp(speed / 14, .2, 1); g.hitAt = gore.time;
    if (speed > 1.5) gore.splat(foot, n, heavy ? 1.2 : .8);
    gore.hear('bonk', g.at, speed, heavy ? 1.3 : .6 * (g.scale || 1), g.bounces);
    g.bounces = (g.bounces || 0) + 1;
    // A heavy or a fast piece comes off once, on a string that pulls it back.
    if (g.bounces === 1 && speed > (heavy ? 3 : 9)) {
      g.vel = add(g.vel, n, -1.35 * dot(g.vel, n));
      g.vel = v(g.vel.x * .42, g.vel.y * .42, g.vel.z * .42);
      g.spin = v(g.spin.x * .5, g.spin.y * .5, g.spin.z * .5);
      this.string(foot, g, { r: heavy ? .055 : .034, snap: heavy ? 1.5 : 1, life: 4 });
      return true;
    }
    this.stick(g, n);
    return true;
  }

  stick(g, n) {
    const gore = this.gore, floor = n.y > .5;
    g.vel = v();
    g.stuck = { n: { ...n }, slide: 0, until: floor ? Infinity : gore.time + (n.y < -.5 ? .8 : 1) + gore.random() * 2.5 };
    if (floor) g.resting = true;
    gore.hear('stick', g.at, 3, g.scale || 1);
  }

  // Slapped on to somebody: it rides on them for a while.
  wear(g, body) {
    const gore = this.gore, dx = g.at.x - body.x, dz = g.at.z - body.z, d = Math.hypot(dx, dz) || 1;
    g.on = { seat: body.seat, a: Math.atan2(dx / d, dz / d) - body.yaw, y: g.at.y - body.base, until: gore.time + 3 + gore.random() * 5 };
    g.vel = v(); g.wobble = 1; g.hitAt = gore.time;
    gore.hear('bonk', g.at, 7, .7);
    gore.hear('stick', g.at, 4, 1);
  }

  // What holds a piece this step. True when it is held, and does not fly.
  hold(g, dt, solids, half) {
    const gore = this.gore;
    if (g.kind === 'dry') return false;
    if (g.on) {
      const body = this.bodies.find(b => b.seat === g.on.seat);
      if (body && gore.time < g.on.until) {
        const a = g.on.a + body.yaw, r = .25;
        g.on.y = Math.max(.3, g.on.y - .035 * dt);
        g.at = v(body.x + Math.sin(a) * r, body.base + g.on.y, body.z + Math.cos(a) * r);
        g.stuck = { n: v(Math.sin(a), 0, Math.cos(a)) };
        return true;
      }
      g.on = g.stuck = null; g.worn = true;
      return false;
    }
    if (g.stuck) {
      const { n } = g.stuck;
      if (gore.time < g.stuck.until) return true;
      const wall = Math.abs(n.y) < .5 && gore.hit(add(g.at, n, .05), v(-n.x, -n.y, -n.z), .3, solids, half) || Math.abs(n.y) < .5 && half && !gore.slab && Math.max(Math.abs(g.at.x), Math.abs(g.at.z)) > half - .2;
      if (wall && g.stuck.slide < 1.4) {
        // Down the wall, slower and faster as slime goes, and a drip now and then.
        const step = dt * (.12 + .22 * (.5 + .5 * Math.sin(gore.time * 2.3 + g.born * 9)));
        if (!gore.hit(g.at, v(0, -1, 0), step + .07, solids, half)) {
          g.at.y -= step; g.stuck.slide += step;
          if (gore.random() < dt * 1.6) gore.drop(add(g.at, n, .04), v(n.x * .2, -.2, n.z * .2), .7);
          return true;
        }
        g.stuck.until = Infinity;
        return true;
      }
      // It lets go, and hangs by a string until that parts.
      this.string(add(g.at, n, -.04), g, { r: .04, snap: 1.1, life: 3 });
      g.stuck = null; g.at = add(g.at, n, .06); g.vel = v(n.x * .3, -.1, n.z * .3); g.bounces = 1;
      return false;
    }
    if (!g.worn && !GOO.heavy.includes(g.kind) && gore.time - g.born > .1)
      for (const b of this.bodies) {
        const y = g.at.y - b.base;
        if (y < .35 || y > (b.self ? 1.1 : 1.7) || Math.hypot(g.at.x - b.x, g.at.z - b.z) > .38) continue;
        if (gore.gibs.filter(o => o.on?.seat === b.seat).length >= GOO.worn) continue;
        this.wear(g, b);
        return true;
      }
    return false;
  }

  step(dt) {
    const gore = this.gore, alive = new Set(gore.gibs);
    this.strings = this.strings.filter(s => {
      if (s.doll && !gore.dolls.includes(s.doll) || [s.from, s.to].some(end => end.vel && !alive.has(end))) return false;
      const a = s.from.at || s.from, b = s.to.at, away = sub(b, a), L = len(away);
      if (L > s.snap || gore.time - s.born > s.life) {
        if (L > .25) {
          for (let k = 1; k < 5; k++) gore.drop(add(a, away, k / 5), v((gore.random() - .5) * .8, .4, (gore.random() - .5) * .8), .8);
          gore.hear('snap', add(a, away, .5), 3, s.r * 20);
        }
        return false;
      }
      // It pulls, the more the further, and drags on what it holds.
      if (L > s.rest) for (const [g, k] of [[s.to, -1], [s.from, 1]]) if (g.was) {
        if (!g.held) g.was = add(g.was, away, -k * GOO.pull * .16 * (s.r / .055) * (L - s.rest) / L * dt * STEP); // (a joint of a body, gore-body.mjs)
      } else if (g.vel && !g.stuck && !g.resting && !g.on) {
        g.vel = add(g.vel, away, k * GOO.pull * (s.r / .055) * (L - s.rest) / L * dt);
        g.vel = v(g.vel.x * (1 - 1.2 * dt), g.vel.y * (1 - 1.2 * dt), g.vel.z * (1 - 1.2 * dt));
      }
      return true;
    });
  }
}

const ball = (p, radius, color, flat) => ({ center: [p.x, p.y, p.z], radius, color, flat });

// Spheres sunk in a surface, so that a low round cap shows: a puddle is a few of them.
function cap(at, n, wide, high, color) {
  const R = (wide * wide + high * high) / (2 * high);
  return ball(add(at, n, high - R), R, color, true);
}

// Everything wet in `gore` as fields, the ones that matter most first. What is
// past the count or too far away is left in `drops` and `splats` for plain shapes.
export function gooFields(gore, eye) {
  const fields = [], rest = { drops: [], splats: [] }, now = gore.time;
  const near = p => Math.hypot(p.x - eye.x, p.y - eye.y, p.z - eye.z) < GOO.far;
  const field = (blend, balls) => { if (balls.length && fields.length < GOO.fields) { fields.push({ blend, material: 'gore', balls }); return true; } return false; };
  for (const g of gore.gibs) {
    if (g.kind === 'dry' || !near(g.at)) continue;
    // A hit sets it shaking like a jelly.
    const since = now - (g.hitAt ?? -9), shake = (g.wobble || 0) * Math.exp(-since * 4) * Math.sin(since * 38);
    const n = g.stuck?.n, flat = n ? .5 : 0;
    const lay = (p, r, color) => {
      let o = p;
      if (n) { const d = dot(o, n); o = add(o, n, -d * (flat + shake * .4)); o = v(o.x * (1.25 + shake * .3), o.y * (1.25 + shake * .3), o.z * (1.25 + shake * .3)); }
      return ball(add(g.at, o), r * (1 + shake * .18), color);
    };
    if (g.part === 'gib-meat') {
      const s = g.scale || 1, balls = LUMPS.map(([x, y, z, r, color]) => lay(turned(v(x * s, y * s, z * s), g), r * s, color));
      if (n && Math.abs(n.y) < .5) balls.push(ball(add(g.at, v(0, -(.1 + (g.stuck.slide || 0) * .1) * s, 0)), .028 * s, SLIME)); // (sagging off the wall)
      field(.05 * s, balls);
    } else for (const [along, r] of TORN[g.part] || []) {
      const up = turned(v(0, along, 0), g), side = turned(v(r * .6, along * 1.08, r * .3), g), other = turned(v(-r * .55, along * .96, -r * .4), g);
      field(.05, [ball(add(g.at, up), r, SLIME), ball(add(g.at, side), r * .62, FLESH), ball(add(g.at, other), r * .66, DEEP)]);
    }
  }
  for (const s of gore.sticky?.strings || []) {
    const a = s.from.at || s.from, b = s.to.at, L = len(sub(b, a));
    if (L < .05 || !near(b)) continue;
    // One string is two fields, so that its beads lie close enough to join.
    const r = s.r * clamp(Math.sqrt(.3 / Math.max(.05, L)), .34, 1.1), sag = Math.max(0, .3 * (1 - L / s.snap)) * L, many = L > 1.6 ? 22 : L > .6 ? 15 : 8;
    const at = k => { const t = k / (many - 1); return ball(add(add(a, sub(b, a), t), v(0, -sag * 4 * t * (1 - t), 0)), r * (.55 + 1.1 * (2 * t - 1) ** 2 + .4 * Math.max(0, Math.sin(k * 1.9 + s.born * 7 + now * 5)) ** 3), k % 3 ? SLIME : BLOOD); };
    const row = Array.from({ length: many }, (_, k) => at(k)), blend = Math.max(.03, L / many * 1.3);
    for (let k = 0; k + 1 < many; k += 7) field(blend, row.slice(k, k + 8));
  }
  // The two faces of every tear, raw and running, with the bone in the middle.
  for (const d of gore.dolls) if (d.jointed) for (const { at, from, r } of wounds(d)) {
    if (!near(at)) continue;
    const out = unit(sub(at, from)), across = unit(v(-out.z, .2, out.x));
    field(.045, [ball(at, r, SLIME), ball(add(add(at, out, r * .45), across, r * .5), r * .6, FLESH), ball(add(add(at, out, r * .4), across, -r * .55), r * .62, DEEP),
      ball(add(at, out, r * .95), r * .34, FAT), ball(add(at, v(0, -r * 1.1, 0)), r * .4, BLOOD)]);
  }
  for (const sp of gore.spurts) if (!sp.doll.jointed) {
    const at = sp.doll.points[sp.joint].at;
    if (near(at)) field(.05, [ball(at, .07, SLIME), ball(add(at, v(.03, .04, .01)), .04, FLESH), ball(add(at, v(-.035, .025, -.02)), .042, DEEP)]);
  }
  // Drops that fly together run together.
  const heap = new Map();
  for (const d of gore.drops) {
    if (!near(d.at)) { rest.drops.push(d); continue; }
    const key = Math.floor(d.at.x / .6) + ',' + Math.floor(d.at.y / .6) + ',' + Math.floor(d.at.z / .6);
    const list = heap.get(key); if (list) list.push(d); else heap.set(key, [d]);
  }
  const groups = [...heap.values()].flatMap(list => Array.from({ length: Math.ceil(list.length / 8) }, (_, k) => list.slice(k * 8, k * 8 + 8))).sort((a, b) => b.length - a.length);
  const spare = Math.min(22, gore.splats.length); // (kept for the puddles)
  for (const list of groups) {
    if (fields.length >= GOO.fields - spare) { rest.drops.push(...list); continue; }
    // Each has a tail along its way, and what is close is drawn together into ropes.
    const balls = list.flatMap(d => { const t = Math.min(.028, .16 / (len(d.vel) || 1)); return list.length > 4 ? [ball(add(d.at, d.vel, -t * .5), .044 * d.size, SLIME)] :
      [ball(d.at, .042 * d.size, SLIME), ball(add(d.at, d.vel, -t), .026 * d.size, BLOOD)]; });
    field(list.length > 4 ? .24 : .15, balls);
  }
  // Puddles: stains lying close on one surface are one pool. On a wall each runs down.
  const pools = [];
  for (const p of [...gore.splats].reverse()) {
    const age = now - p.born, fade = clamp((40 - age) / 6, 0, 1), n = p.normal;
    if (!near(p.at) || fade <= 0) { rest.splats.push(p); continue; }
    const grow = 1 - .55 * Math.exp(-age * 3), wide = clamp(.17 * p.size * grow, .03, .26) * Math.sqrt(fade), high = clamp(.034 * p.size, .016, .04) * fade;
    const set = [cap(p.at, n, wide, high, SLIME)];
    if (Math.abs(n.y) < .5) {
      const run = Math.min(.5, .1 * p.size * Math.sqrt(age * 2) + (p.turn % .1));
      set.push(cap(add(p.at, v(0, -run * .5, 0)), n, wide * .3, high * .7, BLOOD), cap(add(p.at, v(0, -run, 0)), n, wide * .36, high, SLIME));
    } else set.push(cap(add(p.at, v(Math.cos(p.turn) * wide * 1.15, 0, Math.sin(p.turn) * wide * 1.15)), n, wide * .5, high * .7, BLOOD));
    const pool = pools.find(q => q.balls.length + set.length <= 8 && dot(q.n, n) > .9 && len(sub(q.at, p.at)) < .7);
    if (pool) { pool.balls.push(...set); pool.stains.push(p); } else pools.push({ at: p.at, n, balls: set, stains: [p] });
  }
  for (const q of pools) if (!field(.03, q.balls)) rest.splats.push(...q.stains);
  return { fields, ...rest };
}

// Four sides for each ball: what a mirror, or a card already at its limit, draws instead.
const TETRA = [[0, 1, 2], [0, 2, 3], [0, 3, 1], [1, 3, 2]].flat(), CORNER = [[0, 1.3, 0], [1.2, -.5, 0], [-.6, -.5, 1.05], [-.6, -.5, -1.05]];
export function gooModel(fields) {
  let count = 0;
  for (const f of fields) count += f.balls.length;
  const made = new Float32Array(count * 72);
  let at = 0;
  made.volumes = fields.map(f => {
    const start = at;
    for (const { center: [x, y, z], radius, color, flat } of f.balls) for (const c of TETRA) {
      const [a, b, d] = CORNER[c], r = flat ? 0 : radius;
      made[at++] = x + a * r; made[at++] = y + b * r; made[at++] = z + d * r;
      made[at++] = color[0]; made[at++] = color[1]; made[at++] = color[2];
    }
    return { ...f, start, end: at };
  });
  return made;
}
