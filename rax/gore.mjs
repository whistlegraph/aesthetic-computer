// 🩸 Gore: what a body does when a round or a blast ends it, drawn on each
// page (the server only says where it was struck: match.mjs hitZone).
// After Unreal Tournament 2004: a body a round ends falls as a ragdoll
// (Karma's PHYS_KarmaRagdoll), one a blast ends comes apart into gibs
// (xPawnGibGroup: head, torso, upper arms, calves, and meat), and a part
// that comes away spurts from where it was (BloodJet) and leaves splats
// (BloodSplatter) on what it lands on.
//
//   ragdoll  Jakobsen's verlet (Hitman, 2001): a point at each joint, a stick
//            for each bone, the torso braced so it stays a box, soft stops
//            so knees and elbows do not fold the wrong way; the floor, the
//            room's walls and what is built there push the points out.
//   gib      a rigid piece that tumbles, bounces off what it meets keeping
//            0.65 of its speed (Gib.DampenFactor) with a fresh spin, trails
//            blood for 1.8 s and splats where it lands hard.
//   spurt    a stump's jet, pulsing with a heartbeat that fades over 3 s.
//   splat    a flat stain on the floor or a wall, one of three shapes, that
//            shrinks away after 40 s; no more than MAX_SPLATS at once.
//
// The view draws what `draws()` returns with its own models (view.mjs):
// { part, seat, x, y, z, yaw, pitch, roll, scale }. `part` is one of torso,
// head, limb, hand (a ragdoll's, drawn from their joints), gib-torso, gib-head,
// gib-limb, gib-hand, gib-meat (flying, centred), drop, splat0, splat1, splat2.
import { bowlHeight } from './skate-bowl.mjs';
import { surfaceHit, TOWER_DROP } from './world.mjs';
import { Sticky } from './gore-goo.mjs';
import { Body, LIMBS, STEP, drawBody, push, skeleton, stepBody, tear, whirl, wounds } from './gore-body.mjs';

const G = 18; // A little over the world's gravity: a body falls heavily.
const SUB = 3; // Physics steps a frame (verlet holds together better in short steps).
const RELAX = 6; // Constraint passes a step.
const CORPSE_SECONDS = 9;
const GIB_SECONDS = 8; // (Gib.LifeSpan)
const TRAIL_SECONDS = 1.8; // (Gib's trail: LifeSpan 1.8)
const SPURT_SECONDS = 3.2;
const SPLAT_SECONDS = 40;
export const MAX_SPLATS = 96;
const MAX_DROPS = 260;
const DAMPEN = 0.65;
export const MAX_EVENTS = 64;
// How big a piece sounds when it lands (a torso thuds, a hand slaps).
const HEFT = { torso: 1.6, head: 1.1, limb: 0.9, hand: 0.5, meat: 0.4, bit: 0.35 };

// The body as view.mjs draws it, from the feet (base): joints and lengths.
const LIMB = 0.46, HIP = 0.68, SHOULDER = 1.27, NECK = 1.33, PELVIS = 0.71, CROWN = 1.88;
const HEAD_UP = 0.26, TORSO_UP = 0.31; // a part's middle above the joint it hangs from (head box 1.38–1.80, torso 0.71–1.33)
const JOINTS = ['pelvis', 'neck', 'crown', 'shoulderL', 'shoulderR', 'handL', 'handR', 'hipL', 'hipR', 'footL', 'footR'];
// Bones: [a, b] kept at their rest length. The torso's corners are braced.
const BONES = [
  ['pelvis', 'neck'], ['neck', 'crown'], ['shoulderL', 'shoulderR'], ['hipL', 'hipR'],
  ['shoulderL', 'pelvis'], ['shoulderR', 'pelvis'], ['hipL', 'neck'], ['hipR', 'neck'],
  ['shoulderL', 'hipL'], ['shoulderR', 'hipR'], ['shoulderL', 'neck'], ['shoulderR', 'neck'],
  ['hipL', 'pelvis'], ['hipR', 'pelvis'], ['crown', 'shoulderL'], ['crown', 'shoulderR'],
  ['shoulderL', 'handL'], ['shoulderR', 'handR'], ['hipL', 'footL'], ['hipR', 'footR'],
];
// Soft stops (at least this far apart): a knee cannot fold into the chest, a hand into the face.
const STOPS = [['footL', 'neck', 0.95], ['footR', 'neck', 0.95], ['handL', 'crown', 0.35], ['handR', 'crown', 0.35],
  ['footL', 'footR', 0.12], ['handL', 'hipL', 0.2], ['handR', 'hipR', 0.2]];
// What a zone takes away: the joints that leave with it, the part it becomes, and the stump it leaves.
const ZONES = {
  head: { leaves: ['crown'], part: 'head', stump: 'neck' },
  'arm-left': { leaves: ['handL'], part: 'limb', stump: 'shoulderL', hand: true },
  'arm-right': { leaves: ['handR'], part: 'limb', stump: 'shoulderR', hand: true },
  'leg-left': { leaves: ['footL'], part: 'limb', stump: 'hipL' },
  'leg-right': { leaves: ['footR'], part: 'limb', stump: 'hipR' },
};

const v = (x = 0, y = 0, z = 0) => ({ x, y, z });
const add = (a, b, k = 1) => v(a.x + b.x * k, a.y + b.y * k, a.z + b.z * k);
const sub = (a, b) => v(a.x - b.x, a.y - b.y, a.z - b.z);
const dot = (a, b) => a.x * b.x + a.y * b.y + a.z * b.z;
const cross = (a, b) => v(a.y * b.z - a.z * b.y, a.z * b.x - a.x * b.z, a.x * b.y - a.y * b.x);
const len = (a) => Math.hypot(a.x, a.y, a.z);
const unit = (a, or = v(0, 1, 0)) => { const l = len(a); return l > 1e-6 ? v(a.x / l, a.y / l, a.z / l) : or; };

// The three angles view.mjs's draw takes (project.mjs: yaw · pitch · roll)
// for a frame whose local x, y, z go along X, Y, Z.
export function anglesOf(X, Y, Z) {
  const level = Math.hypot(Z.x, Z.z);
  const pitch = Math.atan2(-Z.y, level);
  // When the face points straight up or down the shoulders still tell us
  // which way the body lies. The forward axis alone has lost its heading.
  if (level < 1e-7) return { yaw: Math.atan2(-X.z, X.x), pitch, roll: 0 };
  return { yaw: Math.atan2(Z.x, Z.z), pitch, roll: Math.atan2(X.y, Y.y) };
}
// A frame from an up direction and a near-sideways one.
function frame(up, side) {
  const Y = unit(up), X = unit(sub(side, add(v(), Y, dot(side, Y))), v(1, 0, 0)), Z = cross(X, Y);
  return { X, Y, Z };
}

// The joints of a standing body (yaw in degrees, as players carry it).
export function pose({ x, base, z, yaw = 0, pitch = 0 }) {
  const y = (yaw * Math.PI) / 180;
  const L = v(Math.cos(y), 0, -Math.sin(y)); // direction(yaw + 90): the body's left
  const F = v(Math.sin(y), 0, Math.cos(y));
  const at = (side, up, ahead = 0) => v(x + L.x * side + F.x * ahead, base + up, z + L.z * side + F.z * ahead);
  const reach = -0.55 - (pitch * Math.PI) / 180; // the arms held as the view holds them
  const hand = (side) => v(x + L.x * side - F.x * Math.sin(reach) * LIMB, base + SHOULDER - Math.cos(reach) * LIMB, z + L.z * side - F.z * Math.sin(reach) * LIMB);
  return {
    pelvis: at(0, PELVIS), neck: at(0, NECK), crown: at(0, CROWN),
    shoulderL: at(0.3, SHOULDER), shoulderR: at(-0.3, SHOULDER), handL: hand(0.3), handR: hand(-0.3),
    hipL: at(0.15, HIP), hipR: at(-0.15, HIP), footL: at(0.15, HIP - LIMB), footR: at(-0.15, HIP - LIMB),
  };
}

export class Gore {
  // (`sticky`: its pieces cling and string, gore-goo.mjs. A print is made of the gore as it was.)
  constructor({ random = Math.random, sticky = false } = {}) {
    this.sticky = sticky ? new Sticky(this) : null;
    this.random = random;
    this.dolls = [];
    this.gibs = [];
    this.spurts = [];
    this.drops = [];
    this.splats = [];
    this.fountains = [];
    this.time = 0;
    this.events = [];
    this.rain = [];
  }

  clear() {
    this.dolls = []; this.gibs = []; this.spurts = []; this.drops = []; this.splats = []; this.fountains = []; this.events = []; this.rain = []; this.sticky?.clear();
  }

  // 🔊 What was heard since last asked (the simulation has no sound of its own: whoever owns it and the sound plays these, client.mjs):
  // { kind, at, speed, size, bounce }. `kind`: burst (a body or a head comes apart), land (a piece meets a surface; `bounce` counts its earlier ones),
  // spurt (blood sprays), patter (a drop lands). No more than MAX_EVENTS wait at once; a burst is always kept.
  hear(kind, at, speed = 0, size = 1, bounce = 0) {
    if (this.events.length >= MAX_EVENTS) {
      if (kind !== 'burst') return;
      this.events.shift();
    }
    this.events.push({ kind, at: { x: at.x, y: at.y, z: at.z }, speed, size, bounce });
  }
  // 🔊 Every drop that has landed since last asked, and how much is in the air and where: sfx.mjs mixes them all, however many.
  takeRain() {
    const landed = this.rain, flying = this.drops.length, middle = v();
    this.rain = [];
    for (const d of this.drops) { middle.x += d.at.x / flying; middle.y += d.at.y / flying; middle.z += d.at.z / flying; }
    return { landed, flying, middle };
  }
  takeEvents() {
    const out = this.events;
    this.events = [];
    return out;
  }

  // A body ended: `body` { x, base, z, yaw, pitch, vx, vy, vz }, `e` the match's gib event.
  gib(e, body, seat = e.seat) {
    const joints = pose(body);
    if (this.sticky) return this.bodyGib(e, body, joints, seat);
    const dir = unit(v(e.dir?.x || 0, e.dir?.y || 0, e.dir?.z || 0), v(0, 0, 1));
    const carry = v(body.vx || 0, body.vy || 0, body.vz || 0);
    const hit = e.hit ? v(e.hit.x, e.hit.y, e.hit.z) : joints.pelvis;
    this.bloodBurst(hit, dir, e.kind === 'blast' ? 70 : 26);
    this.hear('burst', hit, len(carry), e.kind === 'blast' ? 1.5 : 0.8);
    const deathTick = e.zombie ? undefined : e.tick;
    if (e.kind === 'blast') return this.explode(joints, hit, dir, carry, seat, deathTick);
    const zone = ZONES[e.zone];
    const doll = this.ragdoll(joints, carry, seat);
    doll.deathTick = deathTick;
    // The round's push, strongest at the point it struck.
    for (const name of JOINTS) {
      const p = doll.points[name], near = Math.max(0.15, 1 - len(sub(p.at, hit)) / 1.2);
      p.was = sub(p.was, v(dir.x * 0.09 * near, -0.03 * near, dir.z * 0.09 * near));
    }
    if (zone) {
      // The part comes away along the round and spins; the stump spurts.
      for (const j of zone.leaves) doll.gone.add(j);
      const from = joints[zone.stump], to = joints[zone.leaves[0]];
      const fling = add(add(carry, dir, 7 + this.random() * 4), v(0, 3 + this.random() * 3, 0));
      const side = sub(joints.shoulderL, joints.shoulderR);
      if (zone.part === 'head') {
        const f = frame(sub(to, from), side);
        this.piece('head', seat, add(from, f.Y, HEAD_UP), f, fling, 'head');
      } else {
        const f = frame(sub(from, to), side);
        this.piece('limb', seat, add(from, f.Y, -LIMB / 2), f, fling, 'limb');
        if (zone.hand) this.piece('hand', seat, to, f, add(fling, v(0, 1, 0)), 'hand');
      }
      this.spurts.push({ doll, joint: zone.stump, away: zone.leaves[0], born: this.time, next: 0 });
    }
    return doll;
  }

  // The whole skeleton (gore-body.mjs) struck, torn at a joint, or burst at all of them.
  bodyGib(e, body, joints, seat) {
    const dir = unit(v(e.dir?.x || 0, e.dir?.y || 0, e.dir?.z || 0), v(0, 0, 1)), rnd = (lo, hi) => lo + this.random() * (hi - lo);
    const carry = v(body.vx || 0, body.vy || 0, body.vz || 0), hit = e.hit ? v(e.hit.x, e.hit.y, e.hit.z) : joints.pelvis, blast = e.kind === 'blast';
    if (!blast) this.bloodBurst(hit, dir, 26);
    this.hear('burst', hit, len(carry), blast ? 1.5 : 0.8);
    const d = this.jointed(skeleton(joints, body.base, body.yaw), carry, seat, e.zombie ? undefined : e.tick);
    d.zombie = !!e.zombie;
    d.struck = Object.values(d.points).sort((a, b) => len(sub(a.at, hit)) - len(sub(b.at, hit))).slice(0, 2);
    const trunk = ['pelvis', 'neck', 'shoulderL', 'shoulderR', 'hipL', 'hipR'], spin = k => v(rnd(-k, k), rnd(-k, k), rnd(-k, k));
    if (!blast) {
      // The push of the round, hardest where it struck, so the body turns round the blow.
      for (const [name, p] of Object.entries(d.points)) {
        const k = 6.5 * Math.max(0, 1 - len(sub(p.at, hit)) / 1.1);
        push(d, [name], v(dir.x * k, dir.y * k * .4 + .3, dir.z * k));
      }
      // No two go down alike: a knee gives first, and the trunk twists off it.
      whirl(d, trunk, v(rnd(-1.2, 1.2), rnd(-2.5, 2.5), rnd(-1.2, 1.2)));
      push(d, [this.random() < .5 ? 'kneeL' : 'kneeR'], v(dir.x * 1.5, rnd(0, 1), dir.z * 1.5));
      const limb = LIMBS[e.zone];
      if (limb) {
        tear(d, e.zone);
        push(d, limb.points, add(v(dir.x * rnd(4, 7), 0, dir.z * rnd(4, 7)), v(0, rnd(2, 4.5), 0)));
        whirl(d, limb.points, spin(11));
        for (let k = 0; k < 3; k++) this.sticky.string(d.points[limb.on], d.points[limb.root], { r: .075 - k * .014, snap: 2.6 - k * .5, life: 2 - k * .4, doll: d });
      }
      return d;
    }
    // A fall drives everything out along the ground, the legs the farthest; a blast throws it from where it went off.
    const fast = Math.min(60, e.impactSpeed || 20), turn = rnd(0, Math.PI * 2);
    Object.entries(LIMBS).forEach(([name, limb], k) => {
      const mid = d.points[limb.points[1]].at, a = turn + k * 2.4 + rnd(-.4, .4);
      const out = e.fell ? v(Math.cos(a), 0, Math.sin(a)) : unit(add(sub(mid, hit), dir, .6));
      const far = e.fell ? rnd(4, 7) + fast * (name.startsWith('leg') ? .2 : .13) : rnd(6, 12);
      tear(d, name);
      push(d, limb.points, add(v(out.x * far, out.y * far * .6, out.z * far), v(0, e.fell ? rnd(1, 3.5) : rnd(2.5, 5.5), 0)));
      whirl(d, limb.points, spin(14));
      this.sticky.string(d.points[limb.on], d.points[limb.root], { r: .085, snap: 4.2, life: 2.2, doll: d });
    });
    push(d, trunk, e.fell ? v(rnd(-1.5, 1.5), -Math.min(16, fast * .45), rnd(-1.5, 1.5)) : // (driven flat, not tossed up)
      add(v(0, rnd(1.5, 3), 0), unit(add(sub(joints.pelvis, hit), dir, .6)), rnd(2.5, 4.5)));
    whirl(d, trunk, spin(e.fell ? 5 : 8));
    for (let k = 0; k < (e.fell ? 18 : 12); k++) {
      const a = turn + k * 2.4, far = rnd(4, 9) + fast * .12, vel = e.fell ? v(Math.cos(a) * far, rnd(1.5, 6), Math.sin(a) * far) : add(add(carry, dir, rnd(1, 5)), v(rnd(-4, 4), rnd(2, 7), rnd(-4, 4)));
      const g = this.piece('meat', seat, add(joints.pelvis, v(rnd(-.2, .2), rnd(0, .6), rnd(-.2, .2))), frame(v(rnd(-1, 1), 1, rnd(-1, 1)), v(1, 0, 0)), vel, 'meat');
      if (k % 3 === 1) this.sticky.string(d.points.pelvis, g, { r: .055, snap: 3.4, life: 2, doll: d });
    }
    // What the blow wrings out of it leaves from the flesh itself, all along every part, and goes on the way that part goes.
    const parts = [...Object.values(LIMBS).map(l => l.points), trunk];
    for (let k = 0; k < 110; k++) {
      const names = parts[k % parts.length], n = this.random() * (names.length - 1), i = Math.floor(n);
      const p = d.points[names[i]], q = d.points[names[Math.min(i + 1, names.length - 1)]];
      const at = add(p.at, sub(q.at, p.at), n - i), own = add(v(), sub(p.at, p.was), 1 / STEP), out = unit(v(at.x - joints.pelvis.x + rnd(-.3, .3), 0, at.z - joints.pelvis.z + rnd(-.3, .3)));
      const lash = rnd(.3, 1.35), wide = e.fell ? rnd(1, 5) + fast * .1 * this.random() : rnd(0, 4);
      this.drop(at, v(own.x * lash + out.x * wide, Math.max(0, own.y) * lash + rnd(.3, e.fell ? 3.2 : 4), own.z * lash + out.z * wide), 1.15);
    }
    this.hear('spurt', joints.pelvis, 8, 1);
    // A few are blown clear of it, and burst in the air.
    for (let k = 0; k < 11; k++) {
      const a = turn + k * 1.9, far = rnd(1, 3.8);
      this.sticky.bubble(add(joints.pelvis, v(rnd(-.3, .3), rnd(-.2, .7), rnd(-.3, .3))), { vel: v(Math.cos(a) * far, rnd(2, 4.2), Math.sin(a) * far), size: rnd(.18, .42), seconds: rnd(.8, 2) });
    }
    return d;
  }
  jointed(joints, carry, seat, deathTick) {
    const d = new Body(joints, carry, seat, this.time);
    d.deathTick = deathTick;
    this.dolls.push(d);
    while (this.dolls.length > 8) this.dolls.shift();
    return d;
  }
  // Every torn face runs: hard while the part flies, in beats after, less and less, thrown out of the wound and left behind by the part.
  bleed(d, dt) {
    const age = this.time - d.born;
    if (age > SPURT_SECONDS) return;
    const left = 1 - age / SPURT_SECONDS;
    for (const { at, from, vel } of wounds(d)) {
      const flying = Math.min(1, len(vel) / 6), beat = (age * 1.7) % 1 < .4 ? 1 : .15;
      const rate = (26 * flying + 34 * beat * left) * left; // drops a second
      if (this.random() > rate * dt) continue;
      const out = unit(sub(at, from));
      for (let k = 0; k < 2; k++) this.drop(at, add(add(v(vel.x * .55, vel.y * .55, vel.z * .55), out, (1.2 + this.random() * 3.2) * left), v((this.random() - .5) * .9, this.random() * 1.2, (this.random() - .5) * .9)), .95);
    }
    const beatNo = Math.floor(age * 1.7);
    if (d.gone.length && beatNo !== d.heard && left > .15) { d.heard = beatNo; this.hear('spurt', d.points.pelvis.at, 4 * left, left); }
  }
  floor(x, z) { return bowlHeight(x, z, this.slab.round); }

  // Rotate every joint about the horizontal axis of the fall, then set the
  // lowest joint on the actual contact surface. Spectators receive the same pose.
  land(e) {
    if (this.dolls.some(d => d.seat === e.seat && d.deathTick === e.tick)) return;
    const plain = pose({x:0, base:0, z:0, yaw:e.yaw}), joints = this.sticky ? skeleton(plain, 0, e.yaw) : plain;
    const up = Math.max(-.995, Math.min(1,e.up)), tilt = Math.sqrt(1-up*up);
    const x = Math.sin(e.heading), z = Math.cos(e.heading);
    let bottom = Infinity;
    for (const p of Object.values(joints)) {
      const along = p.x*x + p.z*z, change = along*(up-1) + p.y*tilt;
      p.x += e.at.x + x*change;
      p.z += e.at.z + z*change;
      p.y = p.y*up - along*tilt;
      bottom = Math.min(bottom,p.y);
    }
    for (const p of Object.values(joints)) p.y += e.at.y + .055 - bottom;
    const doll = this.sticky ? this.jointed(joints,v((e.vx || 0)*.5,-1,(e.vz || 0)*.5),e.seat) : this.ragdoll(joints,v((e.vx || 0)*.16,-.18,(e.vz || 0)*.16),e.seat);
    doll.deathTick = e.tick;
    doll.support = e.support;
    if (this.sticky) { doll.struck = [doll.points.pelvis, doll.points.neck]; this.bloodBurst(doll.points.neck.at, v(0, .4, 0), 14); }
    this.hear('land',e.at,e.mph/2.23694,1.6);
    return doll;
  }

  ragdoll(joints, carry, seat) {
    const points = {};
    for (const name of JOINTS) {
      const at = { ...joints[name] };
      points[name] = { at, was: sub(at, v(carry.x / 60, carry.y / 60, carry.z / 60)) };
    }
    const rest = BONES.map(([a, b]) => [a, b, len(sub(joints[a], joints[b]))]);
    const doll = { seat, points, rest, gone: new Set(), born: this.time };
    this.dolls.push(doll);
    while (this.dolls.length > 8) this.dolls.shift();
    return doll;
  }

  // 🎆 A firework of gore: `count` pieces and `blood` drops thrown out from one point, evenly round it (a sphere's worth of directions, turned at random),
  // each then falling in its own arc, trailing blood, bouncing on what it meets and staining it. `dir` the way the round went and `off` where it struck
  // from the middle: the burst leans on along the one and away from the other. `parts` the pieces' names (the view's gib-<name> models), `seat` whose colours.
  // (`dry`: a machine's pieces, 2026-11-30: they tumble and bounce as any, but trail nothing and stain nothing where they land.)
  firework(at, { dir = v(), off = v(), count = 12, blood = 32, speed = 8, parts = ['meat'], seat, sound = 1, dry = false } = {}) {
    const lean = add(v(dir.x * 3, dir.y * 3, dir.z * 3), off, -2.5);
    const round = (n, k, turn) => {
      const y = 1 - (2 * (k + 0.5)) / n, r = Math.sqrt(Math.max(0, 1 - y * y)), a = k * 2.399963 + turn;
      return v(Math.cos(a) * r, y, Math.sin(a) * r);
    };
    const turn = this.random() * Math.PI * 2;
    for (let k = 0; k < count; k++) {
      const out = round(count, k, turn), part = parts[k % parts.length];
      const g = this.piece(part, seat, add(at, out, 0.15), frame(v(this.random() - 0.5, 1, this.random() - 0.5), v(1, 0, 0)), add(lean, out, speed * (0.75 + this.random() * 0.5)), part === 'meat' ? 'meat' : 'bit');
      g.scale = 1 + this.random() * 0.9;
      g.trailFor = dry ? -1 : 0.8; g.trailEvery = 0.08; g.life = 5; // (a short stream behind each, so a dozen do not fill the air)
      if (dry) g.kind = 'dry';
    }
    const spin = this.random() * Math.PI * 2;
    for (let k = 0; k < blood; k++) this.drop(at, add(lean, round(blood, k, spin), speed * (0.35 + this.random() * 0.6)));
    if (sound) {
      this.hear('burst', at, speed, sound);
      this.hear('spurt', at, speed, Math.min(1, blood / 40));
    }
  }

  // ⛲ Jets of blood out of one point (2026-12-03, @jeffrey: a fall death "more spurty / explosive"): `jets` streams, each its own way up and out,
  // pulsing fast and weakening over `seconds`, as a stump's spurt does but with no body to hang from. `drops` a jet each emission.
  fountain(at, { jets = 5, seconds = 1.4, speed = 11, drops = 2, size = 1, spread = 0.55 } = {}) {
    const turn = this.random() * Math.PI * 2;
    for (let k = 0; k < jets; k++) {
      const a = turn + (k / jets) * Math.PI * 2 + (this.random() - 0.5) * 0.8, out = spread * (0.6 + this.random() * 0.8);
      this.fountains.push({ at: { ...at }, dir: unit(v(Math.cos(a) * out, 1, Math.sin(a) * out)), born: this.time, next: 0, seconds, speed: speed * (0.8 + this.random() * 0.4), drops, size, phase: this.random() });
    }
    this.hear('spurt', at, speed, 1);
  }

  // A blast: every part its own piece, and meat besides.
  explode(joints, hit, dir, carry, seat, deathTick) {
    while (this.sticky && this.gibs.length > 31) this.gibs.shift(); // (room for this one's seventeen, so that `from` holds)
    const from = this.gibs.length;
    const out = (at, k = 1) => add(add(carry, unit(add(sub(at, hit), dir, 0.6)), (6 + this.random() * 7) * k), v(0, 4 + this.random() * 5, 0));
    const torsoUp = sub(joints.neck, joints.pelvis), side = sub(joints.shoulderL, joints.shoulderR), body = frame(torsoUp, side);
    this.piece('torso', seat, add(joints.pelvis, body.Y, TORSO_UP), body, out(joints.pelvis, 0.6), 'torso').deathTick = deathTick;
    this.piece('head', seat, add(joints.neck, body.Y, HEAD_UP), body, out(joints.crown, 1.2), 'head');
    for (const [a, b] of [['shoulderL', 'handL'], ['shoulderR', 'handR'], ['hipL', 'footL'], ['hipR', 'footR']]) {
      const f = frame(sub(joints[a], joints[b]), side);
      this.piece('limb', seat, add(joints[a], f.Y, -LIMB / 2), f, out(joints[b]), 'limb');
    }
    for (const h of ['handL', 'handR']) this.piece('hand', seat, joints[h], frame(torsoUp, side), out(joints[h], 1.3), 'hand');
    for (let k = 0; k < 9; k++) this.piece('meat', seat, add(joints.pelvis, v((this.random() - 0.5) * 0.4, this.random() * 0.6, (this.random() - 0.5) * 0.4)), frame(v(this.random() - 0.5, 1, this.random() - 0.5), v(1, 0, 0)), out(joints.neck, 1.4), 'meat');
    this.sticky?.tie(this.gibs.slice(from));
    return null;
  }

  // A flying piece, placed by its middle (the view's gib- models are centred, so it spins about itself).
  piece(part, seat, at, f, velocity, kind) {
    const a = anglesOf(f.X, f.Y, f.Z);
    const g = { part: `gib-${part}`, seat, at: { ...at }, vel: { ...velocity }, ...a,
      spin: v((this.random() - 0.5) * 16, (this.random() - 0.5) * 16, (this.random() - 0.5) * 16),
      born: this.time, trail: 0, resting: false, kind, bounces: 0, scale: kind === 'meat' ? 0.6 + this.random() * 0.8 : 1 };
    this.gibs.push(g);
    while (this.gibs.length > 48) this.gibs.shift();
    return g;
  }

  creatureHit({ at, dir, material, hp, max }) {
    // Flakes leave from the struck face, towards the incoming round.
    const outward = v(-(dir?.x || 0), -(dir?.y || 0), -(dir?.z || 0));
    const parts = material === 'glass' ? ['glass'] : material === 'brass' || material === 'core' ? ['brass'] :
      material === 'iron' ? ['plate'] : ['meat'];
    this.firework(at, {dir:outward, count:hp <= max / 3 ? 3 : 2, blood:0, speed:3.8, parts, dry:true, sound:0});
    if (material === 'core' || material === 'flesh') this.bloodBurst(at, outward, 6);
  }

  bloodBurst(at, dir, count) {
    for (let k = 0; k < count; k++)
      this.drop(at, add(v((this.random() - 0.5) * 5, this.random() * 4, (this.random() - 0.5) * 5), dir, 2 + this.random() * 4));
    if (count > 0) this.hear('spurt', at, 5, Math.min(1, count / 50));
  }

  drop(at, velocity, size = 1) {
    if (this.drops.length >= (this.sticky ? 380 : MAX_DROPS)) this.drops.shift();
    this.drops.push({ at: { ...at }, vel: { ...velocity }, size: (0.5 + this.random() * 0.8) * size, born: this.time });
  }

  splat(at, normal, size = 1) {
    if (this.splats.length >= MAX_SPLATS) this.splats.shift();
    this.splats.push({ at: add(at, normal, 0.012), normal: { ...normal }, size: (0.5 + this.random() * 0.9) * size,
      turn: this.random() * Math.PI * 2, shape: Math.floor(this.random() * 3), born: this.time });
  }

  // Move everything on `dt` seconds. `solids` and `half` as world.mjs surfaceHit takes them.
  // (`slab`: the room is a roof, world.mjs slabOf: nothing stands at its edge and there is no floor past it. Blood went on to the air there as on to a wall, and nothing fell off, until 2026-11-28.)
  // (`bodies`: who is standing there for a sticky piece to land on, { seat, x, base, z, yaw, self }.)
  step(dt, solids = [], half, slab = null, bodies = []) {
    this.slab = slab;
    if (this.sticky) this.sticky.bodies = bodies;
    dt = Math.min(0.05, Math.max(0, dt));
    this.time += dt;
    const h = dt / SUB;
    for (let s = 0; s < SUB; s++) for (const d of this.dolls) if (!d.jointed) this.stepDoll(d, h, solids, half);
    for (const d of this.dolls) if (d.jointed) { stepBody(d, dt, this, solids, half); if (this.sticky) this.bleed(d, dt); }
    this.sticky?.step(dt);
    for (const g of this.gibs) this.stepGib(g, dt, solids, half);
    for (const sp of this.spurts) this.stepSpurt(sp);
    for (const f of this.fountains) this.stepFountain(f);
    for (const d of this.drops) this.stepDrop(d, dt, solids, half);
    this.drops = this.drops.filter((d) => !d.dead && this.time - d.born < 4);
    this.gibs = this.gibs.filter((g) => this.time - g.born < (g.life || GIB_SECONDS));
    this.dolls = this.dolls.filter((d) => this.time - d.born < CORPSE_SECONDS);
    this.spurts = this.spurts.filter((sp) => this.time - sp.born < SPURT_SECONDS && this.dolls.includes(sp.doll));
    this.splats = this.splats.filter((p) => this.time - p.born < SPLAT_SECONDS);
    this.fountains = this.fountains.filter((f) => this.time - f.born < f.seconds);
  }

  stepDoll(d, h, solids, half) {
    const ps = d.points;
    for (const name of JOINTS) {
      const p = ps[name], vel = sub(p.at, p.was);
      p.was = { ...p.at };
      p.at = add(add(p.at, vel, 0.995), v(0, -G * h * h, 0));
    }
    for (let k = 0; k < RELAX; k++) {
      for (const [a, b, rest] of d.rest) {
        if (d.gone.has(a) || d.gone.has(b)) continue;
        const pa = ps[a], pb = ps[b], gap = sub(pb.at, pa.at), l = len(gap) || 1e-6, fix = (l - rest) / l / 2;
        pa.at = add(pa.at, gap, fix);
        pb.at = add(pb.at, gap, -fix);
      }
      for (const [a, b, least] of STOPS) {
        if (d.gone.has(a) || d.gone.has(b)) continue;
        const pa = ps[a], pb = ps[b], gap = sub(pb.at, pa.at), l = len(gap) || 1e-6;
        if (l >= least) continue;
        const fix = (l - least) / l / 2;
        pa.at = add(pa.at, gap, fix);
        pb.at = add(pb.at, gap, -fix);
      }
      for (const name of JOINTS) this.collide(ps[name], solids, half, d.support);
    }
    // 🔊 The body meets the floor, once.
    if (!d.thud && ps.pelvis.at.y < 0.22 && ps.pelvis.at.y > 0) {
      d.thud = true;
      this.hear('land', ps.pelvis.at, len(sub(ps.pelvis.at, ps.pelvis.was)) / h, 1.8);
    }
  }

  // A point pushed out of the floor, the room's walls and what is built; the floor holds it back (friction).
  collide(p, solids, half, support) {
    let floor = .05;
    if (this.slab?.round && p.was.y > -.6) floor += bowlHeight(p.at.x,p.at.z,this.slab.round);
    if (support && p.at.x >= support[0] && p.at.x <= support[1] && p.at.z >= support[2] && p.at.z <= support[3] && p.was.y > support[4]-.12)
      floor = Math.max(floor,support[4]+.05);
    if (p.at.y < floor && (!this.slab || ((this.slab.round ? Math.hypot(p.at.x, p.at.z) <= this.slab.round : Math.abs(p.at.x) <= half && Math.abs(p.at.z) <= half) && p.at.y > -0.6))) {
      p.at.y = floor;
      p.was.x = p.at.x - (p.at.x - p.was.x) * 0.6;
      p.was.z = p.at.z - (p.at.z - p.was.z) * 0.6;
    }
    if (half && !this.slab) for (const k of ['x', 'z']) p.at[k] = Math.max(-half + 0.08, Math.min(half - 0.08, p.at[k]));
    const move = sub(p.at, p.was), l = len(move);
    if (l > 1e-4 && solids.length) {
      const hit = surfaceHit(p.was, unit(move), l, solids, 0, half, null, this.slab);
      if (hit && hit.normal.y <= 0.5) p.at = add(p.was, unit(move), Math.max(0, hit.t - 0.03));
    }
  }

  stepGib(g, dt, solids, half) {
    if (g.resting || this.sticky?.hold(g, dt, solids, half)) return;
    g.vel.y -= G * dt;
    const speed = len(g.vel), dist = speed * dt;
    const hit = dist > 1e-5 ? this.hit(g.at, unit(g.vel), dist, solids, half) : null;
    if (hit) {
      g.at = add(g.at, unit(g.vel), Math.max(0, hit.t - 0.02));
      if (this.sticky?.bonk(g, hit, speed)) return;
      const n = hit.normal, d = dot(g.vel, n);
      g.vel = add(g.vel, n, -2 * d);
      g.vel = v(g.vel.x * DAMPEN, g.vel.y * DAMPEN, g.vel.z * DAMPEN);
      g.spin = v((this.random() - 0.5) * 14, (this.random() - 0.5) * 14, (this.random() - 0.5) * 14);
      if (speed > 2.5 && g.kind !== 'drop' && g.kind !== 'dry') this.splat(add(g.at, n, -0.02), n, g.kind === 'bit' ? 0.5 : g.kind === 'meat' ? 0.7 : 1.1);
      if (speed > 0.8) this.hear('land', g.at, speed, (HEFT[g.kind] || 0.5) * (g.kind === 'meat' || g.kind === 'bit' ? g.scale : 1), g.bounces);
      g.bounces = (g.bounces || 0) + 1;
      if (len(g.vel) < 0.6 && n.y > 0.5) { g.resting = true; g.vel = v(); }
    } else g.at = add(g.at, g.vel, dt);
    if (half && !this.slab) for (const k of ['x', 'z']) if (Math.abs(g.at[k]) > half - 0.1) {
      const side = Math.sign(g.at[k]), n = v(); n[k] = -side;
      g.at[k] = side * (half - 0.1);
      if (this.sticky?.bonk(g, { normal: n }, speed)) return;
      g.vel[k] *= -DAMPEN;
    }
    g.yaw += g.spin.y * dt; g.pitch += g.spin.x * dt; g.roll += g.spin.z * dt;
    // The trail: drops shed as it flies, for its first 1.8 s.
    if (this.time - g.born < (g.trailFor || TRAIL_SECONDS) && (g.trail += dt) > (g.trailEvery || 0.035) * (this.sticky ? .6 : 1)) {
      g.trail = 0;
      this.drop(g.at, this.sticky ? add(v(g.vel.x * .6, g.vel.y * .6, g.vel.z * .6), v(this.random() - .5, this.random() - .3, this.random() - .5), 1.6) : add(g.vel, v((this.random() - 0.5) * 0.6, 0, (this.random() - 0.5) * 0.6), 0.2), this.sticky ? .9 : 0.6);
    }
  }

  // What a piece or a drop meets on its way: what world.mjs surfaceHit finds, and round a roof the street far below (🏙️ until 2026-12-03 a fall's gore went on down through it).
  hit(at, dir, dist, solids, half) {
    const hit = surfaceHit(at, dir, dist, solids, 0, half, null, this.slab);
    if (!this.slab || dir.y >= 0 || at.y < -TOWER_DROP) return hit;
    const t = (-TOWER_DROP - at.y) / dir.y;
    return t <= dist && (!hit || t < hit.t) ? { t, normal: v(0, 1, 0) } : hit;
  }

  stepFountain(f) {
    const age = this.time - f.born, strength = Math.max(0, 1 - age / f.seconds);
    // (Quick beats, about five a second: a jet that throbs, harder at first.)
    if (((age * 5 + f.phase) % 1) > 0.5 || this.time < f.next) return;
    f.next = this.time + 0.03;
    for (let k = 0; k < f.drops; k++)
      this.drop(f.at, add(v((this.random() - 0.5) * 1.2, (this.random() - 0.5) * 1.2, (this.random() - 0.5) * 1.2), f.dir, f.speed * (0.45 + 0.55 * strength) * (0.8 + this.random() * 0.4)), f.size);
  }

  stepSpurt(sp) {
    const age = this.time - sp.born;
    // A heartbeat (about 100 a minute) that weakens: each beat throws a jet of drops.
    const beat = (age * 1.7) % 1, strength = Math.max(0, 1 - age / SPURT_SECONDS);
    if (beat > 0.35 || this.time < sp.next) return;
    sp.next = this.time + 0.02;
    // 🔊 (each beat's jet is heard once, while there is strength in it)
    const beatNo = Math.floor(age * 1.7);
    if (beatNo !== sp.heard && strength > 0.15) { sp.heard = beatNo; this.hear('spurt', sp.doll.points[sp.joint].at, 4 * strength, strength); }
    const p = sp.doll.points[sp.joint], away = sp.doll.points[sp.away] || p;
    const out = unit(sub(p.at, sp.doll.points.pelvis.at), v(0, 1, 0)); // (out from the body's middle)
    const along = unit(add(out, unit(sub(away.at, p.at)), 0.3), out);
    for (let k = 0; k < 3; k++)
      this.drop(p.at, add(v((this.random() - 0.5) * 0.8, 1 + this.random(), (this.random() - 0.5) * 0.8), along, (3 + this.random() * 2.5) * strength), 0.8);
  }

  stepDrop(d, dt, solids, half) {
    d.vel.y -= 22 * dt;
    d.vel = v(d.vel.x * (1 - 0.6 * dt), d.vel.y, d.vel.z * (1 - 0.6 * dt)); // (air: BloodSpurt's mAirResistance)
    const speed = len(d.vel), dist = speed * dt;
    const hit = dist > 1e-5 ? this.hit(d.at, unit(d.vel), dist, solids, half) : null;
    if (hit) {
      d.dead = true;
      if (!this.sticky) this.hear('patter', d.at, speed, d.size);
      else if (this.rain.length < 400) this.rain.push({ x: d.at.x, y: d.at.y, z: d.at.z, speed, size: d.size });
      if (this.random() < (this.sticky ? 0.3 : 0.18)) this.splat(add(d.at, unit(d.vel), hit.t), hit.normal, 0.35 * d.size);
      return;
    }
    d.at = add(d.at, d.vel, dt);
  }

  // What to draw this frame.
  // A seat can leave several bodies in the same room. Follow the torso of
  // this death through a respawn, whether it fell whole or came apart.
  cameraTargets() {
    const targets = [];
    for (const d of this.dolls) if (Number.isFinite(d.deathTick)) {
      const hip = d.points.pelvis.at, neck = d.points.neck.at;
      targets.push({ seat: d.seat, tick: d.deathTick, x: (hip.x + neck.x) / 2,
        y: (hip.y + neck.y) / 2, z: (hip.z + neck.z) / 2 });
    }
    for (const g of this.gibs) if (Number.isFinite(g.deathTick))
      targets.push({ seat: g.seat, tick: g.deathTick, ...g.at });
    return targets;
  }

  // (`wet`: what gore-goo.mjs has drawn already; its `drops` and `splats` are the ones it left.)
  draws(wet = null) {
    const out = [];
    for (const d of this.dolls) this.drawDoll(d, out);
    for (const g of this.gibs) if (!wet || g.part !== 'gib-meat' || g.kind === 'dry') out.push({ part: g.part, seat: g.seat, x: g.at.x, y: g.at.y, z: g.at.z, yaw: g.yaw, pitch: g.pitch, roll: g.roll, scale: g.scale });
    for (const d of wet?.drops || this.drops) out.push({ part: 'drop', x: d.at.x, y: d.at.y, z: d.at.z, yaw: 0, pitch: 0, roll: 0, scale: d.size });
    if (!wet) for (const b of this.sticky?.bubbles || []) out.push({ part: 'bubble', x: b.at.x, y: b.at.y, z: b.at.z, yaw: b.turn, pitch: 0, roll: 0, scale: b.r });
    for (const p of this.splats) {
      if (wet && Math.abs(p.normal.y) < .5 && !wet.splats.includes(p)) continue; // (on a wall the slime is all of it)
      const age = this.time - p.born, fade = age > SPLAT_SECONDS - 6 ? Math.max(0.05, (SPLAT_SECONDS - age) / 6) : 1;
      const f = frame(p.normal, Math.abs(p.normal.y) > 0.9 ? v(Math.cos(p.turn), 0, Math.sin(p.turn)) : v(0, 1, 0));
      const a = anglesOf(f.X, f.Y, f.Z);
      out.push({ part: `splat${p.shape}`, x: p.at.x, y: p.at.y, z: p.at.z, ...a, scale: p.size * fade });
    }
    return out;
  }

  drawDoll(d, out) {
    if (d.jointed) return drawBody(d, out, anglesOf, frame, NECK, PELVIS);
    const P = (n) => d.points[n].at;
    const side = sub(P('shoulderL'), P('shoulderR'));
    const torso = frame(sub(P('neck'), P('pelvis')), side);
    const put = (part, origin, f) => out.push({ part, seat: d.seat, x: origin.x, y: origin.y, z: origin.z, ...anglesOf(f.X, f.Y, f.Z), scale: 1 });
    put('torso', add(P('pelvis'), torso.Y, -PELVIS), torso);
    if (!d.gone.has('crown')) {
      const head = frame(sub(P('crown'), P('neck')), side);
      put('head', add(P('neck'), head.Y, -NECK), head);
    }
    for (const [a, b] of [['shoulderL', 'handL'], ['shoulderR', 'handR'], ['hipL', 'footL'], ['hipR', 'footR']]) {
      if (d.gone.has(b)) continue;
      const f = frame(sub(P(a), P(b)), side);
      put('limb', P(a), f);
      if (b.startsWith('hand')) put('hand', P(b), f);
    }
  }
}

// 🔊 Of a frame's events, the few that are played (many pieces land in the same frame): the bursts first, then the pieces that landed, the spurts, the drops;
// within a kind the hardest and heaviest. No more than `most`.
const RANK = { slam: 0, burst: 0, pop: 1, balloon: 3, bonk: 1, land: 1, stick: 2, snap: 2, spurt: 2, patter: 3 };
export function pickGoreSounds(events, most = 6) {
  const weight = (e) => (e.speed || 0) * (e.size || 1) * 0.6 ** (e.bounce || 0);
  const left = { pop: 3, balloon: 1, spurt: 2, patter: 2, stick: 2, snap: 1 }; // (of these, two a frame at most: a rain of drops is a few ticks, not a hundred)
  return [...events].sort((a, b) => (RANK[a.kind] ?? 9) - (RANK[b.kind] ?? 9) || weight(b) - weight(a))
    .filter((e) => !(e.kind in left) || left[e.kind]-- > 0).slice(0, most);
}
