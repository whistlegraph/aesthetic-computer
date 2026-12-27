// 🦴 The body a death leaves, live (2026-12-26, @jeffrey: "understand how the body
// works … when objects remove from body, how body could fall better and land and
// move physically more appropriately for the gibbings"). One skeleton of sticks,
// as gore.mjs's older doll (Jakobsen's verlet), with what that one left out: knees
// and elbows at the lengths a living body has them, feet that reach the ground, a
// thickness at every joint, and one step of the clock whatever the screen's is.
//
// The head, each arm and each leg have their own end at the trunk, welded to it.
// To tear one off is to cut its weld: the same bones go on, tumble about their own
// middle, fold and lie down flat. A burst is every weld cut at once.
export const LEG = Object.freeze([.37, .37]), ARM = Object.freeze([.3, .28]);
export const STEP = 1 / 180;
const G = 18, RELAX = 8, HEAD = .26, EAR = .2;
const v = (x = 0, y = 0, z = 0) => ({ x, y, z });
const add = (a, b, k = 1) => v(a.x + b.x * k, a.y + b.y * k, a.z + b.z * k);
const sub = (a, b) => add(a, b, -1);
const dot = (a, b) => a.x * b.x + a.y * b.y + a.z * b.z;
const cross = (a, b) => v(a.y * b.z - a.z * b.y, a.z * b.x - a.x * b.z, a.x * b.y - a.y * b.x);
const len = a => Math.hypot(a.x, a.y, a.z);
const unit = (a, or = v(0, 1, 0)) => { const l = len(a); return l > 1e-6 ? v(a.x / l, a.y / l, a.z / l) : or; };

const TRUNK = ['pelvis', 'neck', 'shoulderL', 'shoulderR', 'hipL', 'hipR'];
// What can come away: its points, the weld that holds it, and the end that was torn.
export const LIMBS = Object.freeze({
  head: { points: ['chin', 'crown', 'ear'], root: 'chin', on: 'neck' },
  'arm-left': { points: ['armL', 'elbowL', 'handL'], root: 'armL', on: 'shoulderL' },
  'arm-right': { points: ['armR', 'elbowR', 'handR'], root: 'armR', on: 'shoulderR' },
  'leg-left': { points: ['legL', 'kneeL', 'footL'], root: 'legL', on: 'hipL' },
  'leg-right': { points: ['legR', 'kneeR', 'footR'], root: 'legR', on: 'hipR' },
});
// How thick a body is about each joint: this is what rests on the floor.
const THICK = { pelvis: .12, neck: .09, shoulderL: .08, shoulderR: .08, hipL: .09, hipR: .09, chin: .09, crown: .1, ear: .05,
  armL: .06, armR: .06, elbowL: .05, elbowR: .05, handL: .05, handR: .05, legL: .08, legR: .08, kneeL: .065, kneeR: .065, footL: .06, footR: .06 };
const HEAVY = { pelvis: 4, neck: 2.5, shoulderL: 2, shoulderR: 2, hipL: 2.5, hipR: 2.5, chin: 1, crown: 1, ear: .4 }; // (the others 1)
const mass = name => HEAVY[name] || 1;
const BONES = [
  ...TRUNK.flatMap((a, i) => TRUNK.slice(i + 1).map(b => [a, b])), // (a box that keeps its shape)
  ['chin', 'crown'], ['chin', 'ear'], ['crown', 'ear'],
  ...['L', 'R'].flatMap(s => [['arm' + s, 'elbow' + s], ['elbow' + s, 'hand' + s], ['leg' + s, 'knee' + s], ['knee' + s, 'foot' + s]]),
];
// No nearer than this: a neck lolls but does not fold flat, a knee and an elbow shut only so far. [a, b, metres, the limb it needs]
const STOPS = [['crown', 'pelvis', .92, 'head'], ['crown', 'shoulderL', .42, 'head'], ['crown', 'shoulderR', .42, 'head'], ['ear', 'neck', .24, 'head'],
  ...['L', 'R'].flatMap((s, i) => { const arm = i ? 'arm-right' : 'arm-left', leg = i ? 'leg-right' : 'leg-left';
    return [['arm' + s, 'hand' + s, .2], ['leg' + s, 'foot' + s, .26], ['knee' + s, 'neck', .42, leg], ['foot' + s, 'pelvis', .3, leg], ['hand' + s, 'pelvis', .2, arm], ['elbow' + s, 'pelvis', .24, arm]]; }),
  ['kneeL', 'kneeR', .13], ['footL', 'footR', .12]];

// Out of the standing joints (gore.mjs pose) come the whole ones.
export function skeleton(joints, base, yaw = 0) {
  const a = yaw * Math.PI / 180, F = v(Math.sin(a), 0, Math.cos(a)), out = {};
  for (const name of TRUNK) out[name] = { ...joints[name] };
  const upright = unit(sub(joints.neck, joints.pelvis));
  for (const s of ['L', 'R']) out['hip' + s] = add(out['hip' + s], upright, .06); // (as high as it walks: gait.mjs HIP_HIGH)
  out.chin = { ...joints.neck }; out.crown = { ...joints.crown };
  const side = unit(sub(joints.shoulderL, joints.shoulderR));
  out.ear = add(add(out.chin, unit(sub(out.crown, out.chin)), HEAD), side, EAR);
  for (const s of ['L', 'R']) {
    const S = joints['shoulder' + s], hand = joints['hand' + s], H = out['hip' + s];
    const down = unit(sub(hand, S), v(0, -1, 0));
    out['arm' + s] = { ...S };
    out['elbow' + s] = add(add(S, down, ARM[0] * .985), F, -.05);
    out['hand' + s] = add(S, down, (ARM[0] + ARM[1]) * .97);
    out['leg' + s] = { ...H };
    const foot = v(H.x, Math.min(base + .075, H.y - .3), H.z);
    out['knee' + s] = add(add(H, sub(foot, H), .5), F, Math.sqrt(Math.max(.0025, LEG[0] ** 2 - (len(sub(foot, H)) / 2) ** 2)));
    out['foot' + s] = foot;
  }
  return out;
}

export class Body {
  constructor(joints, carry = v(), seat, born = 0) {
    this.seat = seat; this.born = born; this.jointed = true; this.owed = 0;
    this.gone = []; // the limbs torn off it
    this.points = {};
    for (const [name, at] of Object.entries(joints)) this.points[name] = { at: { ...at }, was: add(at, carry, -STEP) };
    this.rest = BONES.map(([a, b]) => [a, b, len(sub(joints[a], joints[b]))]);
  }
}
// (Plain functions: a kept burst is cloned, gib-replay.mjs, and a clone has no methods.)
export const parted = (d, name) => d.gone.includes(name);
export function push(d, names, vel) { for (const name of names) d.points[name].was = add(d.points[name].was, vel, -STEP); }
// Turn a part about its own middle, `spin` radians a second.
export function whirl(d, names, spin) {
  let mid = v();
  for (const n of names) mid = add(mid, d.points[n].at, 1 / names.length);
  for (const n of names) d.points[n].was = add(d.points[n].was, cross(spin, sub(d.points[n].at, mid)), -STEP);
}
export function tear(d, name) { if (!parted(d, name)) d.gone.push(name); }

// `gore` for what is hit and heard (gore.mjs hit, hear, splat; `sticky` when it clings).
export function stepBody(d, dt, gore, solids, half) {
  if (d.asleep) return;
  d.owed = Math.min(d.owed + dt, .06);
  while (d.owed >= STEP - 1e-9) { d.owed -= STEP; tick(d, gore, solids, half); }
}
function tick(d, gore, solids, half) {
  const ps = d.points, names = Object.keys(ps), before = names.map(n => ps[n].at);
  for (const name of names) {
    const p = ps[name], vel = sub(p.at, p.was);
    p.was = { ...p.at };
    if (p.held && gore.time < p.held) { p.at.y -= STEP * .16; p.was = { ...p.at }; continue; } // (stuck to a wall, and slipping)
    delete p.held;
    p.at = add(add(p.at, vel, .9994), v(0, -G * STEP * STEP, 0));
  }
  const pull = (a, b, want, stiff = 1) => {
    const pa = ps[a], pb = ps[b], gap = sub(pb.at, pa.at), l = len(gap) || 1e-6, wa = pa.held ? 0 : 1 / mass(a), wb = pb.held ? 0 : 1 / mass(b);
    if (!(wa + wb)) return;
    const fix = (l - want) / l * stiff / (wa + wb);
    pa.at = add(pa.at, gap, fix * wa); pb.at = add(pb.at, gap, -fix * wb);
  };
  for (let k = 0; k < RELAX; k++) {
    for (const [a, b, rest] of d.rest) pull(a, b, rest);
    for (const [name, limb] of Object.entries(LIMBS)) if (!parted(d, name)) pull(limb.on, limb.root, 0);
    for (const [a, b, least, needs] of STOPS) {
      if (needs ? parted(d, needs) : a === 'kneeL' || a === 'footL' && b === 'footR' ? parted(d, 'leg-left') || parted(d, 'leg-right') : false) continue;
      if (len(sub(ps[b].at, ps[a].at)) < least) pull(a, b, least);
    }
    // A knee bends forward and an elbow back, as the trunk faces.
    if (k === 0) {
      const face = unit(cross(sub(ps.shoulderL.at, ps.shoulderR.at), sub(ps.neck.at, ps.pelvis.at)));
      for (const [s, arm, leg] of [['L', 'arm-left', 'leg-left'], ['R', 'arm-right', 'leg-right']])
        for (const [root, mid, end, way, limb] of [['leg' + s, 'knee' + s, 'foot' + s, 1, leg], ['arm' + s, 'elbow' + s, 'hand' + s, -1, arm]]) {
          if (parted(d, limb)) continue;
          const out = dot(sub(ps[mid].at, add(ps[root].at, sub(ps[end].at, ps[root].at), .5)), face) * way;
          if (out < .01) { const fix = Math.min(.02, .01 - out) * way; ps[mid].at = add(ps[mid].at, face, fix); ps[end].at = add(ps[end].at, face, -fix * .5); }
        }
    }
    for (const name of names) ground(d, name, gore, half, k === 0);
  }
  // Lying still for a while, it is left to lie.
  const moving = names.some((n, i) => len(sub(ps[n].at, before[i])) > .1 * STEP);
  d.still = moving ? 0 : (d.still || 0) + STEP;
  if (d.still > .4) d.asleep = true;
  if (solids.length || half && !gore.slab) for (const name of names) wall(d, name, gore, solids, half);
}

function floorAt(d, p, gore, half) {
  const slab = gore.slab;
  let floor = 0;
  if (slab) {
    const on = slab.round ? Math.hypot(p.at.x, p.at.z) <= slab.round : Math.abs(p.at.x) <= half && Math.abs(p.at.z) <= half;
    if (!on || p.was.y < -.6) return -Infinity;
    if (slab.round) floor = gore.floor(p.at.x, p.at.z);
  }
  const s = d.support;
  if (s && p.at.x >= s[0] && p.at.x <= s[1] && p.at.z >= s[2] && p.at.z <= s[3] && p.was.y > s[4] - .12) floor = Math.max(floor, s[4]);
  return floor;
}
function ground(d, name, gore, half, first) {
  const p = d.points[name], floor = floorAt(d, p, gore, half) + THICK[name];
  if (p.at.y >= floor) return;
  if (first) {
    const fast = (p.was.y - p.at.y) / STEP;
    if (fast > 3) thud(d, name, p, fast, v(0, 1, 0), gore);
    // Drag along the floor once a tick; ice has next to none. Flesh hardly bounces.
    const keep = gore.slab?.ice ? .992 : .9;
    p.was.x = p.at.x - (p.at.x - p.was.x) * keep; p.was.z = p.at.z - (p.at.z - p.was.z) * keep;
    p.was.y = floor - Math.min(.9, fast * .06) * STEP * (fast > 1.5 ? 1 : 0);
  } else p.was.y += floor - p.at.y; // (put back up, and not thrown up)
  p.at.y = floor;
}
function wall(d, name, gore, solids, half) {
  const p = d.points[name], move = sub(p.at, p.was), l = len(move);
  if (half && !gore.slab) for (const k of ['x', 'z']) if (Math.abs(p.at[k]) > half - THICK[name]) {
    const n = v(); n[k] = -Math.sign(p.at[k]);
    if (Math.abs(p.was[k]) <= half - THICK[name]) thud(d, name, p, l / STEP, n, gore);
    p.at[k] = Math.sign(p.at[k]) * (half - THICK[name]); p.was[k] = p.at[k];
  }
  if (l < 1e-4 || !solids.length) return;
  const way = unit(move), hit = gore.hit(p.was, way, l + .02, solids, half);
  if (!hit) return;
  thud(d, name, p, Math.abs(dot(move, hit.normal)) / STEP, hit.normal, gore);
  // Along what it met, and no farther into it.
  const into = dot(move, hit.normal), slide = add(move, hit.normal, -into);
  p.at = add(add(p.was, way, Math.max(0, hit.t - .02)), slide, hit.normal.y > .5 && gore.slab?.ice ? .9 : .6);
  p.was = add(p.at, slide, -(hit.normal.y > .5 && gore.slab?.ice ? .98 : .6));
}
// A joint meets something hard: heard, stained, and on a wall it may hold there.
function thud(d, name, p, speed, n, gore) {
  if (speed < 3 || gore.time - (p.struck ?? -9) < .18) return;
  p.struck = gore.time;
  const big = TRUNK.includes(name) || name === 'crown';
  if (speed > 4 && big && gore.time - (d.knock ?? -9) > .07) {
    d.knock = gore.time;
    gore.hear(gore.sticky ? 'bonk' : 'land', p.at, speed, name === 'pelvis' ? 1.8 : 1.1);
    if (speed > 6) gore.splat(add(p.at, n, -THICK[name]), n, Math.min(1.5, .5 + speed / 14));
  }
  if (gore.sticky && Math.abs(n.y) < .5 && speed > 5 && gore.random() < .6) { p.held = gore.time + .25 + gore.random() * 1.1; gore.hear('stick', p.at, 3, 1); }
}

// What the picture draws: part, place and the three turns, of whole and torn alike.
export function drawBody(d, out, anglesOf, frame, NECK, PELVIS) {
  const P = n => d.points[n].at, side = sub(P('shoulderL'), P('shoulderR'));
  const put = (part, at, turn, scale = 1) => out.push({ part, seat: d.seat, ...(d.zombie && { zombie: true }), x: at.x, y: at.y, z: at.z, ...turn, scale });
  const torso = frame(sub(P('neck'), P('pelvis')), side);
  put('torso', add(P('pelvis'), torso.Y, -PELVIS), anglesOf(torso.X, torso.Y, torso.Z));
  const up = unit(sub(P('crown'), P('chin'))), head = frame(up, sub(P('ear'), add(P('chin'), up, HEAD)));
  const at = add(P('chin'), head.Y, -NECK), turn = anglesOf(head.X, head.Y, head.Z);
  for (const part of ['head', 'hair', 'face']) put(part, at, turn);
  // (A bone's model runs along its own z.)
  const bone = (part, a, b) => { const w = sub(P(b), P(a)); put(part, P(a), { yaw: Math.atan2(w.x, w.z), pitch: -Math.atan2(w.y, Math.hypot(w.x, w.z)), roll: 0 }); };
  for (const s of ['L', 'R']) {
    bone('upperArm', 'arm' + s, 'elbow' + s); bone('forearm', 'elbow' + s, 'hand' + s);
    const f = frame(sub(P('elbow' + s), P('hand' + s)), side);
    put('hand', P('hand' + s), anglesOf(f.X, f.Y, f.Z));
    bone('thigh', 'leg' + s, 'knee' + s); bone('shin', 'knee' + s, 'foot' + s);
    // The sole goes on across the end of the shin, the toe the way the knee points.
    const shin = unit(sub(P('knee' + s), P('foot' + s))), toe = sub(P('knee' + s), add(P('leg' + s), sub(P('foot' + s), P('leg' + s)), .5));
    const shoe = frame(shin, cross(shin, unit(add(toe, torso.Z, .03), torso.Z)));
    put('shoe', add(P('foot' + s), shoe.Y, -.075), anglesOf(shoe.X, shoe.Y, shoe.Z));
  }
}
// Both faces of every tear: where it shows, the bone behind it, and how thick it is.
const speed = p => add(v(), sub(p.at, p.was), 1 / STEP);
export function* wounds(d) {
  for (const name of d.gone) {
    const limb = LIMBS[name], r = name === 'head' ? .075 : name.startsWith('leg') ? .085 : .062;
    yield { at: d.points[limb.on].at, from: d.points.pelvis.at, r, on: d.points[limb.on], vel: speed(d.points[limb.on]) };
    yield { at: d.points[limb.root].at, from: d.points[limb.points[1]].at, r: r * .92, on: d.points[limb.root], vel: speed(d.points[limb.root]) };
  }
}
