// 🔲 Hitboxes: the volumes the room's sums are done on, as boxes and rings
// for the debugging layer to draw (view.mjs, with the frame meter: ` or a
// pad's right stick, clicked).
//
// Nothing here is measured off a drawing. A body's box is world.mjs bodyBox
// (what a round, a rocket and a thrown thing are tested against); the room's
// walls, its fixed boxes and its built things are the lists move() is handed;
// and the numbers that were written out in match.mjs (how big a head is, how
// near one bites, how near a thing is picked up, how big someone looking on
// is to a round) live here, and match.mjs reads them from here, so the
// picture and the room cannot come apart.
import { JUNGLE, isCat, catBox } from './jungle.mjs';
import { CFG, HZ, SIDES, along, bodyBox, eyeTurn, rayBox, surfaceHit, wallsOf, cityBoxes } from './world.mjs';
import { objectBoxes } from './objects.mjs';
import { actorRay, bossCollider } from './boss-shape.mjs';
import { flowerTargets } from './freaky-flower.mjs';
import { ENEMIES } from './enemies.mjs';
import { rayBalloon } from './balloons.mjs';
import { headWarp } from './phones.mjs';

// 🤏 Run over a thing to take it up: the body's middle within `reach` of it on the ground, the thing lower than `under` and slower than `slow` (m/s).
export const PICKUP = { reach: 1.1, under: 1.2, slow: 6 };
// 🚁 Someone looking on, to a round: this far to each side of their eye, and this far over and under it.
export const WATCHER = { half: 0.4, tall: 0.25 };
// The player's head is 0.42 m across, centred 1.59 m above the feet
// (view.mjs fighter head). Enemy sizes come from their own records.
export const SKULL_RADIUS = 0.21;
export const biteY = p => p.y - (CFG.eyeHeight - 1.59);
export function bitePoint(p) {
  const head = {x:p.x, y:biteY(p), z:p.z};
  return eyeTurn(p)?.position(head) ?? head;
}
export const biteReach = h => (h.r || ENEMIES.head.r) + SKULL_RADIUS;
// 🎧 A body with loud headphones on (phones.mjs) is two boxes to a round: its trunk up to the neck, and its head, thrown about by the loudness (headWarp) and narrowed from the body's width to the skull's as it gets louder. Anyone else, and anyone lying down, is one box (world.mjs bodyBox). `tick` is the room's (fractional on a screen).
export const NECK = 0.25; // below the eye: where a round counts as a headshot (match.mjs)
export function bodyBoxes(p, tick = 0) {
  const box = bodyBox(p);
  if (!p?.phones || !(p.loud > 0) || p.proneT > 0) return [box];
  const w = headWarp(p.loud, tick, p.seat), neck = p.y - NECK, half = 0.4 - (0.4 - SKULL_RADIUS) * Math.min(1, p.loud / 100);
  return [{ ...box, yMax: neck }, { xMin: p.x + w.x - half, xMax: p.x + w.x + half, yMin: neck + w.y, yMax: box.yMax + w.y, zMin: p.z + w.z - half, zMax: p.z + w.z + half }];
}
// Test contacts in the body's rest frame so a sideways body doesn't
// leave a standing target behind. The movement hull stays vertical.
export const bodyLocal = (p, point) => eyeTurn(p)?.inverse().position(point) ?? point;
export function localRay(p, from, dir) {
  const inverse = eyeTurn(p)?.inverse();
  if (inverse) {
    from = inverse.position(from);
    const [x,y,z] = inverse.vector(dir.x,dir.y,dir.z);
    dir = {x,y,z};
  }
  return {from, dir};
}
export function bodyRay(origin, facing, p, limit, tick = 0, radius = 0) {
  const {from,dir} = localRay(p,origin,facing);
  let near = Infinity;
  for (const box of bodyBoxes(p, tick)) {
    if (radius) for (const k of ['x','y','z']) {
      box[k+'Min'] -= radius;
      box[k+'Max'] += radius;
    }
    near = Math.min(near, rayBox(from,dir,box,limit));
  }
  return near;
}

// Screen brackets enclose the rotated box. Shots use the exact faces above.
export function bodyBounds(p) {
  const box = bodyBox(p), turn = eyeTurn(p);
  if (!turn) return box;
  const bounds = {xMin:Infinity,yMin:Infinity,zMin:Infinity,xMax:-Infinity,yMax:-Infinity,zMax:-Infinity};
  for (const x of [box.xMin,box.xMax]) for (const y of [box.yMin,box.yMax]) for (const z of [box.zMin,box.zMax]) {
    const at = turn.position({x,y,z});
    for (const k of ['x','y','z']) {
      bounds[k+'Min'] = Math.min(bounds[k+'Min'],at[k]);
      bounds[k+'Max'] = Math.max(bounds[k+'Max'],at[k]);
    }
  }
  return bounds;
}
// Allow the warning to arrive, then a dodge to come back. Limit the network
// allowance even when a snapshot or a heartbeat is held for several seconds.
export const biteWindupMs = (rtt = 90, jitter = 0) =>
  180 + Math.min(170, Math.max(0, rtt) + 2 * Math.max(0, jitter));

// A box `r` to every side of a point: what a head is to a round (match.mjs stepHeads, aimFrom).
export const cube = (p, r) => ({ xMin: p.x - r, xMax: p.x + r, yMin: p.y - r, yMax: p.y + r, zMin: p.z - r, zMax: p.z + r });
export const watcherBox = (w) => ({ xMin: w.x - WATCHER.half, xMax: w.x + WATCHER.half, yMin: w.y - WATCHER.tall, yMax: w.y + WATCHER.tall, zMin: w.z - WATCHER.half, zMax: w.z + WATCHER.half });
// How big a head is, from what a snapshot says of it (its kind and stage; a plain red head says neither): the record's own size, a boss's by its stage (enemies.mjs). The room keeps the same number on the head itself (`r`).
// The authoritative round leaves the muzzle parallel to the sightline unless
// the eye ray meets a head. Third-person projection uses the same convergence.
export function gunAim(origin, forward, muzzle, heads) {
  let near = Infinity;
  for (const head of heads) near = Math.min(near, actorRay(origin, forward, head.box ? head : {box:cube(head,head.r || headRadius(head.kind,head.stage))},80));
  if (!(near < 80)) return forward;
  const t = near + 0.05;
  const dx = origin.x + forward.x*t - muzzle.x, dy = origin.y + forward.y*t - muzzle.y, dz = origin.z + forward.z*t - muzzle.z;
  const len = Math.hypot(dx,dy,dz);
  return len > 0.2 ? { x: dx/len, y: dy/len, z: dz/len } : forward;
}
export const ROUND_SPEED = 32;
export function lockDirection(target, eye, facing, muzzle, speed = ROUND_SPEED, enemy = target?.head || /^(head|balloon|flower):/.test(target?.id)) {
  if (!target) return null;
  const ex = target.x - eye.x, ey = target.y - eye.y, ez = target.z - eye.z;
  const distance = Math.hypot(ex, ey, ez);
  const nearEnemy = enemy && distance <= 18 && (target.flowerPart != null || Math.abs(ey) <= 4);
  if (!nearEnemy && ex * facing.x + ey * facing.y + ez * facing.z < distance * 0.92) return null;
  if (!enemy || !Number.isFinite(speed)) return sightDirection(target, muzzle);
  // Solve where a straight round and a moving target meet, from the barrel.
  const vx = target.vx || 0, vy = target.vy || 0, vz = target.vz || 0;
  const dx = target.x - muzzle.x, dy = target.y - muzzle.y, dz = target.z - muzzle.z;
  const a = speed * speed - vx * vx - vy * vy - vz * vz;
  if (a <= 0 || !(vx || vy || vz)) return sightDirection(target, muzzle);
  const dot = dx * vx + dy * vy + dz * vz;
  const flight = Math.min(.65, (dot + Math.sqrt(dot * dot + a * (dx * dx + dy * dy + dz * dz))) / a);
  return sightDirection({ x: target.x + flight * vx, y: target.y + flight * vy, z: target.z + flight * vz }, muzzle);
}

export function sightDirection(target, muzzle) {
  if (!target) return null;
  const dx = target.x - muzzle.x, dy = target.y - muzzle.y, dz = target.z - muzzle.z;
  const length = Math.hypot(dx, dy, dz);
  return length > 0.1 ? { x: dx / length, y: dy / length, z: dz / length } : null;
}

// A little vertical help for a standing runner shooting down at a cat.
// Keep lateral aim in the runner's hands. A locked shot leads the pounce.
export function catAim(eye, facing, muzzle, cats) {
  let best, near = JUNGLE.shot;
  for (const cat of cats) {
    if (!isCat(cat?.kind)) continue;
    const x=cat.x-eye.x, y=cat.y-eye.y, z=cat.z-eye.z;
    const d=x*facing.x + y*facing.y + z*facing.z;
    if (d<=0 || d>=near || Math.abs(x*facing.z-z*facing.x) > .61+.056*d ||
        Math.abs(y-d*facing.y) > 1.1+.045*d) continue;
    best = cat;
    near = d;
  }
  return best && lockDirection(best,eye,facing,muzzle,ROUND_SPEED,true);
}

export function shotDirection(eye, facing, muzzle, heads, lock, speed = ROUND_SPEED) {
  const locked = lockDirection(lock, eye, facing, muzzle, speed);
  if (locked) return locked;
  if (isCat(heads[0]?.kind)) return catAim(eye, facing, muzzle, heads) || facing;
  return gunAim(eye, facing, muzzle, heads);
}

// First contact in the current room. An unobstructed ray has a vanishing
// point in the chase camera, independent of where the shoulder camera sits.
export function shotContact(origin, dir, { objects, time, half, open, slab, actors, players, seat, identify = false }) {
  let distance = surfaceHit(origin, dir, Infinity, objects, time, half, open, slab)?.t ?? Infinity;
  let actorId = null;
  const clip = box => {
    if (!box) return;
    const hit = rayBox(origin,dir,box,distance);
    if (hit < distance) { distance = hit; actorId = null; }
  };
  for (const actor of actors) {
    if (actor.id.startsWith('bot:')) continue;
    const hit = actor.lens ? rayBalloon(origin,dir,actor.lens,distance) : actorRay(origin,dir,actor,distance);
    if (hit < distance) { distance = hit; actorId = actor.id; }
  }
  for (const object of objects) if (object.target) clip(targetBox(object));
  players.forEach((player, i) => {
    if (!player?.alive || i === seat) return;
    const hit = bodyRay(origin,dir,player,distance,time * HZ);
    if (hit < distance) { distance = hit; actorId = null; }
  });
  if (!Number.isFinite(distance)) return null;
  const at = along(origin,dir,distance);
  return identify ? {...at,actorId} : at;
}

export function shotPixel(projector, contact, dir, width, height) {
  const point = contact || along(projector.eye, dir, 1);
  const p = projector.project(point.x, point.y, point.z, contact ? 0.1 : Number.EPSILON);
  if (!p) return null;
  // Reticle rectangles snap to the nearest pixel boundary, including odd grids.
  return { x: Math.round(p.x * width / 2 - (width % 2) / 2),
    y: Math.round(p.y * height / 2 - (height % 2) / 2) };
}

export const headRadius = (kind, stage = 0) => { if (kind === 'practice-drone') return .48; const rec = ENEMIES[kind || 'head'] || ENEMIES.head; return rec.stages?.[stage]?.r ?? rec.r ?? ENEMIES.head.r; };
// One box round all of a target's parts: what a round, a poke or a throw meets (match.mjs setObjects). null for a thing with no parts.
export function targetBox(o) {
  const boxes = objectBoxes([o], 0);
  if (!boxes.length) return null;
  const box = { xMin: Infinity, yMin: Infinity, zMin: Infinity, xMax: -Infinity, yMax: -Infinity, zMax: -Infinity };
  for (const b of boxes) for (const k of ['x', 'y', 'z']) {
    box[k + 'Min'] = Math.min(box[k + 'Min'], b[k + 'Min']);
    box[k + 'Max'] = Math.max(box[k + 'Max'], b[k + 'Max']);
  }
  return box;
}

// 🎨 One colour a kind (view.mjs draws each in its own).
export const KINDS = {
  body: 0x3fb950, // a body, to a round: bodyBox
  hull: 0xa5cf75, // the top of the column walls stop (the eye): feet to eye, playerRadius to each side
  head: 0xff5a5f, // an enemy, to a round
  bite: 0xff9f40, // how near a body's eye an enemy ends it
  wall: 0xa6b0bf, // the room's own walls
  solid: 0x8693a5, // a fixed box: solid from every side
  ledge: 0x69bfff, // a platform or a stair: stood on from above, never a wall
  ceiling: 0xc77dff, // stops a rising head
  slab: 0x79a1b9, // a platform's block: the only ground
  city: 0xb0483f, // round a roof, the city's buildings: solid to enemies only (match.mjs stepHeads), where no body goes
  planet: 0xbc956c, // a hung planet: a ball
  object: 0x3fe0d0, // a built thing's part
  target: 0xff4fd8, // a target: one box round its parts
  pickup: 0xffe066, // a ring round a thing lying loose: stand inside to take it
  watcher: 0x9a9a9a, // someone looking on
};

const pickupInk = {shoot:0xffce78, poke:0xffce78, throw:0xffa983, phones:0xc8a4ff, wings:0x94e8cf, chalk:0xa7ddff};

const boxed = (b) => Number.isFinite(b?.xMin) && Number.isFinite(b.xMax) && Number.isFinite(b.yMin) && Number.isFinite(b.yMax) && Number.isFinite(b.zMin) && Number.isFinite(b.zMax);
const as = (kind, b) => ({ kind, xMin: b.xMin, xMax: b.xMax, yMin: b.yMin, yMax: b.yMax, zMin: b.zMin, zMax: b.zMax });
const kindOf = (b) => (b.slab ? 'slab' : b.ceiling ? 'ceiling' : b.platform || b.stair ? 'ledge' : 'solid');

// 🧱 What stands still: the walls (not on a side that leads on, and none round a platform: move() and surfaceHit), the fixed boxes by what they are to a body, the planets, round a roof the city's buildings (which only enemies meet), every built thing's parts and each target's one box.
// A shape is a box ({ kind, xMin … zMax }), a ring flat on the ground ({ kind, ring, x, y, z }) or a ball ({ kind, ball, x, y, z }).
// The same list is given back for as long as what it was made from is the same (the lists themselves, not their like), so whoever draws it can keep what they drew. A lift is left out: it moves (moving(), below).
let kept = null;
export function still({ fixed = [], objects = [], time = 0, half, open = null } = {}) {
  const parts = objectBoxes(objects, time);
  if (kept && kept.fixed === fixed && kept.parts === parts && kept.objects === objects && kept.half === half && kept.open === open) return kept.shapes;
  const shapes = [], slab = fixed.find((b) => b.slab) || null;
  if (!slab) wallsOf(half).forEach((w, k) => { if (!open?.includes(SIDES[k])) shapes.push(as('wall', w)); });
  for (const b of fixed) {
    if (b.ball) shapes.push({ kind: 'planet', ball: b.r, x: b.x, y: b.y, z: b.z });
    else if (b.slab && b.round) for (const y of [b.yMin, b.yMax]) shapes.push({ kind: 'slab', ring: b.round, x: (b.xMin + b.xMax) / 2, y, z: (b.zMin + b.zMax) / 2 }); // ⭕ (a disc: its box is only the square it sits in)
    else if (boxed(b) && !b.lift) shapes.push(as(kindOf(b), b));
  }
  if (slab) for (const b of cityBoxes(half)) shapes.push(as('city', b));
  for (const b of parts) shapes.push(as('object', b));
  for (const o of objects) if (o.target && !o.item) { const box = targetBox(o); if (box) shapes.push(as('target', box)); }
  kept = { fixed, parts, objects, half, open, shapes };
  return shapes;
}

// 🏃 What moves, made again each time it is asked for: bodies, enemies, things lying loose, whoever looks on, a lift.
// `players`: bodies as a snapshot has them (the eye at x, y, z); `heads`: [id, x, y, z, yaw, kind, stage] as a snapshot has them; `items`: a snapshot's; `eyes`: { x, y, z } of those looking on.
// `from`: where it is all seen from. A body or an onlooker whose box that is inside of is left out: your own, which from inside is only lines across the picture.
export function moving({ players = [], heads = [], flower = null, items = [], eyes = [], fixed = [], from = null, time = 0 } = {}) {
  const shapes = [], inside = (b, at = from) => !!at && at.x > b.xMin && at.x < b.xMax && at.y > b.yMin && at.y < b.yMax && at.z > b.zMin && at.z < b.zMax;
  players.forEach((p) => {
    if (!p || p.alive === false || (from && inside(bodyBox(p), bodyLocal(p,from)))) return;
    const turn = eyeTurn(p);
    for (const box of bodyBoxes(p, time * HZ)) {
      const shape = as('body',box);
      if (turn) shape.turn = turn;
      shapes.push(shape);
    }
    shapes.push({ kind: 'hull', xMin: p.x - CFG.playerRadius, xMax: p.x + CFG.playerRadius, yMin: p.y, yMax: p.y, zMin: p.z - CFG.playerRadius, zMax: p.z + CFG.playerRadius });
  });
  if (flower) for (const {collider} of flowerTargets(flower, time))
    shapes.push({kind:'head', ...collider.box, mesh:collider.mesh});
  for (const [, x, y, z, yaw, kind, stage, age] of heads) {
    if (isCat(kind)) {
      shapes.push(as('head', catBox({x,y,z,yaw})), {kind:'bite', ball:JUNGLE.bite, x,y,z});
      continue;
    }
    const r = headRadius(kind, stage || 0), boss = ENEMIES[kind]?.tier === 'boss';
    const hull=boss && bossCollider({x,y,z,yaw,kind,stage},time,age);
    shapes.push(hull ? {kind:'head',...hull.box, mesh:hull.mesh} : as('head', cube({x,y,z},r)));
    shapes.push({ kind: 'bite', ball: biteReach({ r: kind ? r : 0, boss }), x, y, z }); // (a plain head carries no size of its own in the room, and bites at the least)
  }
  for (const it of items || []) if (!(it.holder >= 0) && it.y < PICKUP.under) shapes.push({ kind: 'pickup', ink:pickupInk[it.kind] ?? KINDS.pickup, ring: PICKUP.reach, x: it.x, y: it.y, z: it.z });
  for (const w of eyes) if (Number.isFinite(w?.x) && !inside(watcherBox(w))) shapes.push(as('watcher', watcherBox(w)));
  for (const b of fixed) if (b.lift && boxed(b)) shapes.push(as('ledge', b));
  return shapes;
}

// ✏️ Every line of a list of shapes: [x0, y0, z0, x1, y1, z1, colour], a box's twelve edges, a ring's `sides` chords, a ball's three rings. `far`: shapes further than this from `eye` are left out.
export function lines(shapes, { eye = null, far = Infinity, sides = 24 } = {}) {
  const out = [];
  const round = (c, r, ink, a, b) => {
    for (let k = 0; k < sides; k++) {
      const p = [c.x, c.y, c.z, c.x, c.y, c.z], t0 = (k / sides) * Math.PI * 2, t1 = ((k + 1) / sides) * Math.PI * 2;
      p[a] += Math.cos(t0) * r; p[b] += Math.sin(t0) * r; p[a + 3] += Math.cos(t1) * r; p[b + 3] += Math.sin(t1) * r;
      out.push([...p, ink]);
    }
  };
  for (const s of shapes) {
    const ink = s.ink ?? KINDS[s.kind] ?? 0xffffff;
    if (s.ring || s.ball) {
      const r = s.ring || s.ball;
      if (eye && Math.hypot(s.x - eye.x, s.y - eye.y, s.z - eye.z) - r > far) continue;
      round(s, r, ink, 0, 2);
      if (s.ball) { round(s, r, ink, 0, 1); round(s, r, ink, 1, 2); }
      continue;
    }
    const at = eye && s.turn ? s.turn.inverse().position(eye) : eye;
    if (at && Math.hypot(Math.max(s.xMin - at.x, 0, at.x - s.xMax), Math.max(s.yMin - at.y, 0, at.y - s.yMax), Math.max(s.zMin - at.z, 0, at.z - s.zMax)) > far) continue;
    if (s.mesh) {
      const v=s.mesh;
      for(let i=0;i<v.length;i+=9) for (let corner=0;corner<3;corner++) {
        const a=i+3*corner,b=i+3*((corner+1)%3);
        out.push([v[a],v[a+1],v[a+2],v[b],v[b+1],v[b+2],ink]);
      }
      continue;
    }
    const start = out.length;
    const X = [s.xMin, s.xMax], Y = [s.yMin, s.yMax], Z = [s.zMin, s.zMax];
    for (const i of [0, 1]) for (const j of [0, 1]) {
      out.push([X[0], Y[i], Z[j], X[1], Y[i], Z[j], ink]);
      if (Y[0] !== Y[1]) out.push([X[i], Y[0], Z[j], X[i], Y[1], Z[j], ink]); // (a flat one, the hull's top, has no uprights)
      out.push([X[i], Y[j], Z[0], X[i], Y[j], Z[1], ink]);
    }
    if (s.turn) for (let i = start; i < out.length; i++) {
      const [x,y,z,a,b,c] = out[i];
      out[i] = [...s.turn.point(x,y,z), ...s.turn.point(a,b,c), ink];
    }
  }
  return out;
}
