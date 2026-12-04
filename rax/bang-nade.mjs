// Shared world-space dimensions of the stage's bang pickup and its pressure ring.
import { HZ, onSlab, rayBox } from './world.mjs';
import { objectBoxes } from './objects.mjs';
import { DRONE } from './bop.mjs';

export const BANG_RADIUS = 5;

function reach(from, to, cover, ownId = null, skin = 0) {
  const dx = to.x - from.x, dy = to.y - from.y, dz = to.z - from.z;
  const distance = Math.hypot(dx, dy, dz), travel = Math.max(0, distance - skin);
  if (!Number.isFinite(distance) || travel >= BANG_RADIUS) return null;
  const dir = distance > .001 ? {x:dx/distance, y:dy/distance, z:dz/distance} : {x:0,y:1,z:0};
  for (const box of cover) {
    if (ownId && box.objectId === ownId) continue;
    const hit = rayBox(from, dir, box, travel);
    if (hit < travel - .025 && (!box.round || onSlab(box, from.x + dir.x * hit, from.z + dir.z * hit))) return null;
  }
  return {dir, gain:1 - travel/BANG_RADIUS};
}

// Only called by the match when the thrown item reaches its authoritative fuse tick.
export function burstBang(match, at, nade) {
  const owner = nade.owner, cover = [...match.walls, ...objectBoxes(match.objects, match.tick/HZ)];
  if (match.balloons) for (const b of [...match.balloons.balls]) {
    if (reach(at, b, cover, null, b.r)) match.popBalloon(b, owner);
  }
  for (const s of match.seats) {
    const p = s?.player;
    if (!p?.alive) continue;
    const wave = reach(at, {x:p.x,y:p.y-.75,z:p.z}, cover);
    if (!wave) continue;
    const damage = Math.ceil(64*wave.gain);
    if (p.wings > 0) match.tearWings(p,owner,at,wave.gain > .6 ? 2 : 1);
    match.hit(p,owner,damage,wave.dir,14*wave.gain,nade.id);
  }
  for (const t of match.targets) {
    const center = match.targetCentre(t), wave = reach(at,center,cover,t.id);
    if (wave) match.strike(t,owner,Math.ceil(64*wave.gain),center);
  }
  for (const creature of [...match.zombies]) {
    const point = creature.box ? match.targetCentre(creature) : creature;
    const wave = reach(at,point,cover);
    if (wave) match.hitCreature(creature,{...point,owner},wave.dir);
  }
  for (const d of match.drones) if (d.alive) {
    const point = {x:d.x,y:d.y+DRONE.tall/2,z:0};
    if (!reach(at,point,cover)) continue;
    d.alive = false;
    d.backAt = match.tick + DRONE.away;
    match.emit('bop',{drone:d.id,attacker:owner,combo:0,points:0,at:point});
  }
  for (const drone of [...match.watchers]) {
    if (!reach(at,drone,cover)) continue;
    match.emit('downed',{eye:drone.eye,attacker:owner,at:{x:drone.x,y:drone.y,z:drone.z}});
    match.watchers = match.watchers.filter(w => w !== drone);
  }
  for (const it of match.items.values()) {
    if (it === nade || it.holder >= 0 || it.wearer >= 0 || it.awayUntil || it.y < -2) continue;
    const point = {x:it.x,y:it.y+.15,z:it.z}, wave = reach(at,point,cover);
    if (!wave) continue;
    if (it.kind === 'shoot' && wave.gain > .62 && (it.house || it.spent)) {
      match.emit('dust',{at:point});
      match.breakGun(it,null,wave.dir);
    } else {
      const push = 12*wave.gain;
      it.vx += wave.dir.x*push;
      it.vy += Math.max(.4,wave.dir.y)*push;
      it.vz += wave.dir.z*push;
      it.spin += push;
    }
  }
}
