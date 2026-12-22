// Server only. Compute one view per playing seat and one shared spectator
// view, before choosing an encoder or a transport.
import { bodyBox, HZ } from './world.mjs';

function clear(match, from, to, cover) {
  const dx = to.x-from.x, dy = to.y-from.y, dz = to.z-from.z;
  const distance = Math.hypot(dx, dy, dz);
  if (!Number.isFinite(distance)) throw Error('Invalid court position');
  if (distance < .01) return true;
  const hit = match.firstSurface(from, {x:dx/distance, y:dy/distance, z:dz/distance}, distance, cover);
  if (!(hit >= 0)) throw Error('Invalid court geometry');
  return hit >= distance - .01;
}

function exposed(match, eye, p) {
  const {xMin,xMax,yMin,yMax,zMin,zMax} = bodyBox(p);
  // Cull the hundreds of distant bank segments once for all nine rays.
  // Keep the same slab and exact surface test as the shots themselves.
  const left = Math.min(xMin,eye.x), right = Math.max(xMax,eye.x);
  const bottom = Math.min(yMin,eye.y), top = Math.max(yMax,eye.y);
  const back = Math.min(zMin,eye.z), front = Math.max(zMax,eye.z);
  const near = b => !(b.xMax < left || b.xMin > right || b.yMax < bottom ||
    b.yMin > top || b.zMax < back || b.zMin > front);
  const cover = {walls:match.walls.filter(near), solids:match.roundSolids(eye)?.filter(near)};
  if (clear(match, eye, p, cover)) return true;
  for (const x of [xMin,xMax]) for (const z of [zMin,zMax])
    for (const y of [yMin+.05,yMax]) if (clear(match,eye,{x,y,z},cover)) return true;
  return false;
}

// A short lead for a player rounding a corner. Both extrapolations stop
// at cover. Time comes from the server's ping, never a client timestamp.
function ahead(match, p, seconds) {
  const speed = Math.hypot(p.vx,p.vz);
  if (!(speed > .01)) return p;
  const dt = Math.min(seconds, .75/speed);
  const next = {...p, x:p.x+p.vx*dt, z:p.z+p.vz*dt};
  return clear(match,p,next) ? next : p;
}

export function canSee(match, eye, p) {
  if (!eye?.alive) return false;
  if (exposed(match, eye, p)) return true;
  const link = match.seats[eye.seat]?.link;
  const seconds = Math.min(.1, 1/HZ + ((link?.rtt || 0)/2 + (link?.jitter || 0))/1000);
  const from = ahead(match, eye, seconds), target = ahead(match, p, seconds);
  return (from !== eye || target !== p) && exposed(match, from, target);
}

// Allowlist the waiting screen. New world fields must never turn into a
// spectator feed by default. On a visibility error keep local movement.
function waiting(s, seat, court) {
  const {type,tick,epoch,phase,until,stageScheme,bowlScheme,bowlTurn,bowlMode,decalEpoch,decalStartId} = s;
  const own = rows => rows.map((n,i) => i === seat ? n : 0);
  return {type,tick,epoch,phase,until,stageScheme,bowlScheme,bowlTurn,bowlMode,decalEpoch,decalStartId,court,
    players:s.players.map((p,i) => i === seat ? p : null), moves:own(s.moves), acks:own(s.acks),
    bops:own(s.bops), combos:own(s.combos), items:[], events:[], rockets:[], bullets:[], drones:[]};
}

export const spectatorsPaused = room => !!(room.match.competitive && (room.fairPlay?.live || room.match.bowlScheme));

// A snapshot repeats recent events for loss recovery. Coming out of
// cover must not reveal a previously withheld muzzle or impact. Keep
// only the redactions in the current event window, keyed by seat visit.
const redactions = new WeakMap();
function eventsFor(m, events, seat, eye, hidden) {
  const visit = m.seats[seat], previous = redactions.get(visit);
  if (!hidden.size && !previous) return events;
  const next = new Map(), visible = [];
  for (const e of events) {
    let safe = e;
    if (previous?.has(e.id)) safe = previous.get(e.id);
    else if (hidden.size) {
      if ([e.seat,e.attacker,e.target,e.by,e.owner].some(i => hidden.has(i))) {
        safe = e.type === 'launch' ? {id:e.id,tick:e.tick,type:e.type,seat:e.seat,rox:e.rox,launcher:e.launcher} : null;
      } else if (e.at && typeof e.at === 'object' && !clear(m,eye,e.at)) safe = null;
      else if (e.rocket) safe = {...e, rocket:{...e.rocket,hits:e.rocket.hits.filter(hit => !hidden.has(hit.seat))}};
    }
    if (safe !== e) next.set(e.id,safe);
    if (safe) visible.push(safe);
  }
  if (next.size) redactions.set(visit,next);
  else redactions.delete(visit);
  return visible;
}

function project(room, s, seat, court) {
  const m = room.match, eye = s.players[seat];
  if (!eye) return spectatorsPaused(room) ? waiting(s, -1, court) : {...s, court};
  // The knockout releases the duel. The loser must hear the impact and
  // see the same confirmed result as the winner and the waiting screens.
  if (s.duel?.result && !spectatorsPaused(room)) return {...s, court};
  const hidden = new Set();
  s.players.forEach((p,i) => { if (p && i !== seat && !canSee(m,eye,p)) hidden.add(i); });
  const visible = i => !hidden.has(i);
  const own = {...s, court, acks:s.acks.map((n,i) => i === seat ? n : 0)};
  own.events = eventsFor(m,s.events,seat,eye,hidden);
  // The periodic full stain history can contain old impacts behind cover.
  delete own.stains;
  if (!hidden.size) return own;
  own.players = s.players.map((p,i) => visible(i) ? p : null);
  for (const key of ['moves','bops','combos']) own[key] = s[key].map((n,i) => visible(i) ? n : 0);
  own.items = s.items.filter(it => visible(it.holder) && visible(it.wearer) && visible(it.grabber) &&
    visible(m.items.get(it.id)?.thrownBy));
  if (s.bikes) own.bikes = s.bikes.filter(row => visible(row[5]));
  if (s.glassSafeOff) own.glassSafeOff = s.glassSafeOff.filter(visible);
  if (s.duel?.moves) own.duel = {...s.duel, moves:s.duel.moves.map((move,i) => visible(s.duel.holders[i]) ? move : null)};
  if (s.obby) {
    own.obby = {...s.obby};
    for (const key of ['steps','scores','hits'])
      if (s.obby[key]) own.obby[key] = s.obby[key].filter(([i]) => visible(i));
    // Preserve the collision surface without identifying a hidden pilot.
    if (s.obby.lifts) {
      own.obby.lifts={...s.obby.lifts};
      for (const [n,lift] of Object.entries(s.obby.lifts))
        if (!visible(lift.pilot)) own.obby.lifts[n]={...lift,pilot:null,speed:0,drift:0};
    }
  }
  if (s.heads) own.heads = s.heads.filter(row => visible(row[8]));
  // A projectile that has cleared cover is a visible threat in its own right.
  const inFlight = p => visible(p.owner) || clear(m,eye,p);
  own.rockets = s.rockets.filter(inFlight);
  own.bullets = s.bullets.filter(inFlight);
  return own;
}

export function courtView(room, state, seat) {
  if (!room.match.competitive) return room.fairPlay ? {...state, court:room.fairPlay.status} : state;
  try {
    return project(room, state, seat, room.fairPlay.status);
  } catch {
    room.fairPlay.pause();
    return waiting(state, seat, room.fairPlay.status);
  }
}
