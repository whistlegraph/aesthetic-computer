// A short, local cut for the wall in the Gib Room. The old room goes
// away at the ring, including its rolling tape. Keep just this one life.
import { CFG, HZ } from './world.mjs';
import { tapeFrame } from './net.mjs';
import { oceanGrid } from './bowl-ship.mjs';
import { impactMotion, impactTick, sameImpact } from './gib-print.mjs';
import { cutAt } from './death-show.mjs';

const leadTicks = Math.round(1.2 * HZ);
const fps = 30;

// Only the path belongs in the shot. Drop ownership and socket metadata.
const tracks = list => list?.map(({id,x,y,z,dir}) =>
  dir ? {id,x,y,z,dir:{...dir}} : {id,x,y,z});

export function gibLead(log, {tick,seat}, life) {
  const history = [];
  for (const s of log || []) {
    if (s.tick < tick-leadTicks || s.tick >= tick) continue;
    const p = s.players?.[seat];
    if (!p?.alive || p.midlife || p.life !== life) continue;
    // Do not retain a snapshot's visual, other seats, chat or HUD.
    history.push({tick:s.tick,players:[{...p}],
      bikes:s.bikes?.filter(b=>b[5]===seat).map(b=>b.slice()),
      bullets:tracks(s.bullets),rockets:tracks(s.rockets)});
  }
  return history;
}

// Rush into the hit, linger through the break, then let the pieces land.
function slowMotion(start) {
  const cuts = [];
  for (const [end,rate] of [[-.2*HZ,.75],[.55*HZ,.2],[1.25*HZ,.5]]) {
    if (end > start) {
      cuts.push({start,end,rate});
      start = end;
    }
  }
  return cuts;
}

const mix = (a,b,k) => a + (b-a)*k;
const between = (a,b,k) => ({x:mix(a.x,b.x,k),y:mix(a.y,b.y,k),z:mix(a.z,b.z,k)});
const turn = (a,b,k) => a + Math.atan2(Math.sin(b-a),Math.cos(b-a))*k;

// A volley can lose a round between packets. Follow the same projectile
// even when its array slot changes, and never tween to a different one.
function inFlight(from,to,k) {
  if (!from?.length || !to?.length || !k) return from;
  const next = new Map(to.map(p=>[p.id,p]));
  return from.map(p=>{
    const q = p.id == null ? null : next.get(p.id);
    return q ? {...p,...between(p,q,k)} : p;
  });
}

// At one fifth speed there are only twelve physics steps a second.
// Interpolate the rigid pieces between steps, keeping the impacts exact.
function blend(a,b,k) {
  if (k===0) return a;
  if (k===1) return b;
  const parts = a.parts.map((p,i)=>{
    const q = b.parts[i];
    if (p.seat==null || p.part!==q?.part) return p;
    return {...p,...between(p,q,k),yaw:turn(p.yaw,q.yaw,k),
      pitch:turn(p.pitch,q.pitch,k),roll:turn(p.roll,q.roll,k)};
  });
  return {parts,aim:between(a.aim,b.aim,k)};
}

function camera(aim, t, angle, blast, parts) {
  const travel = Math.min(1,Math.max(0,t)/1.25);
  const yaw = angle.yaw + .42*t;
  const lift = angle.lift + .65*travel;
  let back = 3.1 + (blast ? 6 : 1.7)*travel + Math.max(0,-t)*.65;
  const head = blast && parts?.find(p=>p.part==='gib-head');
  if (head) {
    const spread = Math.hypot(head.x-aim.x,head.y-aim.y,head.z-aim.z);
    const follow = Math.min(1,4/Math.max(1,spread));
    aim = between(aim,head,.35*follow);
    back = Math.max(back,1.65+1.55*spread*follow);
  }
  const distance = back / Math.hypot(1,lift);
  return {
    eye:{x:aim.x+Math.sin(yaw)*distance,y:aim.y+lift*distance,z:aim.z+Math.cos(yaw)*distance},
    aim,look:{scale:2.12,bend:0,dof:0,lit:true},
  };
}

export function gibReplay(record, member, angle) {
  if (!sameImpact(record)) return null;
  const {event,body,world,lead,life} = record;
  const {tick,seat,at} = event;
  const recording = Symbol('gib');
  const members = [{seat,handle:member?.handle,colors:member?.colors}];
  angle ??= {yaw:(body.yaw || 0)*Math.PI/180+.32,lift:.34};
  const history = lead.slice();
  const last = history.at(-1)?.players[0];
  const base = at.y - (event.kind==='landing' ? 0 : event.item==='spike' ? .9 : .8);
  history.push({tick,players:[{...last,x:at.x,y:base+CFG.eyeHeight,z:at.z,alive:true,life}]});
  const cuts = slowMotion(history[0].tick-tick);
  const scenery = {parts:world.parts,sky:world.sky,dome:world.dome,film:true};
  if (world.course) {
    const sea = oceanGrid(false,3);
    scenery.parts = [...world.parts,[sea.update(world.course,at,false)]];
  }
  let motion, step, previous, current, began, picture;
  const pose = () => ({parts:motion.draws(),aim:motion.cameraTargets()[0] || at});
  function aftermath(offset) {
    const target = Math.ceil(offset);
    if (!motion || target < step) {
      motion = impactMotion(event,body);
      step = 0;
      previous = current = pose();
    }
    while (step < target) {
      previous = current;
      motion.step(1/HZ,world.solids,world.half,world.slab);
      step++;
      if (step>=target-1) current=pose();
    }
    return blend(previous,current,1+offset-step);
  }
  function read(now,still,full=false) {
    began ??= now;
    const rate = full ? HZ : fps;
    const frame = still ? -1 : Math.floor((now-began)*rate/1000);
    if (picture?.frame === frame && picture.full===full) return picture;
    const offset = still ? impactTick(event,body) : cutAt(cuts,HZ,frame/rate).tick;
    const t = offset/HZ;
    const live = {recording,frame,full,time:tick/HZ+t,scenery,members,players:[]};
    let aim;
    if (t < 0) {
      const atTick = tick+offset;
      const {snap,next,players:[p]} = tapeFrame(history,atTick);
      const k = next ? (atTick-snap.tick)/Math.max(1,next.tick-snap.tick) : 0;
      live.players[seat] = p;
      live.bikes = snap.bikes;
      live.bullets = inFlight(snap.bullets,next?.bullets,k);
      live.rockets = inFlight(snap.rockets,next?.rockets,k);
      aim = {x:p.x,y:p.y-CFG.eyeHeight+1,z:p.z};
    } else {
      // Advance the same seeded motion as the shirt, in fixed physics steps.
      // A seek, loop or a long look away costs at most one short follow-through.
      const pose = aftermath(offset);
      live.parts = pose.parts;
      aim = pose.aim;
    }
    live.shot = camera(aim,t,angle,event.kind==='blast',live.parts);
    return picture = live;
  }
  return {read,restart() { began = picture = undefined; }};
}
