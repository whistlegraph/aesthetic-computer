// A short, local cut for the wall in the Gib Room. The old room goes
// away at the ring, including its rolling tape. Keep just this one life.
import { CFG, HZ, SWIM_TICKS } from './world.mjs';
import { tapeFrame } from './net.mjs';
import { AFTERGLOW, replayRocketBursts } from './rocket-show.mjs';
import { setSkin, skinOf } from './skin.mjs';
import { impactMotion, impactTick, sameImpact } from './gib-print.mjs';
import { cutAt } from './death-show.mjs';

const leadTicks = Math.round(1.2 * HZ);
const fps = 30;

// Share draw packets with the game's rolling film, never the whole actor
// list. The extra swim interval covers the gap between splash and descent.
export function gibSample(frames,tick,p,impact) {
  if (frames.length && tick<=frames.at(-1).tick) {
    if (tick===frames.at(-1).tick || impact) return;
    frames.length=0;
  }
  if (impact) {
    if (tick>impact.tick+1.25*HZ) return;
  } else {
    while (frames.length && frames[0].tick<tick-leadTicks-SWIM_TICKS) frames.shift();
  }
  const frame={tick,body:[],gear:[],fx:[]};
  if (!impact) frame.at={x:p.x,y:p.y-CFG.eyeHeight+1,z:p.z};
  frames.push(frame);
  return frame;
}

// Save only what this hit emitted, before the live physics step. These
// queues can evict older pieces at capacity. A single clone preserves the
// link from a spurt to its ragdoll while leaving the live simulation alone.
export function captureImpact(gore,emit) {
  const keys=['dolls','gibs','drops','spurts','splats','fountains'];
  const prior=new Set([...keys.flatMap(key=>gore[key]),...(gore.sticky ? [...gore.sticky.strings,...gore.sticky.bubbles] : [])]);
  emit();
  const state={time:gore.time};
  for (const key of keys) state[key]=gore[key].filter(part=>!prior.has(part));
  // (Its strings and bubbles hold on to those same bodies, so they are cloned with them.)
  if (gore.sticky) state.sticky={strings:gore.sticky.strings.filter(s=>!prior.has(s)),bubbles:gore.sticky.bubbles.filter(b=>!prior.has(b))};
  if (state.dolls.length || state.gibs.length) return structuredClone(state);
}

// The launcher renderer needs flight time, direction and the confirmed
// detonation. Leave the shooter, hit list and socket metadata behind.
const point = ({x,y,z}) => ({x,y,z});
const tracks = list => list?.map(({id,x,y,z,dir,born,weaponId,coop}) =>
  dir ? {id,x,y,z,dir:point(dir),born,weaponId,...(coop && {coop})} : {id,x,y,z});

export function gibBursts(log,tick) {
  return replayRocketBursts(log || [],tick).map(({tick,at,rocket:{id,born,dir,coop}})=>
    ({tick,at:point(at),rocket:{id,born,dir:dir && point(dir),...(coop && {coop})}}));
}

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

// Identical rigid meshes and matching packed skins can move between the
// original samples. A weapon swap or a new particle starts on its own tick.
function poses(from,to,k) {
  if (!k || !to?.length) return from;
  return from.map((p,i)=>{
    let mesh=p[0];
    const match=q=>q[0]===mesh || (mesh.indices && mesh.indices===q[0].indices) ||
      (mesh.length && mesh.length===q[0].length && skinOf(mesh) && skinOf(mesh)===skinOf(q[0]));
    const q=to[i] && match(to[i]) ? to[i] : mesh.indices && to.find(match);
    if (!q) return p;
    if (mesh!==q[0]) {
      const a=mesh.vertices || mesh,b=q[0].vertices || q[0];
      const vertices=new Float32Array(a.length);
      for (let j=0;j<a.length;j++) vertices[j]=mix(a[j],b[j],k);
      if (mesh.indices) mesh={...mesh,vertices};
      else {
        setSkin(vertices,skinOf(mesh));
        mesh=vertices;
      }
    }
    return [mesh,mix(p[1],q[1],k),mix(p[2],q[2],k),mix(p[3],q[3],k),
      turn(p[4],q[4],k),turn(p[5],q[5],k),mix(p[6],q[6],k),turn(p[7],q[7],k)];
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

const ease = t => t<=0 ? 0 : t>=1 ? 1 : t*t*(3-2*t);
function camera(aim, t, angle, blast, parts, armed, burst) {
  const travel = Math.min(1,Math.max(0,t)/1.25);
  // Come in over the gun hand so the barrel reads in profile. Settle
  // back onto the print camera's open side as the pieces spread.
  const yaw = angle.yaw + .42*t - (armed ? 1.12*ease((.85-t)/1.05) : 0);
  const lift = angle.lift + .65*travel;
  let back = 3.1 + (blast ? 6 : 1.7)*travel + Math.max(0,-t)*.65;
  if (burst) {
    const weight=ease((t+.42)/.52)*ease((1-t)/.9);
    aim=between(aim,burst,.32*weight);
    back+=1.3*weight;
  }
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
    aim,look:{scale:2.12,bend:0,focus:back,dof:0,lit:true},
  };
}

export function gibReplay(record, member, angle) {
  if (!sameImpact(record)) return null;
  const {event,body,world,lead,life,bursts=[]} = record;
  const {tick,seat,at} = event;
  const recording = Symbol('gib');
  const members = [{seat,handle:member?.handle,colors:member?.colors}];
  angle ??= {yaw:(body.yaw || 0)*Math.PI/180+.32,lift:.34};
  const history = lead.slice();
  const last = history.at(-1)?.players[0];
  const base = at.y - (event.kind==='landing' ? 0 : event.item==='spike' ? .9 : .8);
  history.push({tick,players:[{...last,x:at.x,y:base+CFG.eyeHeight,z:at.z,alive:true,life}],
    rockets:bursts.filter(b=>b.tick===tick).map(b=>({id:b.rocket.id,...b.at}))});
  const cuts = slowMotion(history[0].tick-tick);
  const scenery = {parts:world.parts,sky:world.sky,dome:world.dome,film:true,
    course:world.course,light:world.light,weather:world.weather};
  const frames=world.frames || [];
  const actors=frames.filter(f=>f.tick<tick && f.at && f.body.length);
  const armed=actors.some(f=>f.gear.length);
  const burst=bursts.find(b=>b.tick===tick && Math.hypot(b.at.x-at.x,b.at.y-at.y,b.at.z-at.z)<4)?.at;
  const captured=world.hit?.tick===tick && world.impact;
  // The wet kind moves by the same small steps as its bodies (gore-body.mjs), so slow motion has somewhere to go between ticks.
  let motion, step, previous, current, began, picture, paused;
  const pose = () => ({parts:motion.draws(),aim:motion.cameraTargets()[0] || at});
  function aftermath(offset,still) {
    const grain=!still && captured?.sticky ? 3 : 1;
    const target = Math.ceil(offset*grain);
    if (!motion || target < step || still!==paused) {
      motion = impactMotion(event,body,!still && captured);
      paused=still;
      step = 0;
      previous = current = pose();
    }
    while (step < target) {
      previous = current;
      motion.step(1/HZ/grain,world.solids,world.half,world.slab);
      step++;
      if (step>=target-1) current=pose();
    }
    return blend(previous,current,1+offset*grain-step);
  }
  function read(now,still=false,full=false) {
    began ??= now;
    const rate = full ? HZ : fps;
    const frame = still ? -1 : Math.floor((now-began)*rate/1000);
    if (picture?.frame === frame && picture.full===full) return picture;
    const offset = still ? impactTick(event,body) : cutAt(cuts,HZ,frame/rate).tick;
    const t = offset/HZ;
    const atTick=tick+offset;
    const live = {recording,frame,full,still,time:atTick/HZ,scenery,members,players:[]};
    const visual=tapeFrame(frames,atTick,false)?.snap;
    if (!still && visual && atTick-visual.tick<HZ*.12 && (t<0 || visual.tick>=tick)) {
      live.fx=!visual.at && visual.gear.length ? [...visual.gear,...visual.fx] : visual.fx;
      live.clouds=visual.clouds;
    }
    live.bursts=still ? [] : bursts.filter(b=>b.tick<=atTick && atTick-b.tick<AFTERGLOW*HZ)
      .map(b=>({...b,age:(atTick-b.tick)/HZ}));
    let aim;
    if (t < 0) {
      const {snap,next,players:[p]} = tapeFrame(history,atTick);
      const k = next ? (atTick-snap.tick)/Math.max(1,next.tick-snap.tick) : 0;
      live.players[seat] = p;
      live.bikes = snap.bikes;
      live.bullets = inFlight(snap.bullets,next?.bullets,k);
      live.rockets = inFlight(snap.rockets,next?.rockets,k);
      aim = {x:p.x,y:p.y-CFG.eyeHeight+1,z:p.z};
      if (actors.length) {
        const {snap:a,next:b}=tapeFrame(actors,atTick,false);
        const u=b ? Math.max(0,(atTick-a.tick)/(b.tick-a.tick)) : 0;
        const gear=poses(a.gear,b?.gear,u);
        live.actors=[...poses(a.body,b?.body,u),...gear];
        live.shadow=u>.5 ? b.shadow : a.shadow;
        aim=b ? between(a.at,b.at,u) : a.at;
        if (gear.length) {
          const [,x,y,z]=gear[0];
          if (Math.hypot(x-aim.x,y-aim.y,z-aim.z)<1.5)
            aim=between(aim,{x,y,z},.32*ease(-t/.3));
        }
      }
    } else {
      // The reduced-motion poster stays identical to the shirt. A live hit
      // continues from its own initial velocities, even after leaving the room.
      const pose = aftermath(offset,still);
      live.parts = pose.parts;
      if (!still && motion.sticky) live.gore = motion;
      aim = pose.aim;
    }
    live.shot = camera(aim,t,angle,event.kind==='blast',live.parts,!still && armed,!still && burst);
    live.shot.look={...live.shot.look,...world.look,time:(world.time ?? tick/HZ)+t,still};
    return picture = live;
  }
  return {read,restart() { began = picture = undefined; }};
}
