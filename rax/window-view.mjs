// Read-only, draw-sized descriptions. Never open a room or run its
// snapshot machinery on behalf of an eye in another match.
import { CFG, HZ, STAGE, direction } from './world.mjs';
import { bankWindow, homeWindow, nearHome, portalPoint, windowAllowed } from './bowl-windows.mjs';
import { lookThrough, walkFrom } from './world-walk.mjs';
import { sideBowl } from './world-paths.mjs';
import { packCar } from './rc-cars.mjs';
import { distantBoxes, poseObject } from './objects.mjs';
import { AFTERGLOW, isLauncher, rocketDoorTick } from './raxette.mjs';
import { flowerFrame } from './freaky-flower.mjs';

const r=n=>Math.round(n*100)/100;
const xyz=p=>({x:r(p.x),y:r(p.y),z:r(p.z)});
const flight=p=>({id:p.id,born:p.born,dir:xyz(p.dir),coop:p.coop || undefined});

// In third person the body faces its stride. Look through the window
// and step out of it along the camera direction from the same input.
export function windowAim({player,last}) {
  return player.freeWalk && last?.freeWalk ? last : player;
}

export function canStep(room,seat,w) {
  const m=room.match, s=m.seats[seat], p=s?.player;
  if (!w || room.handoff || m.competitive || !p?.alive || s.trial || p.skyEntry || p.frozen ||
      p.midlife || p.seaTicks || p.remote!=null || p.limp || p.shut) return false;
  if (room.key!==STAGE) return room.key===w.to && !m.survival?.ended &&
    !s.run?.bitten && nearHome(p,w);
  return m.stageScheme==='practice' && m.slab?.ship && windowAllowed(w,m.focusedBowl) &&
    w.near(p) && !m.duel.holders.includes(seat) && !s.grab && (w.id==='jungle' || !m.held(seat));
}

// A generous cone includes the edges of the hole, near actors' limbs
// and the extra head movement of a headset. Geometry still occludes them.
export function windowFrame(from,w,back,viewer,focused) {
  const frame={type:'window-view',id:w.id,back,players:[]};
  if (back) frame.focused=focused;
  if (!from || from.match.competitive) return frame;
  const m=from.match, eye=portalPoint(w,viewer,back), exit=back ? w.site : w.home;
  const dx=exit.x-eye.x, dz=exit.z-eye.z, range=Math.hypot(dx,dz);
  const visible=p=>{
    const x=p.x-eye.x, z=p.z-eye.z;
    if (x*x+z*z>48**2 || p.y < -1) return false;
    return range<1.3 || (x*dx+z*dz>0 && Math.abs(x*dz-z*dx)<1.35*Math.hypot(x,z)+1.5*range);
  };
  frame.tick=m.tick;
  if (back || sideBowl(w.to)) {
    frame.scheme=m.bowlScheme || undefined;
    if (frame.scheme==='rocket') frame.duel={kind:'rocket',startedAt:m.duel.startedAt,
      door:rocketDoorTick(m.items.values())};
    if (m.flower) frame.flower=flowerFrame(m.flower,m.tick/HZ);
  }
  m.seats.forEach((s,seat)=>{
    const p=s?.player;
    if (!p?.alive || !visible(p)) return;
    const colors=from.members[seat]?.colors?.map(c=>(c.r<<16)|(c.g<<8)|c.b);
    frame.players.push({seat,...xyz(p),yaw:r(p.yaw),pitch:r(p.pitch),vx:r(p.vx),vz:r(p.vz),
      onGround:!!p.onGround,colors,crouchT:p.crouchT||undefined,proneT:p.proneT||undefined});
  });
  if (m.jungle) frame.cats=m.jungle.cats.filter(p=>p && visible(p))
    .map(c=>[c.kind,r(c.x),r(c.y),r(c.z),r(c.yaw),c.phase]);
  if (m.waves) frame.heads=m.heads.filter(visible).slice(0,24)
    .map(p=>[p.id,r(p.x),r(p.y),r(p.z),r(p.yaw),p.kind,p.stage,Math.min(1,(m.tick-p.born)/HZ)]);
  if (m.survival) {
    const {phase,wave,field,foes}=m.survival;
    frame.survival={phase,wave,space:field.space,foes:foes.filter(visible).slice(0,32).map(p=>({
      id:p.id,kind:p.kind,...xyz(p),yaw:r(p.yaw),
      ...(p.wind && {wind:{start:p.wind.start,end:p.wind.end,...(p.wind.spit && {
        aim:[r(p.wind.x),r(p.wind.y-CFG.eyeHeight),r(p.wind.z)]})}}),
    }))};
  }
  if (m.trampoline?.active) frame.trampoline=m.trampoline.snapshot();
  if (from.bowlBall?.active) {
    const b=from.bowlBall.ball;
    frame.balls=[{...xyz(b),vx:r(b.vx),vz:r(b.vz)}];
  }
  if (m.rc) frame.cars=m.rc.cars.map(packCar);
  if (m.rockets.length) frame.rockets=m.rockets.filter(visible).slice(0,12)
    .map(p=>({...xyz(p),...flight(p),weaponId:isLauncher(p.weaponId) ? p.weaponId : undefined}));
  if (m.bullets.length) frame.bullets=m.bullets.filter(visible).slice(0,16).map(xyz);
  // A crossing eye needs the plume's seed and direction, never the hit list.
  const bursts=m.events.filter(e=>e.type==='blast' && e.rocket && m.tick-e.tick<AFTERGLOW*HZ && visible(e.at));
  if (bursts.length) frame.bursts=bursts.slice(-4).map(e=>({tick:e.tick,at:xyz(e.at),rocket:flight(e.rocket)}));
  const effects=m.events.filter(e=>!e.rocket && (e.type==='blast' || e.type==='shot') && e.at && visible(e.at) && m.tick-e.tick<12);
  if (effects.length) frame.effects=effects.slice(-8).map(e=>({type:e.type,at:xyz(e.at),age:(m.tick-e.tick)/HZ}));
  // Refer to the built-in models by rack ID. For player objects send just
  // a bounded set of coloured solids, with no program or identifying data.
  const items=[], solids=[];
  for (const p of m.items.values()) {
    if (!p.house || p.awayUntil || p.wearer>=0 || !visible(p)) continue;
    items.push({id:p.id,kind:p.kind,...xyz(p),holder:p.holder,spin:p.spin||undefined});
    if (items.length>=32) break;
  }
  for (const o of m.tapeObjects || []) {
    if (o.house || !o.geometry?.boxes) continue;
    const shape=o.geometry.motion ? poseObject(o,m.tick/HZ) : o;
    const pos=o.item ? m.items.get(o.id) : shape;
    if (!pos || pos.awayUntil || !visible(pos)) continue;
    for (const b of distantBoxes(shape.geometry)) {
      if (solids.length>=64) break;
      solids.push([r(pos.x+b.x),r((pos.y||0)+b.y),r(pos.z+b.z),r(b.w),r(b.h),r(b.d),b.color|0]);
    }
    if (solids.length>=64) break;
  }
  if (items.length) frame.items=items;
  if (solids.length) frame.solids=solids;
  return frame;
}

export function tellWindows(rooms,focused,send) {
  for (const [key,to] of rooms) {
    if (to.match.district && !focused) {
      if (to.match.competitive || !walkFrom(key).length) continue;
      for (const [ws,seat] of to.clients) {
        const s=to.match.seats[seat], p=s?.player;
        if (!p?.alive || ws.bufferedAmount>65536) continue;
        const {yaw,pitch}=windowAim(s);
        const gate=lookThrough(key,p,direction(yaw,pitch));
        if (gate) send(ws,windowFrame(rooms.get(gate.out),gate.link,gate.back,p,focused));
      }
      continue;
    }
    const back=key!==STAGE, home=back && homeWindow(key);
    if (to.match.competitive || (back ? !home : to.match.stageScheme!=='practice')) continue;
    for (const [ws,seat] of to.clients) {
      const p=to.match.seats[seat]?.player;
      if (!p?.alive || ws.bufferedAmount>65536) continue;
      const {yaw,pitch}=windowAim(to.match.seats[seat]);
      const aim=direction(yaw,pitch);
      const w=back ? home : bankWindow(p,aim,focused);
      if (!w || (back && (Math.hypot(p.x-w.home.x,p.z-w.home.z)>16 || aim.z>.2))) continue;
      send(ws,windowFrame(rooms.get(back ? STAGE : w.to),w,back,p,focused));
    }
  }
}
