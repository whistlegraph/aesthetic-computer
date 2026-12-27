// One socket per destination. Both the authority and the two views use
// these anchors. A window has no crossing plane in the movement solver.
import { CFG, seatRaxball } from './world.mjs';
import { bowlMovement } from './net.mjs';
import { JUNGLE_STONE, atJungleStone, popOut } from './jungle-door.mjs';
import { JUNGLE_ROOM, JUNGLE_DOOR } from './jungle.mjs';
import { DRAWING_STONE, atDrawingStone } from './fungus-stone.mjs';
import { FUNGUS_ROOM, FUNGUS } from './fungus-room.mjs';
import { SILT } from './partitions.mjs';
import { fieldDoors } from './battlefield-stones.mjs';

const deg=180/Math.PI;
function link(door,z=-door.part.half+.7,floor=door.part===SILT ? 3 : 0) {
  const {site}=door, {bearing}=site;
  const n={x:Math.sin(bearing),z:Math.cos(bearing)};
  // Vertical stays vertical when looking through a sloping piece of bank.
  // The return glass is set just clear of the south wall's painted trim.
  const home=Object.freeze({x:0,y:floor+site.y,z});
  const bankPlane=[-n.x,0,-n.z,-Math.hypot(site.x,site.z)];
  return Object.freeze({...door,n,home,floor,bankPlane,roomPlane:[0,0,1,z]});
}

export const bowlWindows=Object.freeze([
  link({id:'jungle',site:JUNGLE_STONE,near:atJungleStone,to:JUNGLE_ROOM,label:'Jungle'},JUNGLE_DOOR.z),
  link({id:'drawing',site:DRAWING_STONE,near:atDrawingStone,to:FUNGUS_ROOM,label:"Fungushead's room"},
    -FUNGUS.half+FUNGUS.wall.deep+.15),
  ...fieldDoors.map(door=>link(door)),
]);
export const windowById=id=>bowlWindows.find(w=>w.id===id);
export const homeWindow=room=>bowlWindows.find(w=>w.to===room);
export const windowAllowed=(w,focused)=>!!w && (!focused || (focused !== 'holiday' && focused !== 'ice' && !!w.part));

export function nearHome(p,w) {
  return !!w && !!p?.alive && !p.frozen && !p.skyEntry && !p.seaTicks && !p.midlife &&
    p.z>=w.home.z-.1 && Math.abs(p.y-w.home.y)<1.65 && Math.hypot(p.x-w.home.x,p.z-w.home.z)<3.4;
}
// Aiming back at a small window while armed must leave neighbouring
// targets available. Touch uses the ray through the actual contact.
export function aimsHome(p,w,aim) {
  if (!nearHome(p,w) || !aim || !(aim.z<0)) return false;
  const d=(w.home.z-p.z)/aim.z;
  return Math.hypot(p.x+aim.x*d-w.home.x,p.y+(aim.y||0)*d-w.home.y)<.95;
}

// Only one offscreen pass per eye. Keep the nearest centred window live,
// even just outside Use range, and leave the other landmarks legible.
export function bankWindow(p,aim,focused) {
  if (!p || !aim) return null;
  let choice=null, score=.26;
  for (const w of bowlWindows) {
    if (!windowAllowed(w,focused)) continue;
    const x=w.site.x-p.x,y=w.site.y-p.y,z=w.site.z-p.z;
    const d=Math.hypot(x,y,z);
    if (d>7) continue;
    const dot=(x*aim.x+y*(aim.y||0)+z*aim.z)/Math.max(.01,d);
    const value=dot-.025*d;
    if (value>score) {score=value; choice=w;}
  }
  return choice;
}

export const portalTurn=(w,back)=>(back ? 1 : -1)*w.site.bearing*deg;
export const portalYaw=(w,yaw,back)=>(yaw+portalTurn(w,back)+360)%360;
export function portalVector(w,x,z,back) {
  const {n}=w;
  return back ? {x:x*n.z+z*n.x,z:-x*n.x+z*n.z} : {x:x*n.z-z*n.x,z:x*n.x+z*n.z};
}
export function portalPoint(w,p,back) {
  const from=back ? w.home : w.site, to=back ? w.site : w.home;
  const v=portalVector(w,p.x-from.x,p.z-from.z,back);
  return {x:to.x+v.x,y:to.y+p.y-from.y,z:to.z+v.z};
}
export function portalArrival(w,p,back,seats=[],soccer=false) {
  const at=back ? popOut(w.site) : {x:w.home.x,z:w.home.z+2.45,y:w.floor};
  const tx=back ? w.n.z : 1, tz=back ? -w.n.x : 0;
  // The clear strip in front of each sill has room for staggered arrivals.
  for (const u of [0,-.9,.9,-1.8,1.8]) {
    const x=at.x+u*tx,z=at.z+u*tz;
    if (seats.every(s=>!s?.player.alive || Math.hypot(s.player.x-x,s.player.z-z)>.82)) {
      at.x=x; at.z=z;
      break;
    }
  }
  const v=portalVector(w,p.vx,p.vz,back);
  const landing={x:at.x,z:at.z,y:at.y+CFG.eyeHeight,vx:v.x,vy:0,vz:v.z,
    yaw:portalYaw(w,p.yaw,back),pitch:p.pitch,onGround:true,skyEntry:false};
  // A late arrival cannot enter an active Raxball court. Pick the same
  // spot on the walk now, before sending the landing to the client.
  if (back && soccer) {
    landing.alive=true;
    seatRaxball(landing,false);
  }
  return landing;
}
export function portalCommand(w,c,back) {
  return {...bowlMovement(c),yaw:portalYaw(w,c.yaw,back),drop:false};
}

// Move the eye into the recess, then take a second half stride onto the
// destination floor. The two end poses meet looking along the same ray.
export const STEP_IN_MS=430, STEP_OUT_MS=340;
export function stepCamera(eye,aim,{window:w,back,arriving,t,rim},body) {
  const here=back ? w.home : w.site;
  const dx=back ? 0 : w.n.x, dz=back ? -1 : w.n.z;
  const u=Math.min(1,Math.max(0,arriving ? 1-t : t));
  const s=u*u*(3-2*u), lift=Math.sin(Math.PI*u);
  const d=.14;
  // Going up to the spectator walk, rise first and clear the coping.
  const stride=(a,b)=>a+(b-a)*(rim ? s*(2-s) : s);
  const head={x:stride(eye.x,here.x-d*dx)+.046*dz*lift,
    y:eye.y+(here.y-eye.y)*(rim ? s*s : s)+(arriving ? -.085 : .13)*lift,
    z:stride(eye.z,here.z-d*dz)-.046*dx*lift};
  const yaw=Math.atan2(aim.x-eye.x,aim.z-eye.z);
  const delta=Math.atan2(dx,dz)+(arriving ? Math.PI : 0)-yaw;
  const turn=yaw+Math.atan2(Math.sin(delta),Math.cos(delta))*s;
  const tilt=Math.atan2(aim.y-eye.y,Math.hypot(aim.x-eye.x,aim.z-eye.z))*(1-s);
  // The server has already placed the player on the landing. Move the
  // rendered torso and hands with the eye so the camera never overtakes
  // its own back on the way out. Leave the simulated body untouched.
  const self=body && {...body,x:body.x+(head.x-eye.x),y:body.y+(head.y-eye.y),z:body.z+(head.z-eye.z),
    yaw:body.yaw+(turn-yaw)*deg,pitch:(body.pitch || 0)*(1-s)};
  return {eye:head,aim:{x:head.x+Math.sin(turn),y:head.y+Math.tan(tilt),z:head.z+Math.cos(turn)},self};
}
