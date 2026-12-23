// Server and both eyes share this directed graph. Each edge has one
// physical doorway at each end. No client message can choose an exit.
import { CFG, STAGE, direction, seatRaxball } from './world.mjs';
import { bowlWindows, portalVector, portalYaw } from './bowl-windows.mjs';
import { LANDING, PLAYROOMS, COURTS, BACK, gates, courtHeight, sideBowl, walkRoom } from './world-paths.mjs';

const make=(from,to,id,entry,exit,floor=0,part=null)=>{
  const n={x:Math.round(Math.sin(entry.bearing)),z:Math.round(Math.cos(entry.bearing))};
  const site=Object.freeze({...entry,y:entry.height/2});
  const home=Object.freeze({x:0,y:floor+site.y,z:exit,width:entry.width,height:entry.height,colour:entry.colour});
  const bankPlane=[-n.x,0,-n.z,-n.x*site.x-n.z*site.z];
  return Object.freeze({id:'walk-'+id,via:id,from,to,walk:true,site,home,n,floor,
    part:part?.part,zombies:part?.zombies,bankPlane,roomPlane:[0,0,1,exit]});
};
export const east = make(STAGE,LANDING,'east',
  {...BACK,x:11.55,z:0,bearing:Math.PI/2,width:3.8,height:3.18},BACK.z);
export const walks=Object.freeze([
  east,
  ...Object.entries({...COURTS,playrooms:PLAYROOMS}).map(([id,key])=>
    make(LANDING,key,id,gates[id],-15.83,courtHeight)),
  ...bowlWindows.map(d=>make(LANDING,d.to,d.id,gates[d.id],d.home.z,d.floor,d)),
]);
const byRoom=new Map(), byId=new Map();
const empty=Object.freeze([]);
for (const link of walks) {
  byId.set(link.id,link);
  for (const room of [link.from,link.to]) {
    if (!byRoom.has(room)) byRoom.set(room,[]);
    const back=room===link.to;
    byRoom.get(room).push(Object.freeze({link,back,
      out:back ? link.from : link.to,
      centre:back ? link.home : link.site,
      nx:back ? 0 : link.n.x,nz:back ? -1 : link.n.z,
    }));
  }
}
export const walkById=id=>byId.get(id);
export const walkFrom=(room,focused=false)=>{
  if (focused && !walkRoom(room)) return empty;
  return byRoom.get(room) || empty;
};
export const walkTo = to=>walks.find(w=>w.to===to);
export const walkBySite = via=>byId.get('walk-'+via);
export function approachPath(via,off=2.55) {
  const {site,n}=walkBySite(via);
  return {x:site.x-off*n.x,z:site.z-off*n.z};
}
export const branchOf=({from,to},back)=>back ? from : to;

// One live, off-axis view per eye. Wide arches fill the view before a
// narrow door beside them. An edge-on frame must not hide a farther one.
export function lookThrough(room,p,aim,focused=false) {
  if (!p || !aim) return null;
  let result=null, best=0;
  for (const gate of walkFrom(room,focused)) {
    const {centre:c,nx,nz}=gate;
    const x=c.x-p.x, z=c.z-p.z, y=c.y-p.y, d=Math.hypot(x,y,z);
    if (d>37 || x*nx+z*nz<-.08 || aim.x*nx+aim.z*nz<.04) continue;
    const dot=(aim.x*x+aim.z*z+(aim.y||0)*y)/Math.max(.05,d);
    const rank=(dot-.32)*c.width/(2.5+d);
    if (rank>best) { best=rank; result=gate; }
  }
  return result;
}

// Only an outward stride counts. A tangent carve, a wave, a shove, a
// spectator camera and a still body facing the opening cannot trigger it.
// The walls of existing missions stop a player's centre short by a radius.
export function crossing(room,p,cmd,focused=false) {
  if (!p?.alive || !cmd || p.skyEntry || p.frozen || p.midlife || p.limp ||
      p.seaTicks || p.shut || p.rcDrive || p.remote!=null || p.boat || p.balloon ||
      p.highBar || p.bellGrip || p.railGrip || p.obbyGrip) return null;
  const forward=cmd.fwd||0,right=cmd.right||0;
  if (Math.hypot(forward,right)<.16) return null;
  const aim=direction(cmd.yaw);
  const dx=aim.x*forward-aim.z*right, dz=aim.z*forward+aim.x*right;
  for (const gate of walkFrom(room,focused)) {
    const {centre:c,link:w,back,nx,nz}=gate;
    const x=c.x-p.x,z=c.z-p.z, depth=x*nx+z*nz, across=x*nz-z*nx;
    const bank=!back && w===east;
    const close=bank ? .12 : back && sideBowl(room) ? .62 : back && w!==east ? .82 : .24;
    if (depth>close || depth<-(bank ? .81 : .42) || Math.abs(across)>c.width/2-.31) continue;
    const above=p.y-(back?w.floor:0);
    if (above<.3 || above>(bank && p.swimming ? 5.9 : c.height+.25)) continue;
    if (dx*nx+dz*nz < (bank ? .66 : .48)*Math.hypot(dx,dz)) continue;
    if (bank && Math.hypot(p.vx,p.vz)>.5 && p.vx<.52*Math.hypot(p.vx,p.vz)) continue;
    return gate;
  }
  return null;
}

export function walkAllowed(room,seat,gate) {
  const m=room.match,s=m.seats[seat];
  if (!gate || !s || room.handoff || m.competitive || s.run?.bitten || m.survival?.ended ||
      m.duel?.holders.includes(seat) || s.grab || m.training?.seat===seat) return false;
  // A trial can explore the landing and watch the courts. It cannot
  // receive mission equipment or take a place in a combat round.
  if (s.trial && gate.out!==STAGE && !walkRoom(gate.out)) return false;
  if (m.bowlBall?.playing?.(s)) return false;
  return true;
}

// Keep the side of the threshold, bearing and horizontal momentum. From
// every fight the home arch is directly behind the spectator on the rim.
export function walkArrival(gate,p,seats=[],soccer=false) {
  const {link:w,back,out}=gate;
  const dst=back ? w.site : w.home;
  const nx=back ? -w.n.x : 0,nz=back ? -w.n.z : 1;
  const u=back ? p.x-w.home.x : (p.x-w.site.x)*w.n.z-(p.z-w.site.z)*w.n.x;
  const rim=sideBowl(out);
  const stride=out===STAGE ? 1.92 : rim ? 1.06 : out===LANDING ? 1.48 : 2.05;
  const v=portalVector(w,p.vx||0,p.vz||0,back);
  const reach=Math.min(1.34,dst.width/2-.46);
  const offset=Math.max(-reach,Math.min(reach,u));
  const at={x:dst.x+nx*stride,y:(back?0:w.floor)+CFG.eyeHeight,z:dst.z+nz*stride,
    yaw:portalYaw(w,p.yaw,back),pitch:p.pitch||0,vx:v.x,vz:v.z,vy:0,onGround:true,skyEntry:false};
  // Try the same line first, then an empty parallel lane. An extra row
  // on the far floor is preferable to stacking two friends on one spot.
  outer: for (const extra of rim ? [0] : [0,.9,1.8]) {
    for (const t of [offset,0,-.94,.94,-reach,reach]) {
      const x=at.x+nz*t+nx*extra,z=at.z-nx*t+nz*extra;
      if (seats.every(s=>!s?.player.alive || Math.hypot(x-s.player.x,z-s.player.z)>.82)) {
        at.x=x;at.z=z;break outer;
      }
    }
  }
  if (out===STAGE && soccer) {at.alive=true; seatRaxball(at,false);}
  return at;
}
