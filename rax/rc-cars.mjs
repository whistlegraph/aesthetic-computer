// RC cars, their handsets and a clockwise flying lap around the mast.
// The server runs one step per room tick, regardless of packet rate. The same
// step runs on the driver's screen between authoritative snapshots.
import {bowlHeight, bowlGrade} from './skate-bowl.mjs';
import {bowlSurface, deckFeel, poolCurrent} from './bowl-ship.mjs';
import {WALK} from './bowl-walk.mjs';
import {poleStop} from './raxbowlpole.mjs';

const TAU=Math.PI*2, dt=1/60, R=.46, rail=WALK.railAt-R;
const lip=WALK.inner*.965; // Same takeoff line as advanceBowl.
const carCount=2;
const clamp=(n,a,b)=>Math.max(a,Math.min(b,n));
// Older recordings can still contain all eight colours.
export const RC_COLORS=Object.freeze([
  ['DeepPink',0xff1493], ['Gold',0xffd700], ['Aqua',0x00ffff], ['LimeGreen',0x32cd32],
  ['DarkOrange',0xff8c00], ['BlueViolet',0x8a2be2], ['Tomato',0xff6347], ['DodgerBlue',0x1e90ff],
]);
export const RC_GATES=Array.from({length:6},(_,i)=>{
  const a=.1-i*TAU/6, x=Math.sin(a), z=Math.cos(a);
  return {x:x*9,z:z*9,ux:x,uz:z,yaw:a,width:6.4};
});
export const rcBed=(x,z)=>Math.hypot(x,z)>=WALK.inner ? WALK.y : bowlHeight(x,z,WALK.inner);
export const rcSurface=(course,x,z)=>Math.max(rcBed(x,z),bowlSurface(course.wash,x,z));
export const rcHandset=(course,x,z)=>rcSurface(course,x,z)+.35;

export function nearbyRemote(cars,p,course) {
  if (!p?.alive || p.remote!=null || p.pole || p.seaTicks || p.skyEntry || p.bike || p.boat ||
      p.frozen || p.midlife || !course?.wash?.pool) return;
  let best, distance=1.95;
  for (const car of cars || []) {
    if (car.owner>=0) continue;
    const {rx,rz}=car, d=Math.hypot(p.x-rx,p.z-rz);
    if (d<=distance && Math.abs(p.y-rcHandset(course,rx,rz))<1.9) {
      best=car;
      distance=d;
    }
  }
  return best;
}

function park(id,course) {
  const a=Math.PI+id*TAU/carCount, x=9*Math.sin(a), z=9*Math.cos(a);
  return {id,x,z,y:rcSurface(course,x,z),yaw:a-Math.PI/2,vx:0,vz:0,vy:0,wet:false,
    air:false,boost:false,charge:1,cool:0,owner:-1,rx:x*.47,rz:z*.47,
    next:-1,start:0,passed:0,laps:0,last:0,best:0};
}

function barrier(car) {
  const r=Math.hypot(car.x,car.z);
  if (r<=rail) return;
  const nx=car.x/r,nz=car.z/r,into=1.46*Math.max(0,nx*car.vx+nz*car.vz);
  car.x=nx*rail; car.z=nz*rail;
  car.vx-=nx*into; car.vz-=nz*into;
}

// On marble vx/vz measure travel along the surface. Fit this tick's travel
// to the actual conical bands, even when a fast car crosses several at once.
function roll(car,bed) {
  const {x,z,vx,vz}=car, dx=vx*dt, dz=vz*dt;
  const rise=t=>rcBed(x+dx*t,z+dz*t)-bed;
  if (!rise(1)) return 1;
  const d2=dx*dx+dz*dz;
  let lo=0,hi=1;
  for(let i=0;i<10;i++) {
    const t=(lo+hi)/2;
    if (d2*t*t+rise(t)**2>d2) hi=t; else lo=t;
  }
  return (lo+hi)/2;
}

// As on a skateboard, speed across the lip becomes height. Speed along it
// carries the car around the rim until it turns back down the same wall.
function launch(car,r,pop,course) {
  const distance=Math.hypot(car.x,car.z), nx=car.x/distance,nz=car.z/distance;
  const out=car.vx*nx+car.vz*nz, along=car.vx*nz-car.vz*nx;
  const up=out*Math.sin(Math.atan(bowlGrade(r)));
  if (up<2 || Number.isFinite(bowlSurface(course.wash,nx*r,nz*r))) return false;
  car.pipe={r,out,along,up:Math.min(18,up+pop)};
  car.x=r*nx; car.z=r*nz;
  car.y=rcBed(car.x,car.z);
  car.vx=nz*along; car.vz=-nx*along;
  car.vy=car.pipe.up;
  car.air=true;
  car.wet=false;
  return true;
}

function flyRim(car,course,gravity) {
  const {r,out,along,up}=car.pipe;
  const a=Math.atan2(car.x,car.z)+along*dt/r, nx=Math.sin(a),nz=Math.cos(a);
  car.x=nx*r; car.z=nz*r;
  car.vx=nz*along; car.vz=-nx*along;
  car.vy-=gravity*dt;
  car.y+=car.vy*dt;
  const base=rcSurface(course,car.x,car.z);
  const target=a+Math.atan2(along,-out);
  if (car.y>base) {
    const delta=target-car.yaw;
    car.yaw+=Math.atan2(Math.sin(delta),Math.cos(delta))*Math.min(1,gravity*dt/Math.max(.001,up+car.vy));
    return;
  }
  car.y=base;
  car.air=false;
  car.wet=base>rcBed(car.x,car.z)+.035;
  car.vy=0;
  car.vx-=nx*out; car.vz-=nz*out;
  car.yaw=target;
  delete car.pipe;
}

export function driveCar(car,cmd,course) {
  const {x,z}=car, bed=rcBed(x,z), water=bowlSurface(course.wash,x,z);
  const level=Math.max(bed,water), wet=water>bed+.035;
  const contact=!car.air && car.y<=level+.075;
  const f=cmd?.fwd||0, steer=cmd?.right||0;
  const speed=Math.hypot(car.vx,car.vz), g=deckFeel(course,x,z);
  const fall=19*Math.max(.42,g.y);
  const jump=contact && cmd?.jumpPressed && !car.cool;
  car.cool=jump?35:Math.max(0,car.cool-1);
  // A held trigger needs a short recharge after it empties the battery.
  car.boost=!car.pipe && !!(cmd?.buttons&2) && car.charge>(car.boost ? .012 : .18);
  car.charge=clamp(car.charge+dt*(car.boost?-.54:.15),0,1);
  if (car.pipe) return flyRim(car,course,fall);
  const reversing=car.vx*Math.sin(car.yaw)+car.vz*Math.cos(car.yaw)<-1;
  const turn=(contact?2.92:1.78)*(1-.37*Math.min(1,speed/16));
  car.yaw=(car.yaw-dt*turn*steer*(reversing?-1:1)+TAU)%TAU;
  const sx=Math.sin(car.yaw),sz=Math.cos(car.yaw);
  const thrust=(contact?(f<0?19:24)*f:2.5*f)+(car.boost?31:0);
  const slip=car.vx*sz-car.vz*sx;
  const grip=contact ? (wet?6.4:12.5) : .08;
  const drift=wet && contact ? poolCurrent(course.wash,x,z) : null;
  const drag=contact ? (!cmd?12:f || car.boost ? 1.24 : 2.5) : .21;
  const gravity=wet && contact ? 1.75 : 17;
  const r=Math.hypot(x,z);
  const grade=!wet && contact ? bowlGrade(r) : 0;
  const bank=grade ? fall*grade/Math.hypot(1,grade)/r : 0;
  car.vx+=dt*(thrust*sx-slip*sz*grip+g.x*gravity-bank*x-drag*(car.vx-(drift?.x||0)));
  car.vz+=dt*(thrust*sz+slip*sx*grip+g.z*gravity-bank*z-drag*(car.vz-(drift?.z||0)));
  if (!cmd && contact && speed<.28) car.vx=car.vz=0;
  const cap=Math.min(1,24/(Math.hypot(car.vx,car.vz)||1));
  car.vx*=cap; car.vz*=cap;
  if (jump) {
    if (grade && launch(car,r,6.65,course)) return;
    car.vy=6.65;
  }
  const rolling=contact && !jump && !wet;
  const step=rolling ? roll(car,bed) : 1;
  car.x+=car.vx*dt*step; car.z+=car.vz*dt*step;
  poleStop({x,z},car,R,car.y);
  barrier(car);
  const base=rcSurface(course,car.x,car.z);
  if (rolling && r<lip && Math.hypot(car.x,car.z)>=lip && launch(car,lip,0,course)) return;
  car.vy-=dt*fall;
  car.y+=car.vy*dt;
  if (car.y<=base || rolling || (contact && !jump && base>=level-.16)) {
    car.y=base;
    car.vy=0;
  }
  car.air=car.y>base;
  car.wet=!car.air && base>rcBed(car.x,car.z)+.035;
}

function collide(a,b) {
  if (Math.abs(a.y-b.y)>.57) return;
  const x=b.x-a.x,z=b.z-a.z,d=Math.hypot(x,z);
  if (d>=R*2) return;
  const nx=d?x/d:1,nz=d?z/d:0, push=(R*2-d)*.5;
  const impulse=.81*Math.max(0,(a.vx-b.vx)*nx+(a.vz-b.vz)*nz);
  a.x-=nx*push; a.z-=nz*push; b.x+=nx*push; b.z+=nz*push;
  a.vx-=nx*impulse; a.vz-=nz*impulse; b.vx+=nx*impulse; b.vz+=nz*impulse;
  barrier(a); barrier(b);
}

// A car can start at any arch. It must cross all six in sequence and then
// cross its first one again. Rendered arrows and crossing share one normal.
export function crossGate(car,x,z,tick) {
  for (let i=0;i<RC_GATES.length;i++) {
    if (car.next>=0 && i!==car.next) continue;
    const {ux,uz,width}=RC_GATES[i];
    const a=z*ux-x*uz, b=car.z*ux-car.x*uz;
    if (!(a<0 && b>=0)) continue;
    const t=a/(a-b);
    const across=(x+(car.x-x)*t)*ux+(z+(car.z-z)*t)*uz;
    if (Math.abs(across-9)>width/2) continue;
    if (car.next<0) car.start=tick;
    else if (++car.passed===RC_GATES.length) {
      car.last=tick-car.start;
      car.best=Math.min(car.best || Infinity,car.last);
      car.laps++; car.start=tick; car.passed=0;
    }
    car.next=(i+1)%RC_GATES.length;
    return;
  }
}

export class RemoteRace {
  constructor(course) {
    this.cars=Array.from({length:carCount},(_,id)=>park(id,course));
    this.owners=new Map();
    this.times=new Map();
  }
  control(seat,action,id,course) {
    const p=seat?.player;
    if (!p || !course?.wash?.pool) return false;
    const car=this.owners.get(seat);
    if (action==='take') {
      const near=nearbyRemote(this.cars,p,course);
      if (car || !near || near.id!==id) return false;
      this.owners.set(seat,near);
      near.owner=p.seat;
      p.remote=near.id;
      near.best=this.times.get(seat)||0;
      return true;
    }
    if (!car || id!==p.remote || car.id!==id) return false;
    if (action==='drop') this.release(seat);
    else if (action==='drive' && p.alive && !p.rcDrive && !p.pole && !p.seaTicks) p.rcDrive=true;
    else if (action==='back') delete p.rcDrive;
    else return false;
    car.input=null;
    return true;
  }
  release(seat,leaving=false) {
    if (leaving) this.times.delete(seat);
    const car=this.owners.get(seat);
    if (!car) return;
    const p=seat.player;
    if (p && Number.isFinite(p.x+p.z)) {
      const a=(p.yaw||0)*Math.PI/180, x=p.x+Math.sin(a),z=p.z+Math.cos(a);
      const r=Math.hypot(x,z), scale=clamp(r,1.35,15.1)/(r||1);
      car.rx=x*scale; car.rz=r?z*scale:1.35;
      delete p.remote; delete p.rcDrive;
    }
    this.owners.delete(seat);
    Object.assign(car,{owner:-1,input:null,next:-1,start:0,passed:0,laps:0,last:0,best:0});
  }
  apply(seat,cmd,tick) {
    const car=this.owners.get(seat);
    if (car && seat.player.rcDrive) {
      car.input={fwd:cmd.fwd,right:cmd.right,buttons:cmd.buttons,
        jumpPressed:cmd.jumpPressed || car.input?.jumpPressed,until:tick+10};
    }
  }
  step(seats,tick,course,onLap) {
    for (const [seat,car] of this.owners) {
      const p=seat.player, left=seats[car.owner]!==seat;
      if (left || !p.alive || p.seaTicks || p.remote!==car.id || p.midlife || p.skyEntry || p.pole)
        this.release(seat,left);
    }
    for (const car of this.cars) {
      const seat=seats[car.owner], active=seat?.player.rcDrive;
      const input=active && car.input?.until>=tick ? car.input : null;
      const {x,z}=car, laps=car.laps;
      driveCar(car,input,course);
      if (input) input.jumpPressed=false;
      if (active) crossGate(car,x,z,tick);
      if (car.laps>laps) {
        this.times.set(seat,car.best);
        onLap?.(car.owner,car.last);
      }
    }
    for (let i=1;i<this.cars.length;i++) for (let j=0;j<i;j++) collide(this.cars[i],this.cars[j]);
  }
  snapshot() {
    let record;
    for (const [seat,time] of this.times)
      if (!record || record[1]>time) record=[seat.player.seat,time];
    return {cars:this.cars.map(packCar),...(record && {record})};
  }
}

// Quantized metres, radians and ticks. Never accept these rows from a client.
const cm=v=>Math.round(100*v);
export function packCar(c) {
  return [cm(c.x),cm(c.y),cm(c.z),Math.round(c.yaw*1000),cm(c.vx),cm(c.vy),cm(c.vz),cm(c.charge),
    (c.air?1:0)|(c.wet?2:0)|(c.boost?4:0)|(c.pipe?8:0),c.owner,cm(c.rx),cm(c.rz),c.cool,
    // Keep the lap slots in place if the remote is dropped during flight.
    ...(c.owner>=0 || c.pipe?[c.next,c.start,c.passed,c.laps,c.last,c.best]:[]),
    ...(c.pipe?[cm(c.pipe.r),cm(c.pipe.out),cm(c.pipe.along),cm(c.pipe.up)]:[])];
}
export function unpackCar(a,id) {
  return {id,x:a[0]/100,y:a[1]/100,z:a[2]/100,yaw:a[3]/1000,vx:a[4]/100,vy:a[5]/100,vz:a[6]/100,
    charge:a[7]/100,air:!!(a[8]&1),wet:!!(a[8]&2),boost:!!(a[8]&4),owner:a[9],rx:a[10]/100,rz:a[11]/100,
    cool:a[12],next:a[13]??-1,start:a[14]||0,passed:a[15]||0,laps:a[16]||0,last:a[17]||0,best:a[18]||0,
    ...(a[8]&8 && {pipe:{r:a[19]/100,out:a[20]/100,along:a[21]/100,up:a[22]/100}})};
}
