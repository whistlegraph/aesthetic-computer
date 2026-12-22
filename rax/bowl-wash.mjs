// The wave and drain are in the same deck coordinates as the skaters.
import { OCEAN_SURFACE } from './skin.mjs';
import { trampFloor, trampWater } from './tramp-bowl.mjs';
import { bowlHeight, bowlRings } from './skate-bowl.mjs';
import { fireColumn, waveFireMark } from './smoke.mjs';
import { FIRE_NORTH, seaPoint, FULL_AT, DRAIN_AT, DYE_AT, DYE_X, DYE_SIZE, SHIP_SEA, arrival, frontHeight, openWater, breaker, breakerRise, hullRadius, seaLevel, bowlLevel, bowlSurface, drainStrength, drainCurrent, drainSurface, drainShare, DRAIN_RADIUS, matOpening, washRadius, WASH_END } from './bowl-ship.mjs';
import { SprayCloud, sprayPeriod } from './spray-particles.mjs';
import { sprayRadius } from './bowl-paint.mjs';
import { BOWL_TRAMPOLINE } from './trampoline.mjs';
import { model, tint } from './paint.mjs';
import { WALK } from './bowl-walk.mjs';
import { impactDepth, incomingWave, oilWave, oilFront, poolBeat, swimSurface, SEA_PERIOD } from './bowl-ship.mjs';

const turn=2*Math.PI;
function smooth(t) {
  t=Math.max(0,Math.min(1,t));
  return t*t*(3-2*t);
}
const point=(a,r,h)=>[Math.sin(a)*r,h,Math.cos(a)*r];
const water=[0x104555,0x13586b,0x156d80,0x198392,0x2097a2,0x37b4b7,0x66cdd0,0x93ddd8,0xbfeee4,0xe7fff6];
const shade=t=>water[Math.max(0,Math.min(water.length-1,Math.floor(t)))];
// (The rings follow the drain, whatever the mat's width: evenly inside it, then close together across the funnel beyond its rim: bowl-ship.mjs drainSurface.)
const funnel=[.23,.53,.93,1.33,1.73,2.13,2.53].map(d=>DRAIN_RADIUS+d);
const court=[0,...[.1,.22,.36,.52,.68,.84].map(k=>k*DRAIN_RADIUS),DRAIN_RADIUS,...funnel,...[6,7.6,9].filter(r=>r>funnel.at(-1)+.3),...bowlRings(WALK.inner).slice(1),15,WALK.outer];
const heights=court.map(r=>r>WALK.inner?WALK.y:bowlHeight(r,0,WALK.inner));
// Each ring's level pool and how much of a lean reaches it, refilled every frame.
const profile=new Float64Array(court.length), share=new Float64Array(court.length);
export { WASH_END };

// A deterministic palette of CSS named colours. Keep the same dye for
// spectators, reconnects and recordings without transmitting any events.
export const poolInks = [
  ['DeepPink',0xff1493], ['Turquoise',0x40e0d0], ['DarkOrange',0xff8c00],
  ['BlueViolet',0x8a2be2], ['SpringGreen',0x00ff7f], ['Coral',0xff7f50],
  ['DodgerBlue',0x1e90ff], ['Gold',0xffd700], ['MediumOrchid',0xba55d3],
  ['Chartreuse',0x7fff00], ['Crimson',0xdc143c], ['DeepSkyBlue',0x00bfff],
];
export const poolInk = cycle => poolInks[((cycle % poolInks.length) + poolInks.length) % poolInks.length];
export const secondsLeft = age => Math.max(0, Math.ceil(DRAIN_AT - Math.max(FULL_AT, age)));

// Walk three eighths of a turn around the rim each wave. All cameras
// derive the pipe, spray and plume from the same room clock.
const ports=Array.from({length:8},(_,i)=>{
  const a=i*turn*3/8;
  return {x:Math.cos(a),z:Math.sin(a)};
});
export const dyePort = cycle => ports[(cycle%8+8)%8];

// Leave the last ink on the dry bowl. Change hue only after the new
// nozzle starts, then back off as the water drains.
export function poolShade({cycle,age}) {
  const previous=poolInk(cycle-1)[1], next=poolInk(cycle)[1];
  const k=smooth((age-DYE_AT)/3);
  const ink=[16,8,0].reduce((rgb,n)=>rgb | Math.round(((previous>>n)&255)*(1-k)+((next>>n)&255)*k)<<n,0);
  return {ink,opacity:.125*(1+k*(1-smooth((age-DRAIN_AT)/(WASH_END-DRAIN_AT))))};
}

// Seat a short nozzle in the steep inner bank, above the full waterline.
// The back of the mounting flange intersects the stone below the coping.
const mouth = [13.18, 3.29, 0];
export function paintDyePipe({quad,tri}, ink, cycle=0) {
  const port=dyePort(cycle);
  const [x,y] = mouth;
  const turnPoint=(x,y,z)=>[x*port.x-z*port.z,y,x*port.z+z*port.x];
  const center=turnPoint(...mouth);
  const ring = (a,dx,r) => turnPoint(x+dx,y+r*Math.sin(a),r*Math.cos(a));
  const profile = [[.39,.15],[.235,.15],[.235,.079],[.12,.079],[.12,.094],[.053,.094],[.053,.072],[0,.072],[0,.046]];
  for (let i=0;i<16;i++) {
    const a=turn*i/16,b=turn*(i+1)/16;
    const steel=[0x9caaba,0xe5edf2,0x8296a4,0x3c5365][Math.floor(i/4)];
    for(let j=1;j<profile.length;j++) {
      const v=(angle,k)=>ring(angle,...profile[k]);
      quad(v(a,j-1),v(b,j-1),v(b,j),v(a,j),j===5 || j===6 ? ink : j===2 ? 0x344253 : steel);
    }
    tri(center,ring(a,0,.046),ring(b,0,.046),0x152137);
  }
}

// Use the can's aerosol paths. Bake births once, then sample by wash age so
// a seek, a late join, or a second view sees the same specks in flight.
const nozzle = new SprayCloud();
const interval = sprayPeriod(1), spraySpan = 5000;
export const SPRAY_END = FULL_AT + (spraySpan+600)/1000;
let births;
function nozzleBirths() {
  let seed=73;
  const emitter=new SprayCloud(()=> (seed=seed*16807%2147483647)/2147483647);
  const distance=mouth[0]-DYE_X;
  const aim={x:DYE_X, y:bowlLevel(FULL_AT), z:0, water:true};
  const wind={x:0,y:0,z:0};
  const radius=sprayRadius(distance)*1.65;
  for(let ms=0;ms<=spraySpan;ms+=50) {
    const tip={...aim, z:.29*Math.sin(ms*.007), x:DYE_X+.17*Math.sin(ms*.015)};
    emitter.emit(ms,'pool',mouth,tip,radius,{},wind,WALK.inner);
  }
  return emitter.grains.filter(g=>g.born>=0);
}

export function paintJet({box}, age, ink, cycle=0) {
  const ms=(age-FULL_AT)*1000;
  if (ms<0 || age>SPRAY_END) return;
  births ??= nozzleBirths();
  const first=Math.max(0,Math.floor((ms-600)/interval));
  nozzle.grains=births.slice(first,Math.floor(ms/interval)+1);
  const port=dyePort(cycle), side=tint(ink,.76), top=tint(ink,1.26);
  nozzle.draw(ms,WALK.inner,(x,y,z,w)=>{
    const size=w*1.45;
    box(x*port.x-z*port.z,y,x*port.z+z*port.x,size,size,size,ink,side,top);
  });
}

// Coarse deck-space concentration for splash births and the CPU renderer.
// The fragment pass adds finer turbulence and overspray at this front.
function pipeInk(wash,x,z,base) {
  const t=wash.age-DYE_AT;
  if (!(t>0) || wash.age>=WASH_END) return base;
  const r=Math.hypot(x,z), spin=Math.max(wash.age-DRAIN_AT,0)*9/(3+r*r);
  const port=dyePort(wash.cycle);
  const u=Math.cos(spin)*x+Math.sin(spin)*z-DYE_X*port.x;
  const v=Math.cos(spin)*z-Math.sin(spin)*x-DYE_X*port.z;
  const k=.88*smooth(t/.35)*smooth((t*1.55-Math.hypot(u,v)+1)/2)*smooth((WASH_END-wash.age)/5);
  const color=poolInk(wash.cycle)[1];
  const channel=n=>Math.round(((base>>n)&255)*(1-k)+((color>>n)&255)*k);
  return (channel(16)<<16)|(channel(8)<<8)|channel(0);
}

// The closed iris counts down in thirty sectors. Digits face the first seat.
// Each second flashes on the beep and dims as it runs out (2026-12-19,
// @jeffrey: "can the segmeents of numebrs flash in accordance witht hat second
// to show progress"): the lit segments of both digits, and the one sector that
// second is spending. Four steps a second, so the cover is rebuilt four times.
const FLASH=[.12,.36,.66];
export function clockFlash(age) {
  const tick=poolBeat(age);
  if (!tick) return 3; // (before the count and at its end the face is steady)
  const step=FLASH.findIndex(edge=>tick.beat<edge);
  return step<0 ? 1 : 4-step;
}
const blend=(from,to,k)=>[16,8,0].reduce((rgb,n)=>rgb | Math.round(((from>>n)&255)*(1-k)+((to>>n)&255)*k)<<n,0);
const OFF=0x263342, GHOST=0x121f2c;
// The clock's speaker: a round grille in the face under the digits, on the
// reader's side. Its holes light with each beep (sfx.mjs poolClock).
const SPEAKER={z:-.385,r:.1};
function paintClockSpeaker({quad,tri}, lit) {
  const {z:cz,r}=SPEAKER, at=(a,d,h)=>[Math.sin(a)*d,h,cz+Math.cos(a)*d];
  for (let i=0;i<12;i++) {
    const a=i*turn/12, b=a+turn/12;
    tri([0,.03,cz],at(a,r,.03),at(b,r,.03),0x05090f);
    quad(at(a,r,.031),at(b,r,.031),at(b,r+.014,.031),at(a,r+.014,.031),0x3a4c5e);
  }
  const hole=(x,z,size)=>quad([x-size,.033,z-size],[x+size,.033,z-size],[x+size,.033,z+size],[x-size,.033,z+size],lit);
  hole(0,cz,.017);
  for (let i=0;i<6;i++) hole(Math.sin(i*turn/6)*.058,cz+Math.cos(i*turn/6)*.058,.013);
}
export function paintPoolClock({quad,tri}, age, ink) {
  if (matOpening(age)>0) return;
  const left=secondsLeft(age), light=left<=5?0xffbc35:0xfffdef;
  const flash=clockFlash(age), glow=blend(OFF,light,[.6,.74,.88,1][flash-1]);
  const counting=!!poolBeat(age);
  for (let i=0;i<30;i++) {
    const a=i*turn/30,b=a+turn/36;
    tri([0,.026,0],point(a,.38,.026),point(a+turn/30,.38,.026),0x091420);
    // The sector this second is spending goes out step by step.
    const spending=counting && i===left-1;
    quad(point(a,.52,.029),point(b,.52,.029),point(b,.64,.029),point(a,.64,.029),
      spending ? blend(OFF,0xffffff,flash/4) : i<left?(i%5===0?light:ink):OFF);
  }
  const masks=[63,6,91,79,102,109,125,7,127,111];
  const bars=[[0,2,1,0],[1,1,0,1],[1,-1,0,1],[0,-2,1,0],[-1,-1,0,1],[-1,1,0,1],[0,0,1,0]];
  for (const [i,digit] of [Math.floor(left/10),left%10].entries()) {
    for (const [j,[x,z,w,d]] of bars.entries()) {
      const on=masks[digit] & (1<<j);
      const pos=(u,v,grow=0)=>[(.5-i)*.28-.085*x+u*(.067*w+.016+grow),on?.034:.032,.086*z+v*(.067*d+.016+grow)];
      // On the beep a lit bar is white with the ink round it, then its own colour dimming.
      if (on && flash===4 && counting) {
        const halo=(u,v)=>{ const [px,,pz]=pos(u,v,.012); return [px,.033,pz]; };
        quad(halo(-1,-1),halo(1,-1),halo(1,1),halo(-1,1),ink);
      }
      quad(pos(-1,-1),pos(1,-1),pos(1,1),pos(-1,1),on ? (flash===4 && counting ? 0xffffff : glow) : GHOST);
    }
  }
  paintClockSpeaker({quad,tri}, !counting ? 0x4a5d70 : flash===4 ? 0xffffff : flash===3 ? light : 0x4a5d70);
}

// Premultiplied pigment and concentration on a one-metre deck grid.
export class BowlDye {
  constructor() {
    this.grid = new Map();
    this.at = null;
    this.painted = false;
    this.width = this.height = DYE_SIZE;
    this.pixels = new Uint8Array(DYE_SIZE*DYE_SIZE*4);
  }
  add(grid, x, z, pigment, weight) {
    const key = x + 64*z;
    let cell = grid.get(key);
    if (!cell) grid.set(key, cell = [0,0,0,0,x,z]);
    for (let i=0;i<4;i++) cell[i] += pigment[i]*weight;
  }
  spray(start, tip, ink, age, dose) {
    const level = bowlLevel(age);
    if (!dose || level <= .05) return;
    const dy = tip.y-start[1];
    const t = start[1] <= level ? 0 : dy < 0 ? (level-start[1])/dy : Infinity;
    if (t>1) return;
    const x=start[0]+t*(tip.x-start[0]), z=start[2]+t*(tip.z-start[2]);
    if (Math.hypot(x,z)>=WALK.inner || bowlHeight(x,z,WALK.inner)>=level) return;
    // Split a moving stream continuously across cell boundaries.
    const pigment=[(ink>>16)&255,(ink>>8)&255,ink&255,1];
    for (let i=Math.floor(x);i<=Math.ceil(x);i++) for (let j=Math.floor(z);j<=Math.ceil(z);j++)
      this.add(this.grid,i,j,pigment,dose*(1-Math.abs(x-i))*(1-Math.abs(z-j)));
  }
  advance(now, wash) {
    const age = wash.age ?? wash;
    if (this.at===null || now<this.at || now-this.at>3000 || bowlLevel(age)<=.05) {
      this.grid.clear();
      this.at=now;
    }
    // Advance at the sheet's cadence. Preserve the per-second rates of
    // diffusion, flow and evaporation across low or high refresh rates.
    const step=1000/30, dt=step/1000, rate=dt/.15;
    const spread=.07*rate, retain=.95**rate;
    while (now-this.at>=step) {
      this.at+=step;
      if (!this.grid.size) continue;
      const next=new Map();
      for (const cell of this.grid.values()) {
        const [,,,,x,z]=cell;
        if (cell[3]<.002 || !Number.isFinite(bowlSurface(wash,x,z))) continue;
        const flow=drainCurrent(wash,x,z);
        const dx=Math.tanh(flow?.x || 0)*dt, dz=Math.tanh(flow?.z || 0)*dt;
        this.add(next,x,z,cell,retain-4*spread-Math.abs(dx)-Math.abs(dz));
        this.add(next,x+1,z,cell,spread+Math.max(0,dx));
        this.add(next,x-1,z,cell,spread+Math.max(0,-dx));
        this.add(next,x,z+1,cell,spread+Math.max(0,dz));
        this.add(next,x,z-1,cell,spread+Math.max(0,-dz));
      }
      this.grid=next;
    }
  }
  // A transparent upload after the last drop clears the layer for the next wave.
  picture(wash,swimming=false) {
    this.painted = this.grid.size > 0 || !!wash;
    this.pixels.fill(0);
    // A spare border texel selects clear swimming water in both GPU lenses.
    if (swimming) this.pixels.set([255,0,0,255],28);
    for (const [r,g,b,m,x,z] of this.grid.values()) {
      if (m<=0) continue;
      const at=4*((z+DYE_SIZE/2)*DYE_SIZE+x+DYE_SIZE/2);
      const alpha=1-Math.exp(-m), scale=alpha/m;
      this.pixels[at]=Math.round(r*scale);
      this.pixels[at+1]=Math.round(g*scale);
      this.pixels[at+2]=Math.round(b*scale);
      this.pixels[at+3]=Math.round(255*alpha);
    }
    // These two corner texels lie outside the circular pool, even
    // including the bilinear filter footprint. Encode seconds as Q8.8.
    if (wash) {
      const color=poolInk(wash.cycle)[1], clock=Math.floor(wash.age*256);
      // Corner texels outside the pool keep the last three washes on the
      // stone. Derive them from the room clock so a late join sees the same rings.
      const drain = Math.round(255*smooth((wash.age-DRAIN_AT)/(WASH_END-DRAIN_AT)));
      this.pixels.set([color>>16, color>>8, color, 255, clock>>8, clock, drain, 255]);
      // The seventh border texel carries the nozzle direction as signed bytes.
      const port=dyePort(wash.cycle);
      this.pixels.set([128+Math.round(port.x*127),128+Math.round(port.z*127),0,255],24);
      for (let i=0; i<4; i++) {
        const cycle=wash.cycle-i, rgb=poolInk(cycle)[1];
        this.pixels.set([rgb>>16,rgb>>8,rgb,(cycle*97)&255],4*(2+i));
      }
    }
    return this;
  }
  pigment(wash,x,y,z) {
    if (!wash || !(y>0) || !Number.isFinite(bowlSurface(wash,x,z))) return 0;
    const ink=pipeInk(wash,x,z,0);
    return this.grid.size ? this.shade(x,z,ink) : ink;
  }
  shade(x,z,ink) {
    let r=0,g=0,b=0,a=0;
    for (let i=Math.floor(x);i<=Math.ceil(x);i++) for (let j=Math.floor(z);j<=Math.ceil(z);j++) {
      const c=this.grid.get(i+64*j);
      if (!c || !c[3]) continue;
      const w=(1-Math.abs(x-i))*(1-Math.abs(z-j))*(1-Math.exp(-c[3]));
      a+=w;
      r+=c[0]*w/c[3]; g+=c[1]*w/c[3]; b+=c[2]*w/c[3];
    }
    const channel=(shift,v)=>Math.round(((ink>>shift)&255)*(1-a)+v);
    return (channel(16,r)<<16)|(channel(8,g)<<8)|channel(0,b);
  }
}

// One segment per second, just outside the drain slots. Cache only the
// current mesh so the countdown does not allocate geometry every frame.
let ringSeconds, ringMesh;
export function trampRing(left) {
  const lit = Math.ceil(left);
  if (lit === ringSeconds) return ringMesh;
  ringSeconds = lit;
  const inner = BOWL_TRAMPOLINE.half + BOWL_TRAMPOLINE.ring + .055;
  const outer = inner + .18;
  ringMesh = model(({quad}) => {
    // Dark edging keeps the lit arc distinct from the sunlit stone.
    for (let i=0; i<64; i++) {
      const a = i*turn/64, b = (i+1)*turn/64;
      quad(point(a,inner-.04,.006),point(a,outer+.04,.006),
        point(b,outer+.04,.006),point(b,inner-.04,.006),0x0a1520);
    }
    for (let i=0; i<SEA_PERIOD; i++) {
      const a = i*turn/SEA_PERIOD, b = (i+.94)*turn/SEA_PERIOD;
      const ink = i >= lit ? 0x172a38 : lit <= 5 ? 0xffbc35 : i === lit-1 ? 0xffffff : 0x65ffda;
      quad(point(a,inner,.012),point(a,outer,.012),point(b,outer,.012),point(b,inner,.012),ink);
    }
  });
  return ringMesh;
}

// Twelve curved shutter blades retract into the rim at the drain bell.
// Only the opening animation and changes to the clock require a new mesh.
let coverKey, cover;
export function poolCover(age, ink) {
  const open = matOpening(age);
  if (open === 1) return null;
  const key = [Math.ceil(open*90),secondsLeft(age),clockFlash(age),ink].join('/');
  if (coverKey === key) return cover;
  coverKey = key;
  const radius = BOWL_TRAMPOLINE.half;
  cover = model(({quad,tri}) => {
    const at = (i,j) => {
      const r = open + (1-open)*j/4;
      return point(i*turn/48 + .72*(1-r) + .36*open, radius*r, .019);
    };
    for (let i=0;i<48;i++) {
      for (let j=0;j<4;j++)
        quad(at(i,j),at(i,j+1),at(i+1,j+1),at(i+1,j),
          i%4===0 ? 0x152e40 : (i>>2)%2 ? 0x1d384a : 0x223e50);
      if (open) {
        const a = i*turn/48 + .72 - .36*open, b = a+turn/48;
        const r = radius*open, outer = Math.min(radius,r+.038);
        quad(point(a,r,.021),point(a,outer,.021),point(b,outer,.021),point(b,r,.021),ink);
      }
    }
    if (!open) {
      const scale = ([x,y,z]) => [x*2.45,y,z*2.45];
      paintPoolClock({
        quad:(a,b,c,d,color)=>quad(scale(a),scale(b),scale(c),scale(d),color),
        tri:(a,b,c,color)=>tri(scale(a),scale(b),scale(c),color),
      },age,ink);
    }
  });
  return cover;
}

// Use radial tangents to light the steep face and the run-up on the bank.
// The moving texture follows the water up the face and over the rail.
function surfaceRow(row,angle,course) {
  const a=angle+course.spin*Math.PI/180, u=Math.sin(a), v=Math.cos(a);
  const dx=.5*Math.sin(angle), dz=.5*Math.cos(angle);
  for(let i=0;i<row.length;i++) {
    const {p,foam}=row[i], before=row[Math.max(0,i-1)].p, after=row[Math.min(row.length-1,i+1)].p;
    const width=Math.hypot(after[0]-before[0],after[2]-before[2]);
    const slope=(after[1]-before[1])/Math.max(.05,width);
    const r=Math.hypot(p[0],p[2]);
    row[i].field=[.5+slope*dx,.5+slope*dz,Math.min(1,Math.max(0,foam))];
    row[i].uv=[u*r+course.ripples[0],v*r+course.ripples[1]+p[1]*.63];
  }
}
function strip(quad,prev,row) {
  if(!prev) return;
  for(let i=1;i<row.length;i++) {
    const a=prev[i-1],b=prev[i],c=row[i],d=row[i-1];
    if(a.dry && b.dry && c.dry && d.dry) continue;
    if(a.field) quad(a.p,b.p,c.p,d.p,[a.field,b.field,c.field,d.field],
      {texture:OCEAN_SURFACE,uv:[a.uv,b.uv,c.uv,d.uv]});
    else quad(a.p,b.p,c.p,d.p,[a.ink,b.ink,c.ink,d.ink]);
  }
}

// White water rises at the waterline and blows aft. Sample the same
// steepness as oceanGrid for the scattered patches farther offshore.
export function seaMist(course,emit) {
  const t=course.wash.age, bow=-course.spin*Math.PI/180, sample={};
  for(let i=0;i<176;i++) {
    const rim=i<64, a=i*2.399963+bow, u=Math.sin(a), v=Math.cos(a);
    const r=rim?15:18+36*((i*.75487766)%1);
    const y=openWater(course,r*u,r*v,sample);
    const head=y-seaLevel(course,r*u,r*v);
    const power=rim?smooth(.32+.39*head+.13*Math.cos(a-bow)):smooth((sample.crest-.15)/.15);
    if(power<.045) continue;
    const age=(t*.5+i*.618034)%1, lift=Math.sin(age*Math.PI);
    const radius=rim?hullRadius(y)+.55+age*(1.2+power):r;
    const x=u*radius-1.6*age*Math.sin(bow), z=v*radius-1.6*age*Math.cos(bow);
    const surface=openWater(course,x,z);
    emit(x,surface+.08+lift*(.16+.54*power),z,1.6+age*3+power,i+age*.6,lift*power);
    if(power>.46) {
      const flight=(age*3)%1, arc=4*flight*(1-flight);
      emit(x+v*flight,surface+.12+arc*power,z-u*flight,
        .28+.88*flight,i-flight,arc*power*1.6);
    }
  }
}

// Keep a splash on the lens after the viewer leaves the spray. Reset on
// scene changes and camera cuts so a replay cannot wet another camera.
export function sprayLens() {
  let last=-Infinity, start, strength=0, previous;
  return (course,eye,seconds,waterLevel)=>{
    if(!course) { strength=0; previous=null; return; }
    const {x,y,z}=eye, r=Math.hypot(x,z);
    if(seconds<last || seconds-last>6 || (previous && Math.hypot(x-previous.x,y-previous.y,z-previous.z)>5)) strength=0;
    last=seconds;
    previous={x,y,z};
    let hit=0;
    if(r<=WALK.outer) {
      const {angle}=course.wash, along=z*Math.cos(angle)+x*Math.sin(angle);
      const age=course.wash.age-arrival(along);
      const h=r>WALK.inner?WALK.y:bowlHeight(x,z,WALK.inner);
      hit=smooth((age-.08)/.25)*smooth((1.25-age)/.64)*smooth((3.2+2*smooth(along/16)-y+h)/1.8);
    } else {
      const gap=y-waterLevel;
      hit=smooth((.92-gap)/1.05);
      if(gap<0) {
        strength=1;
        start=seconds;
        return;
      }
    }
    if(hit>.08 && (!strength || seconds-start>4.6 || hit>strength+.32)) {
      start=seconds;
      strength=hit;
    }
    const age=seconds-start;
    if(!strength || age>6) return;
    strength=Math.max(strength,hit);
    return [age,strength,Math.floor(start*3)%971];
  };
}

// Mist from the rushing front stays close to the surface as it crosses
// the banks. Short bright bursts sit inside a broader, slower veil.
export function washMist(course,emit) {
  const t=course.wash.age, front=course.wash.angle;
  if(t<4.55 || t>13) return;
  const c=Math.cos(front), s=Math.sin(front);
  for(let i=0;i<136;i++) {
    const age=(t*.5+i*.75487766)%1, burst=i%3===0;
    const x=15*Math.sin(17.3*i)+age*.74;
    const z=WALK.outer-(t-4.97)*6.1+age*(burst?3:7)+Math.sin(i*34.1);
    const r=Math.hypot(x,z);
    if(r>WALK.outer) continue;
    const u=c*x+s*z, v=c*z-s*x, h=r>WALK.inner?WALK.y:bowlHeight(u,v,WALK.inner);
    const alpha=smooth(age/.15)*smooth((1-age)/.65)*smooth((WALK.outer-r)/1.5);
    emit(u,h+.62+age*(1.3+.65*Math.cos(i*7)),v,
      burst ? .4+1.4*age : 1.9+4.4*age,i+age,alpha*(burst?1.65:.84));
  }
}

// Wind shears spray from the moving lip. At the rail the plumes
// continue into the bowl as the crest breaks against the hull.
export function spindrift(course,emit) {
  const t=course.wash.age, front=course.wash.angle;
  if(t<1 || t>7.5) return;
  for(let i=0;i<128;i++) {
    const age=(t+i*.618034)%1.25, launch=t-age;
    const a=1.27*Math.sin(17.31*i), wave=breaker(launch,a);
    if(wave.height<2 || wave.crest<WALK.outer-6) continue;
    const x=Math.sin(front+a), z=Math.cos(front+a), lip=Math.max(WALK.outer,wave.crest);
    const level=openWater(course,lip*x,lip*z)+breakerRise(wave,lip);
    const r=lip-age*(6+2*Math.sin(7*i));
    const y=level+age*(3.4+2*Math.cos(15*i))-4.9*age*age;
    const strength=smooth(age/.18)*smooth((1.25-age)/.85)*smooth(wave.height/9);
    emit(x*r,y,z*r,.9+2.9*age,i+age,strength);
  }
}

// The oil is a separate translucent mesh. Draw it after the water so the
// sun, fog and the Canvas pool's opacity never dim the flame. Each cross
// section has a hot ridge with a tongue above it and light on both slopes.
export function waveFire(course) {
  const {age:t, angle:front, cycle}=incomingWave(course.wash);
  if (course.wash.pool || !oilWave(cycle) || t>=11) return null;
  const marker=waveFireMark(t);
  // The widest crest has 112 spans and the court has 64. Three quads
  // per span, each drawn as two triangles of six floats per vertex.
  const data=new Float32Array(((t<8 ? 112 : 0)+(t>=4.97 ? 64 : 0))*3*36);
  const lights=[];
  let count=0, prev, start;
  function face(row,j,k) {
    for (const vertex of [prev[j],row[j],row[k],prev[j],row[k],prev[k]]) {
      data.set(vertex,count);
      count+=6;
    }
  }
  function section(i,x,y,z,a,w,h) {
    const sn=Math.sin(a), cs=Math.cos(a);
    const p=(d,dy,v)=>[x+sn*d,y+dy,z+cs*d,marker,.5+i/128,v];
    const lean=w*(.21*Math.sin(1.8*i+3*t)+.11*Math.sin(4.9*i-7*t));
    const foot=p(0,0,0), tip=p(lean,h*(1+.1*Math.sin(2.3*i+5*t)),1);
    const row=[p(-w,-.17*h,-1),foot,p(w,-.17*h,-1),tip];
    if (prev) {
      face(row,0,1);
      face(row,1,2);
      face(row,1,3);
    }
    // A few depth-tested strokes let the heat spill beyond the flame.
    if (!prev || i%4===0) {
      const point=[x,y+h*.16,z];
      if (prev) lights.push([start,point,h*.87]);
      start=point;
    }
    prev=row;
  }
  if (t<8) for (let i=-56;i<=56;i++) {
    const a=i/56*1.48, angle=front+a, {crest,height}=breaker(t,a);
    if (height<=2 || crest<=WALK.outer) { prev=null; continue; }
    const x=Math.sin(angle)*crest, z=Math.cos(angle)*crest;
    section(i,x,openWater(course,x,z)+height-.32,z,angle,Math.min(2.5,crest*.028),height*.48);
  }
  if (t>=4.97) {
    prev=null;
    const s=Math.sin(front), c=Math.cos(front), along=oilFront(t), level=bowlLevel(t);
    for (let i=-32;i<=32;i++) {
      const x=i*.52, r=Math.hypot(x,along);
      if (r>WALK.outer) continue;
      const u=c*x+s*along,v=c*along-s*x;
      const bed=r>WALK.inner?WALK.y:bowlHeight(u,v,WALK.inner);
      section(i,u,frontHeight(t,along,bed,level)+.06,v,front,.85,1.55+.15*Math.sin(i*1.4+t*4));
    }
  }
  return count ? {mesh:data.slice(0,count),lights} : null;
}

export function paintWash({quad,tri},course,shaded=false,dye=null,wake=null) {
  const {pool}=course.wash;
  const {age:approach, angle:bearing, cycle}=incomingWave(course.wash);
  if(!pool && approach>=WASH_END && !course.surge) return;
  const burning=!pool && oilWave(cycle);
  // Steepen the approaching face as it reaches the rim. Its base disappears
  // below the sea plane on both sides. Whitecaps follow the broken ridge.
  if(approach<8) {
    const t=approach, front=bearing;
    let prev;
    for(let i=-56;i<=56;i++) {
      const a=i/56*1.48, angle=front+a, x=Math.sin(angle),z=Math.cos(angle);
      const wave=breaker(t,a), {crest,height}=wave;
      const row=[];
      for(const d of [-9,-6,-4,-2.5,-1.2,-.5,0,.65,1.7,3,5,8,12,17,23]) {
        const r=Math.max(WALK.outer-.12,crest+d);
        const delta=r-crest, rise=breakerRise(wave,r);
        const f=height ? (rise+.4)/height : 0, froth=Math.sin(27*a+4*d-5*t)+Math.sin(11*a+2*t);
        const y=trampWater(x*r,z*r,trampFloor(course),openWater(course,x*r,z*r)+rise);
        const ink=shade(1.1+4.4*f+.42*froth+(Math.abs(delta)<.9+.5*froth?3.8:0));
        const foam=smooth(height/5)*(.2*f+.12*froth*f+.78*Math.exp(-delta*delta/2.4));
        row.push({p:[x*r,y,z*r],ink,foam});
      }
      if(shaded) surfaceRow(row,angle,course);
      strip(quad,prev,row); prev=row;
    }
  }
  const t=pool ? course.wash.age : approach, front=pool ? course.wash.angle : bearing;
  if(t<4 || pool?.dry) return;
  // Run down the near bank, across the court and up the opposite wall.
  // As the head falls the banks empty first, leaving a shrinking vortex.
  const level=bowlLevel(t);
  const remaining=pool ? 1 : Math.max(0,Math.min(1,(WASH_END-t)/8));
  const radius=pool ? Infinity : washRadius(t), flow=drainStrength(t);
  // The pool leans with the world's gravity (bowl-ship.mjs poolSlope), so
  // each spoke has its own waterline: high on the low bank, dry on the high.
  const slope=course.wash.slope, leanX=slope ? slope[0] : 0, leanZ=slope ? slope[1] : 0;
  if (!pool) for(let j=0;j<court.length;j++) {
    profile[j]=drainSurface(t,court[j]);
    share[j]=court[j]<=WALK.inner ? drainShare(t,court[j]) : 0;
  }

  let prev;
  for(let i=0;i<=96;i++) {
    const a=turn*i/96, angle=a+front, x=Math.sin(angle),z=Math.cos(angle);
    const row=[];
    for(let j=0;j<court.length;j++) {
      const r=court[j],h=heights[j],u=x*r,v=z*r;
      const ripples=Math.sin(1.3*u+v+4*t)+Math.sin(1.7*v-u-3*t+.9*Math.cos(v+.6*t));
      if(!pool && course.surge) {
        const depth=impactDepth(course.surge,u,v);
        const foam=smooth(depth/.95)*(.76+.12*ripples);
        const y=depth ? h+depth : h-.04;
        row.push({p:[u,y,v],ink:shade(2+7*foam),foam,dry:!depth});
        continue;
      }
      const along=r*Math.cos(a), age=t-arrival(along);
      const edge=t<13 ? Math.exp(-((age-.42)**2)/.13) : 0;
      const retreat=smooth((radius+.5-r)/.65);
      const lean=(leanX*u+leanZ*v)*share[j];
      // Once the crest has passed, the banks emerge where the actual
      // waterline meets the stone. Cap small waves in the last thin film.
      const surface=pool ? swimSurface(course.wash,u,v,r,h) :
        t<13 ? frontHeight(t,along,h,level+lean) : profile[j]+lean;
      const chop=Math.min(.012*remaining,Math.max(0,surface-h)*.18)*ripples;
      const wave=wake && surface>h ? Math.max(-.22,Math.min(.22,wake.sample(u,v))) : 0;
      const y=(surface+chop+wave*Math.min(1,(surface-h)*4))*retreat+(h-.04)*(1-retreat);
      // Foam streaks turn with the current and wind tighter at the inlet.
      const lip=r-DRAIN_RADIUS;
      const froth=flow && lip>=0 && lip<3
        ? flow*(1-lip/3)*(.9+.24*ripples+2.6*Math.max(0,Math.cos(6*angle+5*lip+4*t))**6) : 0;
      const spill=pool && surface>h ? smooth((r-12.45)/1.5)*smooth((surface-WALK.y)/.09) : 0;
      const foam=4.7*edge+.32*ripples+1.55*froth+Math.abs(wave)*13+
        spill*(3.1+1.6*Math.sin(5*r-11*t+Math.sin(17*angle))+.75*ripples);
      let base=shade((pool?4.45:3.7)+foam);
      if (!pool && !shaded && y>h && t>DYE_AT) base=pipeInk(course.wash,u,v,base);
      const ink=!shaded && y>h && dye ? dye.shade(u,v,base) : base;
      row.push({p:[u,y,v],ink,foam:.12+.14*foam,dry:y<=h});
    }
    // Continue only the overflowing arc, from the marble out to sea.
    // Gravity bends the sheet away from the heeling hull as it falls.
    if (pool && t>=FULL_AT) {
      const rim=row.at(-1), depth=Math.max(0,rim.p[1]-WALK.y);
      const force=smooth(depth/.08), speed=1.35+4*depth+2*pool.heel;
      for (const dt of [.08,.18,.34,.55,.82,1.16,1.58,2.08]) {
        const fall=4.905*dt*dt;
        const r=WALK.outer+speed*dt;
        const u=r*x-course.up[0]*fall,v=r*z-course.up[2]*fall;
        const foam=.6+.25*Math.sin(47*angle+7*(t-dt))+.13*Math.sin(81*angle-11*t);
        const y=WALK.y+depth+force*.1*dt*foam-course.up[1]*fall;
        row.push({p:[u,y,v],dry:rim.dry,foam,ink:shade(3.6+5*foam)});
      }
    }
    if(shaded) {
      surfaceRow(row,angle,course);
      if (pool && t>=13) {
        // The radial derivative alone would leave spokes in a tilted plane.
        const across=leanX*z-leanZ*x;
        for (let j=0;j<court.length && court[j]<WALK.inner;j++) {
          row[j].field[0]+=.5*z*across;
          row[j].field[1]-=.5*x*across;
        }
      }
    }
    strip(quad,prev,row); prev=row;
  }
  // Small broken wave crests move with the surface. A light fringe hugs
  // the wet edge even on a dark crossing with no sun to reflect.
  if (pool && t>9) {
    for(let i=0;i<246;i++) {
      const age=(t*.54+i*.618)%1, pulse=Math.sin(Math.PI*age);
      if (pulse<.1) continue;
      const a=i*2.39996, s=Math.sin(a), c=Math.cos(a);
      const r=Math.sqrt((i*.42739)%1)*13.5;
      const x=r*s+(age-.5)*pool.ux,z=r*c+(age-.5)*pool.uz;
      const y=bowlSurface(course.wash,x,z);
      if (!Number.isFinite(y)) continue;
      const dx=(.06+.29*pulse)*Math.cos(i*1.45), dz=(.045+.11*pulse)*Math.sin(i*1.45);
      const dy=leanX*dx+leanZ*dz, h=y+.029+.009*Math.sin(t*6+2*i);
      const d=.038*pulse;
      quad([x-dx,h-dy,z-dz],[x-.04,h+.012,z+d],[x+dx,h+dy,z+dz],[x+.04,h,z-d],
        shade(5.6+2.8*pulse));
    }
    let previous;
    for(let i=0;i<=132;i++) {
      const a=i*turn/132,s=Math.sin(a),c=Math.cos(a);
      let low=10.26,high=13.68;
      if (!Number.isFinite(bowlSurface(course.wash,s*low,c*low)) ||
          Number.isFinite(bowlSurface(course.wash,s*high,c*high))) {previous=null;continue;}
      for(let j=0;j<7;j++) {
        const r=(low+high)/2;
        if (Number.isFinite(bowlSurface(course.wash,s*r,c*r))) low=r;
        else high=r;
      }
      const y=bowlSurface(course.wash,s*low,c*low)+.032;
      const w=.06+.09*(1+Math.cos(23*a+t*3.7));
      const edge=point(a,low,y), inside=point(a,low-w,y-w*(leanX*s+leanZ*c));
      if (previous) quad(previous.edge,edge,inside,previous.inside,shade(6.8+.92*Math.sin(31*a+t*4)));
      previous={edge,inside};
    }
  }
  // Lace on the advancing front. Each fleck runs with the water rather
  // than staying attached to a particular stone.
  if(!burning && t<11) for(let i=0;i<245;i++) {
    const x=16*Math.sin(i*17.34), z=WALK.outer-(t-5)*6.1+.72*Math.cos(i*31+t*2);
    const r=Math.hypot(x,z);
    if(r>WALK.outer) continue;
    const a=front+Math.atan2(x,z), p=point(a,r,0);
    const h=r>WALK.inner?WALK.y:bowlHeight(p[0],p[2],WALK.inner);
    const y=h+.91+.28*Math.sin(i*21+t*3)+2.5*Math.exp(-((t-5.55)**2)/1.7)*Math.max(0,z/WALK.outer)**3;
    const w=.05+.15*Math.cos(i*3.85)**2, c=Math.cos(front), s=Math.sin(front);
    quad([p[0]-w*c,y,p[2]+w*s],[p[0],y+.055,p[2]+.04],[p[0]+w*c,y,p[2]-w*s],
      [p[0],y-.025,p[2]-.04],i%4?0xc9fff2:0xffffff);
  }
  // Spray leaves the crest in ballistic arcs and falls back into the bowl.
  if(t<8) for(let i=0;i<156;i++) {
    const age=(t+i*.618)%1.2, start=t-age;
    if(start<4.65 || start>6.6) continue;
    const a=Math.sin(37*i)*.78, r=WALK.outer-age*(4+2*Math.cos(i*17));
    const y=WALK.y+1+age*(4+2*Math.sin(i*13))-5*age*age-2*a*a;
    const p=point(a+front,r,y), w=.025+.06*Math.cos(i*9)**2;
    tri([p[0]-w,y,p[2]],[p[0],y+w*2,p[2]+w],[p[0]+w,y,p[2]-w],0xd6fff5);
  }
}

// Draw the far side first. Each column includes its own hot base and the
// cooling plume downwind. Keep the feet fixed in sea space as the bowl turns.
const fires = [[-18,495,89,7.3], [18,490,76,17.8], [0,FIRE_NORTH,125,0]];
export function drawWaterFire(draw, course, seconds, daylight = 1, eye) {
  const {spin, pitch, roll} = course;
  const yaw = -spin*Math.PI/180;
  for (const [east,north,height,phase] of fires) {
    const {x,y,z}=seaPoint(course,east,north);
    const size = height*(1+.012*Math.sin(seconds*1.8+phase));
    const near=eye && Math.hypot(x-eye.x,y-eye.y,z-eye.z)<110;
    draw(fireColumn(seconds+phase,daylight,near), x,y,z, yaw, pitch, size, roll, false);
  }
}
