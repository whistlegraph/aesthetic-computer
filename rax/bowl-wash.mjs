// The wave and drain are in the same deck coordinates as the skaters.
import { OCEAN_SURFACE } from './skin.mjs';
import { bowlHeight, bowlRings } from './skate-bowl.mjs';
import { screen } from './project.mjs';
import { model } from './paint.mjs';
import { DYE_SIZE, SHIP_SEA, openWater, breaker, breakerRise, hullRadius, seaLevel, bowlLevel, drainStrength, drainCurrent, drainSurface, washRadius, WASH_END } from './bowl-ship.mjs';
import { WALK } from './bowl-walk.mjs';

const turn=2*Math.PI;
function smooth(t) {
  t=Math.max(0,Math.min(1,t));
  return t*t*(3-2*t);
}
const point=(a,r,h)=>[Math.sin(a)*r,h,Math.cos(a)*r];
const water=[0x104555,0x13586b,0x156d80,0x198392,0x2097a2,0x37b4b7,0x66cdd0,0x93ddd8,0xbfeee4,0xe7fff6];
const shade=t=>water[Math.max(0,Math.min(water.length-1,Math.floor(t)))];
const court=[0,.28,.65,1.15,1.9,3,4.4,6,7.6,9,...bowlRings(WALK.inner).slice(1),15,WALK.outer];
const heights=court.map(r=>r>WALK.inner?WALK.y:bowlHeight(r,0,WALK.inner));
export { WASH_END };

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
  advance(now, age) {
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
        if (cell[3]<.002 || Math.hypot(x,z)>=washRadius(age) || bowlHeight(x,z,WALK.inner)>=bowlLevel(age)) continue;
        const flow=drainCurrent(age,x,z);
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
  picture() {
    this.painted = this.grid.size > 0;
    this.pixels.fill(0);
    for (const [r,g,b,m,x,z] of this.grid.values()) {
      if (m<=0) continue;
      const at=4*((z+DYE_SIZE/2)*DYE_SIZE+x+DYE_SIZE/2);
      const alpha=1-Math.exp(-m), scale=alpha/m;
      this.pixels[at]=Math.round(r*scale);
      this.pixels[at+1]=Math.round(g*scale);
      this.pixels[at+2]=Math.round(b*scale);
      this.pixels[at+3]=Math.round(255*alpha);
    }
    return this;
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

// A cast metal grate, flush with the court. The slots end inside the rim.
export function paintDrain({quad,tri}) {
  for(let i=0;i<40;i++) {
    const a=i*turn/40,b=(i+1)*turn/40;
    tri([0,.012,0],point(a,.44,.012),point(b,.44,.012),0x10212d);
    for(const [inner,outer,y,color] of [[.44,.5,.013,0x263640],[.40,.47,.018,0x819297],[.38,.40,.019,0x45545e],[.08,.11,.02,0xaababc]]) {
      quad(point(a,inner,y),point(a,outer,y),point(b,outer,y),point(b,inner,y),color);
    }
    if(i%2===0) quad(point(a,.09,.019),point(a,.4,.019),point(b-.065,.4,.019),point(b,.09,.019),[0x596c77,0xb5c0bc,0x7a8c91,0x445362]);
    tri([0,.019,0],point(a,.09,.019),point(b,.09,.019),0x3f535d);
  }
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

// Signed time since the front passed a position on the court.
const arrival=along=>4.55+(WALK.outer-along)/6.1;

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

export function paintWash({quad,tri},course,shaded=false,dye=null) {
  const t=course.wash.age, front=course.wash.angle;
  if(t>=WASH_END) return;
  // Steepen the approaching face as it reaches the rim. Its base disappears
  // below the sea plane on both sides. Whitecaps follow the broken ridge.
  if(t<8) {
    let prev;
    for(let i=-56;i<=56;i++) {
      const a=i/56*1.48, angle=front+a, x=Math.sin(angle),z=Math.cos(angle);
      const wave=breaker(t,a), {crest,height}=wave;
      const row=[];
      for(const d of [-9,-6,-4,-2.5,-1.2,-.5,0,.65,1.7,3,5,8,12,17,23]) {
        const r=Math.max(WALK.outer-.12,crest+d);
        const delta=r-crest, rise=breakerRise(wave,r);
        const f=height ? (rise+.4)/height : 0, froth=Math.sin(27*a+4*d-5*t)+Math.sin(11*a+2*t);
        const y=openWater(course,x*r,z*r)+rise;
        const ink=shade(1.1+4.4*f+.42*froth+(Math.abs(delta)<.9+.5*froth?3.8:0));
        const foam=smooth(height/5)*(.2*f+.12*froth*f+.78*Math.exp(-delta*delta/2.4));
        row.push({p:[x*r,y,z*r],ink,foam});
      }
      if(shaded) surfaceRow(row,angle,course);
      strip(quad,prev,row); prev=row;
    }
  }
  if(t<4) return;
  // Run down the near bank, across the court and up the opposite wall.
  // As the head falls the banks empty first, leaving a shrinking vortex.
  const level=bowlLevel(t), settling=smooth((t-10)/3);
  const remaining=Math.max(0,Math.min(1,(WASH_END-t)/8));
  const radius=washRadius(t), flow=drainStrength(t);
  const depth=.34*remaining*remaining;
  let prev;
  for(let i=0;i<=96;i++) {
    const a=turn*i/96, angle=a+front, x=Math.sin(angle),z=Math.cos(angle);
    const row=[];
    for(let j=0;j<court.length;j++) {
      const r=court[j],h=heights[j],u=x*r,v=z*r;
      const ripples=Math.sin(1.3*u+v+4*t)+Math.sin(1.7*v-u-3*t+.9*Math.cos(v+.6*t));
      const age=t-arrival(r*Math.cos(a))-.06*ripples;
      const surge=smooth(age/.48), edge=Math.exp(-((age-.42)**2)/.13);
      const retreat=smooth((radius+1.2-r+.24*ripples)/1.2);
      const spill=3.1*Math.exp(-((t-5.55)**2)/1.7)*Math.max(0,Math.cos(a))**4*(r/WALK.outer)**3;
      const whirl=Math.sin(4*angle+5.5*Math.log(1+r)+4*t)*(1-Math.exp(-r));
      const pool=depth*(1-.85*Math.exp(-r*r*3))+.034*remaining*(whirl+.4*ripples);
      const wet=surge*retreat*smooth((WASH_END-t)*1.4);
      const film=h+Math.max(.066,pool/(1+h));
      // As the splash settles, intersect the level surface with the banks.
      const fill=drainSurface(level,flow,r)+.018*(whirl+.4*ripples);
      const sheet=Math.max(fill,film-settling*h);
      const y=wet*(sheet+.83*edge+spill)+(1-wet)*(h-.075);
      const foam=4.7*edge+1.1*whirl+.64*ripples+2.6*(1-retreat);
      const base=shade(3.7+foam), ink=!shaded && wet && dye ? dye.shade(u,v,base) : base;
      row.push({p:[u,y,v],ink,foam:.25+.128*foam+.08*spill,dry:wet===0 || y<h});
    }
    if(shaded) surfaceRow(row,angle,course);
    strip(quad,prev,row); prev=row;
  }
  // Lace on the advancing front. Each fleck runs with the water rather
  // than staying attached to a particular stone.
  if(t<11) for(let i=0;i<245;i++) {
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
  // Broken foam lines accelerate around the grate and disappear into it.
  if(t>7) for(let arm=0;arm<6;arm++) {
    let last;
    for(let i=0;i<=42;i++) {
      const f=(i+1)/43, r=.12+f*f*Math.min(radius*.86,8);
      const a=arm*turn/6-1.5*Math.log(r)-t*1.6;
      const y=Math.max(drainSurface(level,flow,r),depth*(1-.85*Math.exp(-r*r*3)))+.085;
      const w=(.018+.073*f)*smooth((t-7)/2)*smooth((WASH_END-t)/2)*(1-.8*smooth(level)*(1-flow));
      const pair=[point(a,r-w,y),point(a,r+w,y)];
      if(last && Math.sin(i*.72+arm*5+t*5)>-.55)
        quad(last[0],last[1],pair[1],pair[0],shade(7.5+1.7*Math.sin(arm+i*.42+t*3)));
      last=pair;
    }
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

// Broadside on the horizon ahead of the route. The deck rotates underneath
// this whole scene, including the smoke. Local y is height above mean sea.
const tankerHull = model(({ box, quad, tri }) => {
  const steel = 0x171c29, rust = 0xad3326, bridge = 0xd9d1ba;
  box(-8, 0, 0, 148, 10, 28, rust);
  box(-8, 10, 0, 148, 10, 28, steel, steel, 0x55413e);
  for (const z of [-14, 14]) {
    quad([66,-5,z], [75,-5,0], [80,5,0], [66,5,z], rust);
    quad([66,5,z], [80,5,0], [86,18,0], [66,15,z], steel);
  }
  tri([66,15,-14], [86,18,0], [66,15,14], 0x55413e);
  // Aft accommodation block, bridge windows, funnel and foremast.
  box(-59, 23, 0, 17, 16, 20, bridge);
  box(-59, 32.5, 0, 21, 3, 29, 0x233340);
  box(-59, 35, 0, 23, 2, 29, bridge);
  box(-59, 41, 0, 1.6, 10, 2, steel);
  box(-75, 24, 0, 7, 18, 9, rust);
  box(-75, 35, 0, 7, 4, 9, steel);
  box(61, 23, 0, 1.5, 16, 2, steel);
  box(61, 29, 0, 6, 1.3, 2, steel);
  // Raised pipe run and tank vents along the low deck.
  for (let x = -42; x <= 48; x += 15) box(x, 17, 0, 5, 4, 9, 0x353039);
  box(3, 20, 0, 102, 2, 3, 0x905643);
});

// Tapered tongues with a hot foot and a cooler windblown tip.
// Use the lens's self-lit pass so the fire stays bright at night.
const flame = screen(model(({ tri }) => {
  const base = [[-1,0,-.6],[1,0,-.6],[1,0,.6],[-1,0,.6]];
  for (let i=0; i<4; i++)
    tri(base[i], base[(i+1)%4], [1.1,3.6,0], [0xffed77,0xff980b,0xf43507]);
}));
const soot = model(({ tri, quad }) => {
  const rim = (i,y) => [Math.sin(i*Math.PI/4), y, Math.cos(i*Math.PI/4)];
  const light = 0x39343b, ash = 0x0e0d14;
  for (let i=0; i<8; i++) {
    const a = rim(i,-.34), b = rim(i+1,-.34), c = rim(i+1,.34), d = rim(i,.34);
    tri(d,c,[.16,.9,0], [light,light,0x62565a]);
    quad(a,b,c,d, [ash,ash,light,light]);
    tri(a,b,[0,-.9,0], [ash,ash,0x21181c]);
  }
});

export function drawTanker(draw, course, seconds) {
  const {right, up, forward, spin, pitch, roll, drift, heave} = course;
  const yaw = -spin*Math.PI/180;
  function place(mesh, x, y, z, size) {
    x -= drift[0];
    z += 490 - drift[1];
    draw(mesh, right[0]*x + up[0]*y + forward[0]*z,
      SHIP_SEA.level + heave + right[1]*x + up[1]*y + forward[1]*z,
      right[2]*x + up[2]*y + forward[2]*z, yaw, pitch, size, roll, false);
  }
  place(tankerHull, 0, 0, 0, 1);
  for (let i=0; i<9; i++) {
    const flicker = Math.sin(seconds*7+i*13.7) + .5*Math.sin(seconds*11-i);
    place(flame, -12+i*6, 15, -9+(i%3)*4, 7+5*Math.sin(i*.41)+2*flicker);
  }
  // Each parcel grows as it rises and shrinks away before it wraps.
  for (let i=0; i<18; i++) {
    const age = ((seconds%16 + 16)/16 + i/18)%1;
    const x = 9+108*age**1.65+14*Math.sin(i*7.6);
    const y = 35+90*age+7*Math.sin(19*age+i);
    const size = (13+22*age+5*Math.cos(i*4))*Math.min(1,age*15,(1-age)*5);
    if (size>.1) place(soot, x, y, 7+8*Math.cos(i*2), size);
  }
}
