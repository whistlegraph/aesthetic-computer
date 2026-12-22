// Water contacts are reconstructed from the displayed bodies. This works
// for predicted steps, interpolated neighbours and recordings alike.
import { deckWaterLevel, waterSurface, bowlLevel, bowlSurface, poolCurrent, drainStrength, DRAIN_RADIUS, washRadius, WASH_AT, WASH_END, SKYLIGHT } from './bowl-ship.mjs';
import { bowlHeight } from './skate-bowl.mjs';
import { WALK } from './bowl-walk.mjs';
import { ANKLE } from './gait.mjs';
import { eyeHeightOf } from './world.mjs';
import { waterLevelIn } from './dive.mjs';

export function contactLevelAt(course,room,p) {
  if (!course) return waterLevelIn(room);
  if (p.skylight) return SKYLIGHT.level;
  return (p.y ?? 0)>=0 && Math.hypot(p.x,p.z)<WALK.outer
    ? deckWaterLevel(course,p.x,p.z) : waterSurface(course,p.x,p.z,p.y);
}

export function feetWet(p,level) {
  return level - (p.y-eyeHeightOf(p)) > .005 || (p.swimming && Number.isFinite(level));
}

const turn = Math.PI*2;
const unit = n => Math.min(1, Math.max(0,n));
const rim = Array.from({length:8},(_,i)=>[Math.cos(turn*i/8),Math.sin(turn*i/8)]);
const pearl = [0x86cad3,0xd9f9ff,0xffffff,0xc0f7fe,0x73acbe,0x5799ad,0x9de5ef,0x57a2b3];
const spray = [0xa4dce9,0xe4ffff,0xffffff,0xe4ffff,0x72afc2,0x98d8df,0xe4ffff,0xc0eff6];

// Half-metre cells, stepped at 30 Hz like the water mesh. The speed of
// shallow waves is sqrt(g * depth). Displace the middle of a contact
// down and its neighbours up, so one splash never adds water.
const half = Math.ceil(2*WALK.inner)+2, width = 2*half+1;
class Wake {
  height = new Float32Array(width*width);
  previous = new Float32Array(width*width);
  elapsed = 0;

  push(x,z,power) {
    const i = Math.round(2*x)+half + width*(Math.round(2*z)+half);
    for (const h of [this.height,this.previous]) {
      const dy = .22*power;
      h[i] -= dy;
      h[i-1] += dy/4;
      h[i+1] += dy/4;
      h[i-width] += dy/4;
      h[i+width] += dy/4;
    }
    this.life = 2;
  }

  step(dt,depth) {
    this.life -= dt;
    this.elapsed += dt;
    const k = 9.81*depth*(2/30)**2;
    while (this.elapsed>=1/30) {
      this.elapsed -= 1/30;
      const h = this.height, next = this.previous;
      for (let j=width;j<width*(width-1);j+=width) {
        for (let i=j+1;i<j+width-1;i++) {
          const lap = h[i-1]+h[i+1]+h[i-width]+h[i+width]-4*h[i];
          next[i] = h[i]+.885*(h[i]-next[i])+k*lap;
        }
      }
      this.previous = h;
      this.height = next;
    }
  }

  sample(x,z) {
    const u = 2*x+half, v = 2*z+half;
    const i = Math.floor(u), j = Math.floor(v);
    if (i<0 || j<0 || i>=width-1 || j>=width-1) return 0;
    const a = u-i, b = v-j, k = i+width*j, h = this.height;
    return (1-b)*((1-a)*h[k]+a*h[k+1])+b*((1-a)*h[k+width]+a*h[k+width+1]);
  }
}

export class WaterMotion {
  constructor(random = Math.random) {
    this.random = random;
    this.bodies = new Map();
    this.particles = [];
    this.impacts = new Map();
    this.births = 0;
  }

  // A bubble carries its initial velocity briefly, then follows the
  // current. Bigger ones rise faster. Air drawn into the grate is lost.
  bubble(x,y,z,size,vx=0,vz=0) {
    this.particles.push({x,y,z,size,vx,vz,vy:.22+size*16,life:2.8,air:true});
  }

  seed(wash) {
    const age = wash.age, rand = this.random, flow = drainStrength(age);
    const a = turn*rand(), radius = wash.pool ? 11.5 : Math.min(11.5,washRadius(age));
    // The intake entrains short clusters of air near the surface.
    const inlet = rand()<.45*flow;
    const r = inlet ? DRAIN_RADIUS+.18+1.7*rand() : radius*(rand()<.36 ? rand() : Math.sqrt(rand()));
    const x = Math.sin(a)*r, z = Math.cos(a)*r;
    const level = bowlSurface(wash,x,z), floor = bowlHeight(x,z,WALK.inner);
    if (level-floor < .055) return;
    const size = Math.min(.014+.045*rand()**2,(level-floor)*.28);
    const y = floor + size + (level-floor-2*size)*(inlet ? 1-rand()**2 : rand());
    this.bubble(x,y,z,size);
    if (inlet && rand()<.55) {
      this.bubble(x+.08*rand(),y-size,z-.12*rand(),size*.46);
      this.bubble(x-.13*rand(),y+size,z+.07*rand(),size*.33);
    }
  }

  advance(now,room,course,waterAt,onSplash,onBubbles) {
    let dt = (now-this.now)/1000;
    const age = course?.wash.age, pool = course?.wash.pool;
    const wet = pool ? !pool.dry : course && age>WASH_AT-1 && age<WASH_END;
    const depth = pool ? (wet ? Math.max(.5,pool.level) : 0) : course && bowlLevel(age);
    if (room!==this.room || !!pool!==!!this.wash?.pool || !(dt>=0 && dt<.4) || Math.abs(age-this.age)>.6) {
      this.particles.length = 0;
      this.wake = null;
      this.impacts.clear();
      this.batchTime = 0;
      this.bodies.clear();
      this.births = 0;
      dt = 0;
      if (wet) for(let i=0;i<230;i++) this.seed(course.wash);
    }
    if (this.wake) {
      if (!depth || this.wake.life<=0) this.wake = null;
      else this.wake.step(dt,depth);
    }
    this.now = now;
    this.room = room;
    this.age = age;
    this.wash = course?.wash;
    this.waterAt = waterAt;
    this.onSplash = onSplash;
    if (this.onBubbles && !onBubbles) {
      this.impacts.clear();
      this.batchTime = 0;
    }
    this.onBubbles = onBubbles;
    for (const [key,b] of this.bodies) if (now-b.at>300) this.bodies.delete(key);

    const flow = course ? drainStrength(age) : 0, drag = Math.exp(-5*dt);
    let live = 0, air = 0;
    for (const p of this.particles) {
      p.life -= dt;
      if (p.life<=0) continue;
      if (p.air) {
        const deck = course && p.y>=0;
        const current = (pool || flow) && deck && poolCurrent(course.wash,p.x,p.z);
        p.vx *= drag;
        p.vz *= drag;
        p.x += ((current?.x || 0)+p.vx+.06*Math.sin(9*p.life+p.z))*dt;
        p.z += ((current?.z || 0)+p.vz+.06*Math.cos(8*p.life+p.x))*dt;
        const r = Math.hypot(p.x,p.z);
        const inlet = Math.abs(r-DRAIN_RADIUS);
        const sink = current ? flow*2.6/(1+12*inlet*inlet) : 0;
        p.y += (p.vy-sink)*dt;
        if (deck && r<WALK.inner && p.y<bowlHeight(p.x,p.z,WALK.inner)) continue;
        const level = waterAt(p);
        if (!Number.isFinite(level)) continue;
        if (flow && current && inlet<1.8) air += (1-inlet/1.8)*unit(p.size/.03);
        if (p.y >= level-p.size*.3) {
          // A few beads break through, drift on the meniscus and pop.
          p.y = level;
          p.life = Math.min(p.life,.18);
        }
      } else {
        const deck = course && p.y>=0;
        p.fromX = p.x; p.fromY = p.y; p.fromZ = p.z;
        p.x += p.vx*dt;
        p.z += p.vz*dt;
        p.y += (p.vy-4.905*dt)*dt;
        p.vy -= 9.81*dt;
        const level = waterAt(p);
        if (deck && p.y<0 && Math.hypot(p.x,p.z)<WALK.inner) continue;
        if (p.vy<0 && p.y<=level) {
          if (onBubbles) this.reentry(p,level);
          p.air = true;
          p.y = level-p.size;
          p.vy = .32;
          p.life = .15;
        } else if (!Number.isFinite(level) && p.y<0) continue;
      }
      this.particles[live++] = p;
    }
    this.particles.length = live;
    if (onBubbles && (this.batchTime+=dt)>=.05) {
      const duration = Math.min(this.batchTime,.12);
      this.batchTime = 0;
      for (const {x,y,z,energy} of this.impacts.values()) {
        onBubbles({kind:'drops',x:x/energy,y:y/energy,z:z/energy,power:energy/(2+energy)});
      }
      this.impacts.clear();
      if (air>0 && flow>0) {
        const density = air/(air+8);
        onBubbles({kind:'drain',x:0,y:.02,z:0,power:flow*density,density,duration});
      }
    }
    if (wet) {
      this.births += dt*(135+100*flow);
      while (this.births>=1) {
        this.births--;
        this.seed(course.wash);
      }
    }
  }

  // Batch returning spray over 50 ms and two metres. Weight each source
  // position by the droplets' kinetic energy normal to the water.
  reentry(p,level) {
    const energy = (p.size/.03)**3 * (p.vy/4)**2;
    if (energy<.01) return;
    const key = Math.round(p.x/2)+','+Math.round(p.z/2);
    let cell = this.impacts.get(key);
    if (!cell) this.impacts.set(key,cell={x:0,y:0,z:0,energy:0});
    cell.x += p.x*energy;
    cell.y += level*energy;
    cell.z += p.z*energy;
    cell.energy += energy;
  }

  splash(kind,x,y,z,p,power,{depth,fall,audible=true}={}) {
    const rand = this.random;
    const impact = kind==='entry' || kind==='jump';
    const wake = kind==='wake';
    const count = Math.ceil((impact ? 80 : wake ? 19 : 38)*power);
    const force = Math.sqrt(power);
    const ink = !this.wash?.pool && this.dye?.pigment(this.wash,x,y,z) || 0;
    if (y>0 && (this.wash?.pool ? !this.wash.pool.dry : this.age>WASH_AT-1 && this.age<WASH_END) && Math.hypot(x,z)<WALK.inner)
      (this.wake ??= new Wake()).push(x,z,power);
    if (!wake && audible) this.onSplash?.({kind,x,y,z,power,depth,fall});
    for (let i=0;i<count;i++) {
      const a = turn*rand(), u = Math.cos(a), v = Math.sin(a);
      const radius = impact ? .2+.14*rand() : wake ? .17 : .07*rand();
      const speed = force*(.55+rand()*2.8), size = (.009+.035*rand()**2)*(.7+force*.5);
      // The leading lip of a moving splash travels with the leg.
      const carry = wake || kind==='step' ? .28+.76*rand() : .32;
      const vx = u*speed + (p.vx || 0)*carry, vz = v*speed + (p.vz || 0)*carry;
      if (i%4===0) {
        const depth = .04+rand()*.32*power;
        this.bubble(x+u*radius, y-(y>0 ? Math.min(y*.8,depth) : depth), z+v*radius, size, vx, vz);
      } else {
        const vy = force*(1.1+rand()*(impact ? 5.9 : wake ? 2.2 : 4.1));
        this.particles.push({x:x+u*radius, y:y+.015, z:z+v*radius,
          vx,vy,vz,size,ink,life:.3+2*vy/9.81,air:false});
      }
    }
  }

  body(key,p) {
    if (!p?.alive || p.boat || p.bike) { this.bodies.delete(key); return; }
    const now = this.now, rand = this.random;
    const level = this.waterAt(p), feet = p.y-eyeHeightOf(p);
    const depth = level-feet, wet = feetWet(p,level);
    const down = !!(p.onGround || p.swimming);
    const prev = this.bodies.get(key);
    const b = {at:now,x:p.x,y:p.y,z:p.z,down,wet,level,depth,vy:p.vy || 0,travel:0};
    this.bodies.set(key,b);
    if (!prev) return;
    const dt = Math.max(.008,(now-prev.at)/1000);
    const distance = Math.hypot(p.x-prev.x,p.z-prev.z);
    if (distance>Math.max(.9,24*dt) || Math.abs(p.y-prev.y)>Math.max(1.5,55*dt)) return;
    b.wading = this.onBubbles && wet && p.onGround && !p.swimming && !p.sitting && !p.prone;
    if (b.wading) b.shins = prev.shins;
    const speed = Math.max(Math.hypot(p.vx||0,p.vz||0),distance/dt);
    const rise = (p.y-prev.y)/dt;
    const fall = Math.max(-prev.vy,-rise,-b.vy);
    if (!p.vy && !down) b.vy = rise;
    if (prev.wet && prev.down && !down && Math.max(rise,b.vy)>2) {
      this.splash('jump',prev.x,prev.level,prev.z,p,
        unit(.12+.036*Math.max(rise,b.vy)+.13*unit(prev.depth)));
    } else if (wet && !prev.wet && (fall>1 || speed>.6)) {
      this.splash('entry',p.x,level,p.z,p,unit(.09+.047*fall+.023*speed),{fall,depth});
    } else if (wet && p.onGround && !p.swimming && speed>1.4) {
      // Shins part water between footfalls, even on the first short dash.
      b.travel = prev.travel + distance;
      if (b.travel>.45) {
        this.splash('wake',p.x,level,p.z,p,.37*unit(speed/5)*unit(depth/.16));
        b.travel = 0;
      }
    } else if (p.swimming && wet && p.y>=level-.12) {
      b.travel = prev.travel + distance;
      b.nextStroke = prev.nextStroke ?? now;
      if (b.travel>.52) {
        // Several sprays can come from the same arm stroke.
        const audible = now >= b.nextStroke;
        if (audible) b.nextStroke = now + 410;
        this.splash('stroke',p.x,level,p.z,p,.12+.28*unit(speed/3),{audible});
        b.travel = 0;
      }
    }
    if (p.swimming && wet && p.y<level) {
      b.breath = prev.breath ?? now;
      if (now>=b.breath) {
        b.breath = now+95;
        const a = (p.yaw || 0)*Math.PI/180;
        if (p.skylight) {
          // Let a fine trail rise past each cheek, clear of the view towards the light.
          const dx = Math.sin(a), dz = Math.cos(a);
          for (const side of [-1,1]) {
            const offset = side*(.18+.06*rand());
            this.bubble(p.x+dx*.2+dz*offset,p.y-.12-rand()*.13,p.z+dz*.2-dx*offset,
              .007+.012*rand(),.4*dz*side,-.4*dx*side);
          }
        } else for(let i=0;i<4;i++) this.bubble(p.x+Math.sin(a)*.22+(rand()-.5)*.36,
          p.y-rand()*.4,p.z+Math.cos(a)*.22+(rand()-.5)*.36,.014+.037*rand(),rand()-.5,rand()-.5);
      }
    }
  }

  // One batch for the whole cloud. A shaded rim and a displaced
  // highlight keep small bubbles legible through the translucent sheet.
  paint({tri}, {eye, right, up}) {
    for (const p of this.particles) {
      const d = Math.hypot(eye.x-p.x,eye.y-p.y,eye.z-p.z);
      const size = p.size*unit(p.life/.14)*unit((d-.09)*5);
      if (size<.001 || d*.00065>size) continue;
      const h = size*(p.air ? .91 : 1+Math.abs(p.vy)*.19);
      const point = (u,v) => [p.x+size*u*right[0]+h*v*up[0],
        p.y+size*u*right[1]+h*v*up[1],p.z+size*u*right[2]+h*v*up[2]];
      const color = p.air ? pearl : p.ink ? spray.map(c=>{
        const blend=shift=>Math.round(((c>>shift)&255)*.23+((p.ink>>shift)&255)*.77);
        return (blend(16)<<16)|(blend(8)<<8)|blend(0);
      }) : spray;
      if (d>size*220) {
        tri(point(-1,-.7),point(0,1),point(1,-.7),[color[4],color[2],color[1]]);
        continue;
      }
      const center = point(-.22,.3), edge = rim.map(([u,v])=>point(u,v));
      for (let i=0;i<rim.length;i++) {
        const j = (i+1)%rim.length;
        tri(edge[i],edge[j],center,[color[i],color[j],p.air ? 0x336885 : 0xffffff]);
      }
      if (p.air && d<size*72) {
        tri(point(-.62,.36),point(-.22,.72),point(-.08,.46),0xffffff);
      }
    }
  }

  // The moving part of a submerged shin runs from the sole to either
  // the waterline or the knee. Track its midpoint between poses.
  wade(key,legs) {
    const b = this.bodies.get(key);
    if (!legs || !b?.wading) return;
    const prev = b.shins;
    if (prev?.at===this.now) return;
    const state = b.shins = {legs,at:this.now,time:0,energy:0};
    if (!prev || this.now-prev.at>120) return;
    const dt = (this.now-prev.at)/1000;
    let power = 0;
    for (const [i,{ankle,knee}] of legs.entries()) {
      const old = prev.legs[i];
      const level = this.waterAt({x:ankle[0],y:ankle[1],z:ankle[2]});
      const sole = ankle[1]-ANKLE;
      const wet = unit((level-sole)/Math.max(.1,knee[1]-sole));
      if (!wet) continue;
      let d2 = 0;
      for (let j=0;j<3;j++) {
        const foot = ankle[j]-old.ankle[j], joint = knee[j]-old.knee[j];
        d2 += (foot+(joint-foot)*wet*.5)**2;
      }
      power += unit((Math.sqrt(d2)/dt-.18)/5)*Math.sqrt(wet);
    }
    state.time = prev.time+dt;
    state.energy = prev.energy+unit(power)*dt;
    if (state.time>=.05) {
      if (state.energy>0) this.onBubbles({kind:'wade',x:b.x,y:b.level,z:b.z,depth:b.depth,
        power:state.energy/state.time,duration:state.time});
      state.time = state.energy = 0;
    }
  }

  // Place the spray on the planted shoe, even during a sideways stride.
  foot(p,foot,travel) {
    if (!p.onGround || p.swimming || p.bike || p.sitting || p.prone) return;
    const level = this.waterAt(foot), depth = level-(p.y-eyeHeightOf(p));
    if (!(depth>.005)) return;
    const power = (.12+.38*travel+.17*unit(depth/.55))*unit(depth/.09);
    this.splash('step',foot.x,level,foot.z,p,power,{depth});
    return true;
  }
}
