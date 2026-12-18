// One 60 Hz simulation for the Rax room and the local two-player cartridge.
// Units are metres, seconds and radians. s follows the course, x points to
// the right. v and u are the components of velocity in that moving frame.
import {clamp,road,roadHalf,length,separation} from './drift-track.mjs';
const {max,min,abs,hypot,sin,cos,sign}=Math;
export const laps=2, finish=length*laps, countdown=180, timeLimit=60*180;
export const idle=Object.freeze({turn:0,buttons:0});
const dt=1/60, radius=.81, axle=.55, mass=195;
function cart(side) {
  return {s:0,x:side?1.85:-1.85,v:0,u:0,yaw:0,turn:0,slip:0,boost:0,
    kick:0,spin:0,impact:0,hard:0,hitSide:0,crashes:0,time:0,lap:0,brake:false};
}
export function grid(ready=0) {
  return {mode:'wait',frame:0,ready,held:0,cars:[cart(0),cart(1)],winner:-1};
}
export function drive(keys,pad,pen) {
  const down=(name)=>!!pad?.down?.includes(name);
  const has=(...names)=>names.some(k=>keys.includes(k));
  const stick=pad?.leftX || 0;
  let turn=abs(stick)>.12 ? stick : Number(has('KeyD','ArrowRight')||down('ArrowRight'))-
    Number(has('KeyA','ArrowLeft')||down('ArrowLeft'));
  let gas=has('KeyW','ArrowUp','Enter','KeyF') || down('RightTrigger') || down('A') || down('ArrowUp');
  let brake=has('Space','KeyS','ArrowDown','ShiftLeft') || down('LeftTrigger') || down('B') || down('ArrowDown');
  if(pen?.down && pen.x>=0) {
    gas=true;
    turn=clamp((pen.x-128)/84,-1,1);
    if(abs(turn)<.12)turn=0;
    brake=pen.y>196;
  }
  return {turn:Math.round(100*clamp(turn,-1,1)),buttons:Number(gas)+2*Number(brake)};
}
function impact(c,strength,side) {
  if(strength<1.2 || c.time) return;
  c.impact=max(c.impact,min(1,strength/10));
  c.hitSide=side;
  if(strength<5.7 || c.hard>0) return;
  c.hard=42;
  c.crashes++;
  c.spin=side;
  c.slip=c.boost=0;
  c.v*=.66;
}
function rail(c) {
  const limit=roadHalf-radius-abs(sin(c.yaw))*axle;
  if(abs(c.x)<=limit) return;
  const side=sign(c.x), into=c.u*side;
  c.x=side*limit;
  if (into<=0) return;
  c.slip=c.boost=0;
  // Lose the normal component and some speed to scraping the rail.
  c.u=-side*into*.48;
  c.v=max(0,c.v-into*.46-.09);
  c.yaw=-side*min(.31,into*.043);
  impact(c,into,side);
}
function move(c,input) {
  if(c.time)return;
  const p=road(c.s), gas=input.buttons&1, brake=!!(input.buttons&2);
  c.brake=brake;
  c.impact=max(0,c.impact-.039);
  if (c.hard>0) c.hard--;
  if (c.boost>0) c.boost--;
  c.kick*=.91;
  const turn=c.hard>16?0:input.turn*.01;
  c.turn+=clamp(turn-c.turn,-.126,.126);
  const sliding=brake && abs(c.turn)>.2 && c.v>8 && !c.hard;
  // The rear tyres break loose under braking. Release into the exit to
  // spend the stored slide. Grinding along a wall cancels the boost.
  if(sliding)c.slip=min(1,c.slip+(.55+abs(c.turn))*dt*1.28);
  else {
    if(!brake && c.slip>.32 && gas && !c.hard)c.boost=Math.round(c.slip*69);
    c.slip=0;
  }
  const target=c.turn*(sliding ? .81 : .55)+c.kick;
  c.yaw+=clamp((target-c.yaw)*(sliding ? .14 : .19),-.095,.095);
  const thrust=gas && c.hard<26 ? 11.8 : -2.9;
  const resistance=.0108*c.v*c.v + .8 + 9.81*p.grade + abs(c.turn)*1.2;
  const decel=brake ? (sliding ? 3.6 : 15.5) : 0;
  c.v=clamp(c.v+(thrust-resistance-decel+(c.boost?19:0))*dt,0,39);
  // Track curvature rotates the local velocity axes. The steering rack
  // follows part of that bend, leaving the driver to hold the racing line.
  const grip=sliding?3.8:4.4;
  const sideForce=clamp((c.v*sin(c.yaw)-c.u)*grip,-32,32);
  const curvature=p.curve*c.v*c.v/(1-p.curve*c.x);
  c.u+=dt*(sideForce-curvature*(sliding ? .62 : .75)-p.bank*9.81);
  c.u=clamp(c.u,-17,17);
  c.x+=c.u*dt;
  const advance=max(0,c.v*(1-.32*abs(sin(c.yaw))))/clamp(1-p.curve*c.x,.68,1.32);
  c.s+=advance*dt;
  rail(c);
}
// Approximate the two bumpers with a pair of round contact patches per
// cart. Resolve only the deepest overlap once, with equal and opposite
// impulses, lateral deflection and a yaw kick on off-centre impacts.
export function collide(a,b) {
  if(a.time||b.time)return;
  const ds=separation(b.s,a.s);
  if(abs(ds)>3 || abs(a.x-b.x)>3)return;
  let overlap=0,nx=0,nz=0,armA=0,armB=0;
  for(const i of [-axle,axle]) for(const j of [-axle,axle]) {
    const x=b.x-a.x+j*sin(b.yaw)-i*sin(a.yaw);
    const z=ds+j*cos(b.yaw)-i*cos(a.yaw);
    const distance=hypot(x,z), penetration=2*radius-distance;
    if(penetration<=overlap)continue;
    overlap=penetration;
    nx=distance?x/distance:1; nz=distance?z/distance:0;
    armA=i; armB=j;
  }
  if(!overlap)return;
  const push=overlap*.5+.0005;
  a.x-=push*nx; b.x+=push*nx;
  a.s=max(0,a.s-push*nz); b.s=max(0,b.s+push*nz);
  const closing=(a.u-b.u)*nx+(a.v-b.v)*nz;
  if(closing>0) {
    const impulse=1.44*closing/(2/mass);
    const dv=impulse/mass;
    a.u-=dv*nx; b.u+=dv*nx;
    a.v=clamp(a.v-dv*nz,0,39); b.v=clamp(b.v+dv*nz,0,39);
    a.kick-=clamp(armA*dv*nx*.13,-.6,.6);
    b.kick+=clamp(armB*dv*nx*.13,-.6,.6);
    impact(a,closing*.78,sign(nx)||1);
    impact(b,closing*.78,-sign(nx)||-1);
  }
  rail(a); rail(b);
}

export function advance(g,inputs,occupied=3) {
  const pressed=((inputs[0].buttons&1)|((inputs[1].buttons&1)<<1))&occupied;
  const taps=pressed&~g.held;
  g.held=pressed;
  if(g.mode==='podium') {
    if(++g.frame<90 || !taps)return;
    Object.assign(g,grid(),{held:pressed});
  }
  if(g.mode==='wait') {
    g.ready=(g.ready|taps)&occupied;
    if(g.ready===3) {g.mode='count';g.frame=-countdown;}
    return;
  }
  if(occupied!==3) {Object.assign(g,grid(occupied));return;}
  if(g.mode==='count') {
    if(++g.frame===0)g.mode='race';
    return;
  }
  g.frame++;
  const [a,b]=g.cars;
  const before=[a.s,b.s];
  move(a,inputs[0]); move(b,inputs[1]);
  collide(a,b);
  for(const [i,c] of g.cars.entries()) {
    if(!c.lap && c.s>=length)c.lap=g.frame;
    if(!c.time && c.s>=finish) {
      // The finish camera resolves opponents crossing on the same tick.
      c.time=g.frame-1+clamp((finish-before[i])/max(.00001,c.s-before[i]),0,1);
      c.s=finish; c.v=c.u=c.slip=c.boost=0;
    }
  }
  if(a.time || b.time) {
    g.winner=a.time && b.time && abs(a.time-b.time)<.001 ? 2 :
      !b.time || (a.time && a.time<b.time) ? 0 : 1;
  }
  if((a.time && b.time) || (g.winner>=0 && g.frame-min(a.time||Infinity,b.time||Infinity)>600) || g.frame>=timeLimit) {
    g.mode='podium'; g.ready=0; g.frame=0;
  }
}
