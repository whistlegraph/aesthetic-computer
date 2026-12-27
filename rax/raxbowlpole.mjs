// The mast stays fixed to the bowl. A grip, a turn and the kick off it
// run in the same 60 Hz command stream for the room and its predictors.
import { clearFootwork, FOOTWORK } from './footwork.mjs';
import { airAt } from './air.mjs';
import { bowlSurface } from './bowl-ship.mjs';

const TAU = 2*Math.PI;
const clamp = (x, lo, hi) => Math.max(lo,Math.min(hi,x));
export const RAXBOWLPOLE = Object.freeze({
  radius:.18, height:12, reach:1.05, hold:.59, high:9.38,
  climb:3.5, slide:5.5, rate:TAU, cooldown:20,
  // 🎀 The maypole (maypole.mjs) is taller, and has no flag in the way: it is climbed to the plate, and stood on, on the hands.
  tall:18, peak:17.1, plate:18.03, arm:1.08, rise:38,
});
const ease = t => t*t*(3-2*t);

// 🤸 Up on the plate (2026-12-24, @jeffrey: "if you climb to top of maypole can
// you flip with legs up / do a hand stand then be able to flip off?"). `top`
// counts the kick up, from hanging to upright on the hands. Duck or back
// comes down again. Jump goes off it, over forward or, holding back, backward.
function standPole(p,cmd,cfg,jump,drop) {
  const g=p.pole, P=RAXBOWLPOLE, facing=g.facing;
  const lost=p.frozen || p.limp || p.remote!=null || p.seaTicks || p.skyEntry || cmd.rag;
  if (jump || lost) {
    delete p.pole;
    p.poleCooldown=P.cooldown;
    p.vy=lost ? 0 : cfg.jumpVelocity*.75;
    if (lost) return p;
    const sign=(cmd.fwd||0)< -.25 ? 1 : -1, up=ease(g.top/P.rise);
    p.vx=0;
    p.vz=-sign*facing*5.5;
    p.leapt=p.airJump=true;
    if (up<.5) return p;
    const height=p.y-cfg.eyeHeight, flight=(p.vy+Math.sqrt(p.vy*p.vy+2*cfg.gravity*height))/cfg.gravity;
    p.footTrick=sign>0 ? 'backflip' : 'frontflip';
    p.footStartSeq=cmd.seq;
    p.footFrames=0;
    p.flipOpen={at:0,t0:sign>0 ? up/2 : 1-up/2,twist:0,bar:facing,tuck:0,tap:0,speed:4*sign};
    p.flipTicks=Math.max(2,Math.round(Math.min(.95,flight*.9)*cfg.simHz));
    p.flipHeading=-sign*facing>0 ? 0 : Math.PI;
    return p;
  }
  const down=drop || (!cmd.noInput && (cmd.fwd||0)< -.25);
  const top=clamp(g.top+(down ? -1 : 1),0,P.rise), angle=Math.PI*ease(top/P.rise);
  p.vx=p.vy=p.vz=0;
  if (!top) {
    p.pole={spin:0,turn:0};
    p.x=0; p.z=facing*P.hold; p.y=P.peak-.05;
    return p;
  }
  // The first steps draw the body in from its grip on the shaft to the arc over the plate.
  const near=top>10 ? 1 : .3;
  p.x+=(0-p.x)*near;
  p.z+=(facing*P.arm*Math.sin(angle)-p.z)*near;
  p.y+=(P.plate+cfg.eyeHeight-.9-P.arm*Math.cos(angle)-p.y)*near;
  p.pole={...g,top};
  return p;
}
// The same body as the high bar's own gymnast, for the view.
export function poleStand(p) {
  const {pole:{top,facing},...body}=p;
  return {...body,yaw:facing>0 ? 0 : 180,pitch:0,highBar:{angle:Math.PI*ease(top/RAXBOWLPOLE.rise),speed:0,facing,tap:0,arc:0,giants:0,tuck:0}};
}

// A swept disc against the shaft. A boosted car can pass clear through
// in one step. Keep all the travel and speed along the tangent at contact.
export function poleStop(before, next, radius, feet = 0, maypole = false) {
  if (before.poleCooldown > 1) next.poleCooldown = before.poleCooldown-1;
  else if (before.poleCooldown) delete next.poleCooldown;
  if (feet > (maypole ? RAXBOWLPOLE.tall : RAXBOWLPOLE.height) || next.y < 0) return next;
  const r = RAXBOWLPOLE.radius+radius;
  const x = before.x, z = before.z;
  if ((x>r && next.x>r) || (x< -r && next.x< -r) ||
      (z>r && next.z>r) || (z< -r && next.z< -r)) return next;
  const dx = next.x-x, dz = next.z-z;
  const a = dx*dx+dz*dz, b = x*dx+z*dz, c = x*x+z*z-r*r;
  let nx, nz;
  if (c>0) {
    const disc = b*b-a*c;
    if (b>=0 || disc<=0) return next;
    const t = (-b-Math.sqrt(disc))/a;
    if (t>1) return next;
    nx = (x+dx*t)/r;
    nz = (z+dz*t)/r;
  } else {
    // A join, a landing on the finial or a hot mode change can start
    // inside the cylinder. Always leave a route out of it.
    const origin = x || z ? before : next;
    const d = Math.hypot(origin.x,origin.z);
    nx = d ? origin.x/d : 0;
    nz = d ? origin.z/d : 1;
  }
  const overlap = r-next.x*nx-next.z*nz;
  if (overlap > 0) {
    next.x += overlap*nx;
    next.z += overlap*nz;
    const into = next.vx*nx+next.vz*nz;
    if (into < 0) {
      next.vx -= into*nx;
      next.vz -= into*nz;
    }
  }
  return next;
}

export function canGrabPole(p,high=RAXBOWLPOLE.high) {
  return !!p?.alive && p.remote == null && !p.poleCooldown && !p.frozen && !p.bike && !p.boat &&
    !p.balloon && !p.seaTicks && !p.skyEntry && !p.prone && !p.layout && !p.limp &&
    !p.obbyGrip && !p.bell && p.y>=1.45 && p.y<=high+.01 &&
    p.x*p.x+p.z*p.z <= RAXBOWLPOLE.reach**2;
}

// Return the next body when the mast takes this step, otherwise let
// world.move handle the command normally. A missing packet is no press.
export function stepPole(player,cmd,cfg,wash) {
  const g = player.pole, buttons = cmd.buttons || 0, high = wash?.maypole ? RAXBOWLPOLE.peak : RAXBOWLPOLE.high;
  const jump = !cmd.noInput && (cmd.jumpPressed ?? ((buttons&1) && !(player.footButtons&1)));
  const drop = !!(buttons&2) || cmd.rag || cmd.drop;
  if (!g && (!jump || drop || !canGrabPole(player,high))) return null;
  const p = {...player, yaw:cmd.yaw ?? player.yaw, pitch:cmd.pitch ?? player.pitch};
  if (g?.top) {
    if (!cmd.noInput) p.footButtons = buttons;
    return standPole(p,cmd,cfg,jump,drop);
  }
  const distance = Math.hypot(p.x,p.z);
  const x = distance ? p.x/distance : 0, z = distance ? p.z/distance : 1;
  if (!g) {
    clearFootwork(p);
    p.onGround = p.sitting = false;
    p.crouchT = 0;
    delete p.swimming;
    delete p.poolJump;
    delete p.leapt;
    delete p.landingHit;
    delete p.climbYaw;
  }
  if (!cmd.noInput) p.footButtons = buttons;
  if (g && (jump || drop || !canGrabPole(player,high))) {
    delete p.pole;
    p.poleCooldown = RAXBOWLPOLE.cooldown;
    if (!drop && jump && canGrabPole(player,high)) {
      // The planted foot supplies radial thrust. Grip speed supplies
      // the tangent. One full turn at speed earns an airborne sideflip.
      const flip = charged(g);
      const kick = flip ? 6 : 4, swing = RAXBOWLPOLE.hold*g.spin;
      p.vx = kick*x+swing*z;
      p.vz = kick*z-swing*x;
      p.vy = cfg.jumpVelocity + (flip ? 1.5 : 0);
      p.airJump = true;
      // Let buoyancy catch the landing, not the kick itself. An airborne
      // launch above the pool still feels the deck tip underneath it.
      if (wash && p.y <= bowlSurface(wash,p.x,p.z)+1.75) p.leapt = true;
      if (flip) {
        p.footTrick = 'sideflip';
        p.footStartSeq = cmd.seq;
        p.footFrames = 0;
        p.flipTicks = FOOTWORK.tuckedTurnTicks;
        p.flipSide = Math.sign(g.spin);
        p.flipAngle = Math.PI/2*p.flipSide;
        p.flipHeading = Math.atan2(p.vx,p.vz);
      }
    } else {
      p.vy = Math.min(0,p.vy);
    }
    return p;
  }

  const dt = 1/cfg.simHz;
  const steer = clamp(cmd.right||0,-1,1), climb = clamp(cmd.fwd||0,-1,1);
  const speed = climb*(climb>0 ? RAXBOWLPOLE.climb : RAXBOWLPOLE.slide);
  const top = RAXBOWLPOLE.rate, initial = (p.vx*z-p.vz*x)/RAXBOWLPOLE.hold;
  const spin = g?.spin ?? clamp(initial,-top,top);
  const omega = !steer && Math.abs(spin)<.001 ? 0 :
    spin+(steer*top-spin)*(1-Math.exp(-(steer ? 7 : 3.5)*dt));
  const arc = (spin+omega)*.5*dt;
  const c = Math.cos(arc), s = Math.sin(arc);
  const r = RAXBOWLPOLE.hold + clamp(distance-RAXBOWLPOLE.hold-.095,0,1);
  p.x = (x*c+z*s)*r;
  p.z = (z*c-x*s)*r;
  p.vx = (p.x-player.x)/dt;
  p.vz = (p.z-player.z)/dt;
  const vy = clamp(p.vy,-RAXBOWLPOLE.slide,RAXBOWLPOLE.climb);
  p.vy = vy+clamp(speed-vy,-32*dt,32*dt);
  p.y = clamp(p.y+p.vy*dt,cfg.eyeHeight,high);
  if (p.y===cfg.eyeHeight || p.y===high) p.vy = 0;
  // Reversing unwinds a turn. Short oscillations cannot earn the flip.
  p.pole = {spin:omega, turn:clamp((g?.turn||0)+arc,-TAU,TAU)};
  if (wash?.maypole && p.y===high && climb>.3) p.pole = {spin:0,turn:0,top:1,facing:p.z<0 ? -1 : 1};
  return p;
}

// Let the existing wall-climb pose brace both legs. Keep the look and
// the body separate so an orbit never spins the first-person camera.
export function polePose(p) {
  const yaw = Math.atan2(-p.x,-p.z)*180/Math.PI;
  return {...p, yaw, climbYaw:yaw, pitch:clamp(p.vy*5,-20,18)};
}

export function poleHand(p,side) {
  const d = Math.hypot(p.x,p.z) || 1, x = p.x/d, z = p.z/d;
  const lift = Math.sin(p.y*4.4)*.145*side;
  return [.16*x+.132*z*side,p.y-.24+lift,.16*z-.132*x*side];
}

// Keep the horizon steady through a full turn and the camera independent
// of the grip angle. The player can pan to watch the cars from the mast.
export function poleCamera(p,maypole=false) {
  const yaw = (p.lookYaw ?? p.yaw)*Math.PI/180+.56;
  const x = Math.sin(yaw), z = Math.cos(yaw);
  const lift = clamp(-(p.lookPitch ?? p.pitch)*.03,-.15,2.1);
  // The sail can pass between a high camera and the rider. Keep the lens
  // below the foot of the sail even when the rider is looking straight down.
  return {
    eye:{x:-3.35*x,y:Math.min(maypole ? 26 : RAXBOWLPOLE.high,p.y+.98+lift),z:-3.35*z},
    aim:{x:.26*p.x,y:p.y-.5,z:.26*p.z},
  };
}

// The shaft carries the room's metal finish. Its bright and dark lanes
// follow the eye so even the software lens reads as polished chrome.
const chrome = [0x405578,0x253753,0x6689b5,0xabc8e5,0xeffaff,0x6e8db2,
  0x39506e,0x627da3,0xd9effa,0x649abb,0xb5e4ed,0xedf9ff];
const mint = 0x67ffe4, cherry = 0xff376d;
function shaft({quad,tri},metal,h=RAXBOWLPOLE.height) {
  const {radius:r} = RAXBOWLPOLE, up = h-RAXBOWLPOLE.height; // (a taller one is longer in the middle)
  const rings = [
    [0,.23], [.09,.23,0x18324c], [.14,r], [.2,r,mint],
    [3.92,r], [4,r,cherry], [4.05,r,0x152143], [4.13,r,mint],
    ...[[9.44,r], [9.53,r,mint], [9.6,r,0x152143], [9.69,r,cherry],
    [9.8,.14], [11.65,.14], [11.7,r], [11.85,r,cherry], [11.94,.12], [12,.075,mint]].map(([y,...b]) => [y+up,...b]),
  ];
  const bands = 24;
  const point = (i,[y,r]) => [Math.sin(i*TAU/bands)*r,y,Math.cos(i*TAU/bands)*r];
  const finish = metal == null ? null : {texture:metal,uv:[[0,0],[.3,0],[.3,1],[0,1]]};
  for (let i=0;i<bands;i++) {
    const a = chrome[(i+5)%chrome.length], b = chrome[(i+6)%chrome.length];
    for (let j=1;j<rings.length;j++) {
      const lo=rings[j-1], hi=rings[j], ink=hi[2];
      quad(point(i,lo),point(i+1,lo),point(i+1,hi),point(i,hi),
        ink ?? [a,b,b,a],ink==null ? finish : null);
    }
    tri(point(i,rings.at(-1)),point(i+1,rings.at(-1)),[0,h,0],0xf0fffe);
  }
}

// A swallowtail racing pennant. Integrate the heading of each thread
// along the wind so a gust folds the cloth without stretching its weave.
const COLS = 18, ROWS = 10;
const sailInk = (column,row) => {
  if (!column) return 0xffca49;
  if (column>=10) return ((column>>1)+(row>>1))%2 ? 0xecffff : 0x101d46;
  const point = Math.min(row,ROWS-1-row);
  if (column===2+point || column===3+point) return 0xfaffef;
  if (column<2+point) return 0xfc235f;
  return column<5+point ? 0x142451 : 0x42fbd8;
};
function sail(grid,vertices,t,speed) {
  const tension = clamp(speed/8,0,1);
  const top = RAXBOWLPOLE.height-.27;
  for (let j=0;j<=ROWS;j++) {
    const v = j/ROWS, edge = Math.abs(2*v-1);
    const step = (3.13+edge*.67)/COLS;
    let x=.14, y=top-v*1.91, z=0;
    for (let i=0;i<=COLS;i++) {
      const u=i/COLS, phase=t*5.2-u*8+v*.9;
      if (i) {
        const wave = (.23+.17*tension)*Math.sin(phase)+.13*Math.sin(phase*1.93-u);
        const turn = (.4+u*.6)*wave;
        const pitch = (v-.56)*.23-.145*(1-tension)+.067*u*Math.sin(phase+u);
        const run = step*Math.cos(pitch);
        x+=run*Math.cos(turn);
        z+=run*Math.sin(turn);
        y+=step*Math.sin(pitch);
      }
      const k=3*(j*(COLS+1)+i);
      grid[k]=x; grid[k+1]=y; grid[k+2]=z;
    }
  }
  let out=0;
  for (let j=0;j<ROWS;j++) for (let i=0;i<COLS;i++) {
    const a=3*(j*(COLS+1)+i), b=a+3, d=a+3*(COLS+1), c=d+3;
    const ink=sailInk(i,j);
    // Light the actual folds. Both faces are visible from the racetrack.
    const ux=grid[b]-grid[a], uy=grid[b+1]-grid[a+1], uz=grid[b+2]-grid[a+2];
    const vx=grid[d]-grid[a], vy=grid[d+1]-grid[a+1], vz=grid[d+2]-grid[a+2];
    const nx=uy*vz-uz*vy, ny=uz*vx-ux*vz, nz=ux*vy-uy*vx;
    const light=.7+.3*Math.abs(.53*nx+.5*ny+.68*nz)/(Math.hypot(nx,ny,nz)||1);
    for (const k of [a,b,c,a,c,d]) {
      vertices[out++]=grid[k];
      vertices[out++]=grid[k+1];
      vertices[out++]=grid[k+2];
      vertices[out++]=(ink>>16)*light/255;
      vertices[out++]=(ink>>8&255)*light/255;
      vertices[out++]=(ink&255)*light/255;
    }
  }
}

// The luminous arc grows behind the climber. When it closes and turns
// gold, a jump will carry a sideflip away from the pole.
const charged = g => Math.abs(g.turn)>=TAU && Math.abs(g.spin)>3;
const segments = 16;
function ring({quad},count) {
  const point = (i,y,r) => [r*Math.sin(TAU*i/segments),y,r*Math.cos(TAU*i/segments)];
  const ready = count === segments;
  for (let i=0;i<count;i++) {
    const a = i+.025, b = i+.975;
    const ink = ready ? 0xffd534 : mint;
    quad(point(a,-.046,.25),point(b,-.046,.25),point(b,.046,.25),point(a,.046,.25),
      [ink,ink,0xffffef,0xffffef]);
    quad(point(a,.046,.25),point(b,.046,.25),point(b,.046,.18),point(a,.046,.18),ink);
  }
}

export function createBowlPole(model,metal) {
  const mast = model(mesh=>shaft(mesh,metal));
  let tall;
  const grid = new Float32Array((COLS+1)*(ROWS+1)*3);
  const vertices = new Float32Array(COLS*ROWS*36);
  const arcs=[];
  let frame, cloth, yaw;
  return (draw,eye,course,seconds,reducedMotion=false,weather,players=[],me,seat=-1) => {
    const flag = !course.wash?.maypole;
    draw(flag ? mast : tall ??= model(mesh=>shaft(mesh,metal,RAXBOWLPOLE.tall)),0,0,0,Math.atan2(eye.x,eye.z));
    const tick = reducedMotion ? null : Math.floor(seconds*30);
    if (flag && (tick!==frame || !cloth)) {
      frame=tick;
      const t=reducedMotion ? 0 : tick/30;
      const wind=airAt(weather,0,11,0,t);
      const a=(course.heading || 0)*Math.PI/180;
      const across=wind.x*Math.cos(a)-wind.z*Math.sin(a);
      const along=wind.z*Math.cos(a)+wind.x*Math.sin(a)-course.speed;
      const x=course.right[0]*across+course.forward[0]*along;
      const z=course.right[2]*across+course.forward[2]*along;
      yaw=Math.atan2(-z,x);
      sail(grid,vertices,t,Math.hypot(x,z));
      // Fresh mesh identity invalidates the projector's cached culling
      // bounds while both eyes can still share a frame and buffer.
      cloth=vertices.subarray();
    }
    if (flag) draw(cloth,0,0,0,yaw,0,1,0,false);
    // Match the body that view draws, including local prediction.
    for (let i=0;i<Math.max(players.length,seat+1);i++) {
      const p=i===seat && me ? me : players[i];
      if (!p?.alive || !p.pole || p.pole.top) continue;
      const g=p.pole;
      const count=charged(g) ? segments : Math.min(segments-1,Math.floor(segments*Math.abs(g.turn)/TAU));
      if (!count || Math.abs(g.spin)<.25) continue;
      const start = Math.atan2(p.x,p.z)-Math.max(0,g.turn);
      const arc = arcs[count] ??= model(mesh=>ring(mesh,count));
      draw(arc,0,p.y+.31,0,start,0,1,0,false);
    }
  };
}
