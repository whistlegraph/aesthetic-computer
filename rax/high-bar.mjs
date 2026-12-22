// The north lip is level with the walk. Measure the orbit at the same
// centre the articulated body turns about (base + .9), not at the eyes.
import { WALK } from './bowl-walk.mjs';
import { clearFootwork } from './footwork.mjs';

const TAU = 2*Math.PI;
const clamp = (x,lo,hi) => Math.max(lo,Math.min(hi,x));
export const HIGH_BAR = Object.freeze({
  x:0, y:WALK.y+2.73, z:WALK.inner, half:2.15, post:.085,
  length:1.08, reach:1.25, reachTicks:25, grip:1.56, cooldown:20,
  drive:5.6, drag:.24, reserve:8,
});
const bar = HIGH_BAR;

// The uprights and the permission to take a grip travel with the same
// practice geometry on the server, the predictor and command replay.
const frames = new WeakMap();
export function highBarWalls(walls, free = true) {
  let pair = frames.get(walls);
  if (!pair) frames.set(walls,pair=[]);
  return pair[+free] ??= walls.concat([-bar.half,bar.half].map(x=>({
    type:'box', highBar:free, walk:'high-bar',
    xMin:x-bar.post, xMax:x+bar.post, zMin:bar.z-bar.post, zMax:bar.z+bar.post,
    yMin:WALK.y, yMax:bar.y+.14,
  })));
}

function freeHands(p) {
  return p.alive && p.remote==null && !p.rcDrive && !p.bike && !p.boat && !p.monowheel &&
    !p.pole && !p.bell && !p.balloon && !p.obbyGrip && !p.trampoline && !p.skyEntry &&
    !p.seaTicks && !p.frozen && !p.limp && !p.prone && !p.layout && !p.rag && p.raxball==null;
}

export function canReachBar(p) {
  return !!p && Math.abs(p.z-bar.z)<=bar.reach && Math.abs(p.x)<=bar.grip &&
    p.y>=WALK.y-.1 && p.y<=bar.y+.15 && !p.barCooldown && !p.highBar && !p.flipOpen?.bar && freeHands(p);
}

const jump = (p,c) => !c.noInput && (c.jumpPressed ?? ((c.buttons&1) && !(p.footButtons&1)));
const drop = c => !c.noInput && ((c.buttons&2) || c.rag || c.drop);
const gravity=28/1.5; // Angular acceleration of the extended body (g / equivalent pendulum length).
const energy = (angle,speed) => .5*speed*speed+gravity*(1-Math.cos(angle));
export const swingPower = g => Math.min(1,energy(g.angle,g.speed)/(2*gravity));

// Positive rotation carries the feet forward through the bottom (back
// giant). Keep that meaning even when the player looks the other way.
function orbit(p,grip,cfg) {
  const {angle,speed,facing}=grip;
  const z=bar.length*Math.sin(angle), down=bar.length*Math.cos(angle);
  p.highBar=grip;
  p.z=bar.z+facing*z;
  p.y=bar.y+cfg.eyeHeight-.9-down;
  p.vx=0;
  p.vy=speed*z;
  p.vz=facing*speed*down;
  return p;
}

// Let the ordinary jump leave the bank or water. A tap reaches for a
// fraction of a second, so releasing Jump before contact still works.
export function catchHighBar(before,p,cmd,fixed,cfg) {
  if (before.barCooldown) {
    if (before.barCooldown>1) p.barCooldown=before.barCooldown-1;
    else delete p.barCooldown;
    return;
  }
  const reach = before.barReach || (jump(before,cmd) && canReachBar(before) ? bar.reachTicks : 0);
  if (!reach) return;
  delete p.barReach;
  if (!canReachBar(p) || drop(cmd) || cmd.bike || !fixed.some(b=>b.highBar)) return;
  const dz=p.z-bar.z, dy=bar.y+cfg.eyeHeight-.9-p.y;
  const span=Math.max(bar.length,Math.abs(dz))+.1;
  if (Math.hypot(dy,dz)>span) {
    // A breaking wave can take away the normal jump on the same tick
    // the feet leave the bank. Give a reaching jump just enough lift.
    if ((before.onGround || before.swimming) && !before.barReach) {
      p.leapt=true;
      p.onGround=false;
      delete p.swimming;
    }
    if (p.leapt && !p.onGround && (p.vy>0 || !before.barReach)) {
      const rise=dy-Math.sqrt(span*span-dz*dz);
      p.vy=Math.max(p.vy,Math.sqrt(2*cfg.gravity*rise)+cfg.gravity/cfg.simHz);
    }
    if (reach>1 && !p.onGround && p.vy>0) p.barReach=reach-1;
    return;
  }
  const facing=Math.cos((cmd.yaw ?? p.yaw)*Math.PI/180)<0 ? -1 : 1;
  const angle=Math.atan2(facing*dz,dy);
  const speed=clamp((facing*p.vz*Math.cos(angle)+p.vy*Math.sin(angle))/bar.length,-3.2,3.2);
  clearFootwork(p);
  for (const key of ['swimming','poolJump','leapt','landingHit','climbYaw','postureWindow',
    'layoutT','proneT','sitting','freeWalk','ragAmount','obbyRide']) delete p[key];
  p.onGround=false;
  p.crouchT=0;
  p.footButtons=cmd.buttons || 0;
  orbit(p,{angle,speed,facing,tap:0,arc:0,giants:0},cfg);
}

function release(p,g,cmd,cfg,launch) {
  delete p.highBar;
  p.barCooldown=bar.cooldown;
  if (!launch) {
    p.vz*=.28;
    p.vy=Math.min(0,p.vy);
    return p;
  }
  // A tap through the shoulders adds to the tangent. At the bottom
  // it sends you across the bowl, a quarter turn later it sends you up.
  const power=swingPower(g), tap=1+.5*power;
  p.vz*=tap;
  p.vy=p.vy*tap+2.2;
  p.leapt=true;
  if (power<.45) return p;

  // Join the existing open flip at the exact angle of release. Spot
  // the feet before the deck on a short flight, or before splashdown.
  const sign=Math.sign(g.speed) || Math.sign(g.angle) || 1;
  const progress=(sign*g.angle/TAU+1)%1;
  const height=Math.max(0,p.y-cfg.eyeHeight-WALK.y);
  const flight=(p.vy+Math.sqrt(p.vy*p.vy+2*cfg.gravity*height))/cfg.gravity;
  const turn=(1-progress)*TAU/Math.max(4,Math.abs(g.speed)*.78);
  p.footTrick=sign>0 ? 'backflip' : 'frontflip';
  p.footStartSeq=cmd.seq;
  p.footFrames=0;
  p.flipOpen={at:0,t0:progress,twist:0,bar:g.facing,barSide:p.x>0?-1:1};
  p.flipTicks=Math.max(2,Math.round(Math.min(turn,flight*.93)*cfg.simHz));
  p.flipHeading=-sign*g.facing>0 ? 0 : Math.PI;
  return p;
}

export function stepHighBar(player,cmd,fixed,cfg) {
  const g=player.highBar;
  const p={...player,yaw:cmd.yaw ?? player.yaw,pitch:cmd.pitch ?? player.pitch};
  if (!cmd.noInput) p.footButtons=cmd.buttons || 0;
  const letGo=drop(cmd) || !freeHands(p) || !fixed.some(b=>b.highBar);
  if (letGo || jump(player,cmd)) return release(p,g,cmd,cfg,!letGo);

  // A driven pendulum. A steady push from rest just shifts equilibrium.
  // Each reversal at the end of a swing adds work. Once over the top a
  // steady torque in the direction of travel pays for friction each lap.
  const push=cmd.noInput ? 0 : clamp(cmd.fwd || 0,-1,1);
  const dt=1/cfg.simHz, drive=bar.drive*push-bar.drag*g.speed;
  const halfStep=g.speed+(drive-gravity*Math.sin(g.angle))*dt/2;
  const delta=halfStep*dt;
  let angle=g.angle+delta;
  if (angle>Math.PI) angle-=TAU;
  if (angle< -Math.PI) angle+=TAU;
  const speed=halfStep+(drive-gravity*Math.sin(angle))*dt/2;
  // Limit total energy, not angular velocity. Even the fastest giant
  // slows through handstand and accelerates under the bar.
  const limit=Math.sqrt(2*(bar.reserve+gravity*(1+Math.cos(angle))));
  const reversed=g.speed*speed<0;
  let arc=reversed ? 0 : g.arc+delta, giants=reversed ? 0 : g.giants;
  if (Math.abs(arc)>=TAU) {
    arc-=Math.sign(arc)*TAU;
    giants++;
  }
  const tap=g.tap+(push-g.tap)*Math.min(1,dt*9);
  return orbit(p,{angle,speed:clamp(speed,-limit,limit),facing:g.facing,tap,arc,giants},cfg);
}
