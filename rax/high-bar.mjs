// The north lip is level with the walk. Measure the orbit at the same
// centre the articulated body turns about (base + .9), not at the eyes.
import { WALK } from './bowl-walk.mjs';
import { jumpsOffBoard } from './bike.mjs';
import { FOOTWORK, clearFootwork } from './footwork.mjs';

const TAU = 2*Math.PI;
const clamp = (x,lo,hi) => Math.max(lo,Math.min(hi,x));
export const HIGH_BAR = Object.freeze({
  x:0, y:WALK.y+2.73, z:WALK.inner, half:2.15, post:.085,
  length:1.08, reach:1.25, reachTicks:25, grip:1.56, cooldown:20,
  stride:.24, strideTicks:16, tuckTicks:12,
  pump:3.5, drive:5.6, drag:.24, reserve:8,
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

const underBar=p=>Math.abs(p.z-bar.z)<=bar.reach && Math.abs(p.x)<=bar.grip;
export function canReachBar(p) {
  return !!p && underBar(p) &&
    p.y>=WALK.y-.1 && p.y<=bar.y+.25 && !p.barCooldown && !p.highBar && !p.flipOpen?.bar && freeHands(p);
}

const jump = (p,c) => !c.noInput && (c.jumpPressed ?? ((c.buttons&1) && !(p.footButtons&1)));
const drop = c => !c.noInput && (c.barDrop || c.rag || c.drop);
const gravity=28/1.5; // Angular acceleration of the extended body (g / equivalent pendulum length).
// Pulling the legs in shortens the effective pendulum. Keep energy in
// extended-body units so folding and opening alone never earns height.
export {gravity as barGravity};
const rate = tuck => 1/Math.sqrt(1-.28*(tuck || 0));
const energy = (angle,speed) => .5*speed*speed+gravity*(1-Math.cos(angle));
export const swingPower = g => Math.min(1,energy(g.angle,g.speed/rate(g.tuck))/(2*gravity));

// Positive rotation carries the feet forward through the bottom (back
// giant). Keep that meaning even when the player looks the other way.
function orbit(p,grip,cfg) {
  const {angle,speed,facing}=grip;
  const z=bar.length*Math.sin(angle), down=bar.length*Math.cos(angle);
  p.highBar=grip;
  p.z=bar.z+facing*z;
  p.y=bar.y+cfg.eyeHeight-.9-down;
  p.vy=speed*z;
  p.vz=facing*speed*down;
  return p;
}

// Remember takeoff through the jump. The hands and the camera start
// reaching only when the jumper actually arrives under the rail.
export function catchHighBar(before,p,cmd,fixed,cfg) {
  if (before.barCooldown) {
    if (before.barCooldown>1) p.barCooldown=before.barCooldown-1;
    else delete p.barCooldown;
    // Buffer a new tap near the end of cooldown the same way feet
    // buffer a jump just before landing. A held release never re-arms.
    if (before.barCooldown>FOOTWORK.jumpBuffer) return;
  }
  const pressed=jump(before,cmd) || (before.onGround && before.footBuffer && p.vy>0);
  if (!pressed && !before.barJump && !before.barReach) return;
  delete p.barJump;
  delete p.barReach;
  if (cmd.bike && !jumpsOffBoard(before,cmd)) return;
  if (drop(cmd) || (cmd.buttons&2) || !freeHands(p) || p.flipOpen?.bar || !fixed.some(b=>b.highBar)) return;
  // At walking speed the head can rise past the rail before the hands
  // get there. Allow the catch on the way down in the same jump.
  const left=pressed ? Math.ceil(2*cfg.jumpVelocity*cfg.simHz/cfg.gravity) : before.barJump || 0;
  // When the slope falls away, a foot can touch the deck one step
  // before the ground or swim flag. Spend a waiting jump there.
  const landed=before.vy<0 && (p.vy===0 || p.onGround || p.swimming);
  if (landed && before.barJump && !p.barCooldown && underBar(p)) {
    // With the stick at rest, push back toward the rail if the deck
    // is rolling away. Keep a directed jump's full momentum.
    if (!cmd.fwd && !cmd.right && p.vz*(p.z-bar.z)>0) p.vz=(bar.z-p.z)*.5;
    p.leapt=true;
    p.onGround=false;
    delete p.swimming;
    p.vy=Math.max(p.vy,cfg.jumpVelocity);
  }
  if (!canReachBar(p)) {
    // Uphill takeoffs can brush the bank or a wave before clearing the lip.
    const reach=Math.min(left,bar.reachTicks), travel=reach*cfg.runSpeed/cfg.simHz;
    if (left>1 && Math.abs(p.z-bar.z)<=bar.reach+travel && Math.abs(p.x)<=bar.grip+travel)
      p.barJump=(p.onGround || p.swimming ? reach : left)-1;
    return;
  }
  const reach=before.barReach || bar.reachTicks;
  const dz=p.z-bar.z, dy=bar.y+cfg.eyeHeight-.9-p.y;
  // At the edge of the reach the hands must meet the rail before the
  // shoulders pass it. Allow one step of travel for a running catch.
  const span=Math.max(bar.length+.1,Math.hypot(dz,.65))+Math.min(.14,Math.abs(p.vz)/cfg.simHz);
  if (Math.hypot(dy,dz)>span) {
    // A breaking wave can take away the normal jump on the same tick
    // the feet leave the bank. Give a reaching jump just enough lift.
    if (p.onGround || p.swimming || (!before.barReach && (before.onGround || before.swimming))) {
      p.leapt=true;
      p.onGround=false;
      delete p.swimming;
    }
    if (p.leapt && !p.onGround) {
      const rise=dy-Math.sqrt(span*span-dz*dz);
      p.vy=Math.max(p.vy,Math.sqrt(2*cfg.gravity*rise)+cfg.gravity/cfg.simHz);
    }
    if (reach>1 && !p.onGround && p.vy>0) {
      p.barReach=reach-1;
      if (left>1) p.barJump=left-1;
    } else if (left>1 && p.vy<=0) {
      // After dropping over the bank, the catch prompt can return
      // before the feet meet the sloping deck or the water.
      p.barJump=Math.min(left,bar.reachTicks)-1;
    }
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
  p.vx=0;
  p.footButtons=cmd.buttons || 0;
  orbit(p,{angle,speed,facing,tap:0,arc:0,giants:0,tuck:0},cfg);
}

// A tap finishes one hand-over-hand step. Both hands plant before the
// next one starts, even if the stick reverses in the middle of a step.
function shimmy(p,g,cmd,cfg) {
  let step=g.shimmy;
  const right=cmd.noInput ? 0 : clamp(cmd.right || 0,-1,1);
  if (!step && Math.abs(right)>.2) {
    const to=clamp(p.x-g.facing*right*bar.stride,-bar.grip,bar.grip);
    if (to!==p.x) step={from:p.x,to,tick:0};
  }
  p.vx=0;
  if (!step) return;
  const {from,to}=step, tick=step.tick+1;
  const x=tick===bar.strideTicks ? to : from+(to-from)*tick/bar.strideTicks;
  p.vx=(x-p.x)*cfg.simHz;
  p.x=x;
  if (tick<bar.strideTicks) return {from,to,tick};
}

function release(p,g,cmd,cfg,launch) {
  delete p.highBar;
  p.barCooldown=bar.cooldown;
  if (!launch) {
    p.vx*=.28;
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
  // The speed is carried for the eye alone: the body keeps its whip as it lets go.
  p.flipOpen={at:0,t0:progress,twist:0,bar:g.facing,tuck:g.tuck,tap:g.tap,speed:g.speed,
    ...(g.shimmy && {shimmy:g.shimmy})};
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

  // From a dead hang it takes about six well-timed reversals to clear
  // the top. At the gold cue, keep full drive for continuous giants.
  const push=cmd.noInput ? 0 : clamp(cmd.fwd || 0,-1,1);
  const fold=cmd.noInput ? 0 : (cmd.buttons&2) ? 1 : -1;
  const tuck=clamp((g.tuck || 0)+fold/bar.tuckTicks,0,1);
  const pace=rate(tuck), prior=g.speed/rate(g.tuck);
  const torque=swingPower(g)>=1 ? bar.drive : bar.pump;
  const dt=pace/cfg.simHz, drive=torque*push-bar.drag*prior;
  const halfStep=prior+(drive-gravity*Math.sin(g.angle))*dt/2;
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
  const tap=g.tap+(push-g.tap)*Math.min(1,9/cfg.simHz);
  const step=shimmy(p,g,cmd,cfg);
  return orbit(p,{angle,speed:pace*clamp(speed,-limit,limit),facing:g.facing,tap,arc,giants,tuck,
    ...(step && {shimmy:step})},cfg);
}
