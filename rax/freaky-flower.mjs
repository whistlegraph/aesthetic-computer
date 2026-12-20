// FF 0 is the sign on the stone. The simulation and the view always pose
// the same painted strokes for each of the living sculptures.
import { FLOWER_COUNT, flowerModel, flowerLevel } from './flower-cast.mjs';
import { finishFlower, skinFlower, glowFlower, plainFlower } from './flower-finish.mjs';
export { FLOWER_COUNT, flowerTitle } from './flower-cast.mjs';
import { WINDUP, flowerPose, flowerRig, parts as names } from './flower-rig.mjs';

// Retain the original event and loan identifiers for recordings.
export const FLOWER_KIND = 'ff80';
export const FLOWER_GUN = 'house-ff80-smg-';
export const RESET_SECONDS = 12, IDLE_SECONDS = 60;
export const isFlowerGun = id => !!id?.startsWith(FLOWER_GUN);
const FACE = 3, STEM = 4, FALL_SECONDS = 3.5;
export const FIRE_SPEED = 13, FIRE_RADIUS = .35, FIRE_DAMAGE = 36;
export const FLOWER_HP = [12, 12, 12, 18, 6]; // unnumbered FF 80 tapes

// Lower numbers have a slower dodge. Add an alternating flank on FF 5,
// both flanks on FF 9, then a quick second inhale from FF 13 on.
const rounds=Array.from({length:FLOWER_COUNT+1},(_,n)=>{
  if (!n) return {hp:FLOWER_HP,speed:FIRE_SPEED,damage:FIRE_DAMAGE,windup:WINDUP,wait:1.15,first:1.1};
  const k=flowerLevel(n)-1, petal=5+Math.ceil(k*2/3);
  return {
    hp:[petal,petal,petal,9+k+Math.floor(k/4),3+Math.floor(k/3)],
    speed:11+.64*k, damage:24+2*k, windup:.99-.029*k,
    wait:1.15-.043*k, first:1.24-.021*k,
  };
});
export const flowerStats = f => rounds[f.number || 0];
const numbers = Array.from({length:FLOWER_COUNT}, (_,i)=>i+1);
// The player at the stone draws for the whole room. Finish their collection
// in random order, then keep the entire cast available for rematches.
export function drawFlowerNumber(progress, last, random = Math.random) {
  let pool = numbers;
  if (progress) {
    const {fought, beaten} = progress;
    const skip = fought.length < FLOWER_COUNT ? fought : beaten;
    if (skip.length < FLOWER_COUNT) pool = numbers.filter(n=>!skip.includes(n));
  }
  if (pool.length > 1 && last) pool = pool.filter(n=>n!==last);
  return pool[Math.floor(random()*pool.length)];
}
export const plantFlower = (startedAt,number=1) => ({
  startedAt,number,hp:[...rounds[number].hp],hit:names.map(() => null),
});
export function flowerSize(f, time) {
  const t = Math.max(0, Math.min(1, (time - f.startedAt - .14) / .68));
  return t*t*(3-2*t);
}
export function flowerMouth(f,time,frame) {
  const rig=frame?.f===f && frame.time===time ? frame.rig : flowerRig(flowerPose(f,time),time);
  const {x,y,z}=rig.mouth, size=flowerSize(f,time);
  // The greeting starts before the sprout reaches its full height.
  return size===1 ? rig.mouth : {x:x*size,y:y*size,z:z*size+5.73*(1-size)};
}
export function flowerStage({hp}) {
  if (hp[0] || hp[1] || hp[2]) return 'petals';
  return hp[FACE] ? 'face' : hp[STEM] ? 'stem' : 'down';
}
export const resetAt = f => flowerStage(f) === 'down' ? f.hit[STEM] + (f.number ? FALL_SECONDS : RESET_SECONDS) :
  Math.max(f.startedAt,...f.hit) + IDLE_SECONDS;
export function strikeFlower(f, part, seconds) {
  if (!f.hp[part] || flowerStage(f) !== (part < FACE ? 'petals' : names[part])) return f;
  const hp = [...f.hp], hit = [...f.hit];
  hp[part]--;
  hit[part] = seconds;
  const next = { ...f, hp, hit };
  // One shared cue for the jaw and the voice, even across a burst of
  // hits from several players. Leave the greeting and final fall clear.
  if (f.number && hp[FACE] && seconds-f.startedAt>1.55 && seconds-(f.protest?.at??-Infinity)>1.65)
    next.protest={at:seconds, line:f.protest?.line===0 || !f.protest && part===FACE ? 1 : 0};
  if (!hp[part]) {
    // A detached stroke keeps the pose at separation, even as the head turns.
    next.breaks = {...f.breaks, [part]:flowerPose(f,seconds)};
    // Once only the stem is left the fight is harmless, even if a
    // previous fan was still crossing the court when the face broke.
    if (part >= FACE) {
      delete next.charge;
      delete next.ball;
      delete next.older;
    }
  }
  return next;
}

// Send the break pose only as long as the detached ink is visible.
export function flowerFrame(f,time) {
  if (!f.breaks) return f;
  const {breaks,...frame} = f;
  for (const i in breaks) if (time-f.hit[i] < FALL_SECONDS) (frame.breaks ??= {})[i]=breaks[i];
  return frame;
}

export function fireDirections(ball) {
  return ball.flanks ? [ball.dir,...ball.flanks] : [ball.dir];
}
export const fireballAt = (ball,time,dir=ball.dir) => {
  const d = Math.max(0,time-ball.at)*(ball.speed ?? FIRE_SPEED);
  return {x:ball.x+d*dir.x, y:ball.y+d*dir.y, z:ball.z+d*dir.z};
};

export function flowerVolley(f,aim,mouth,time) {
  const x=aim.x-mouth.x, y=aim.y-mouth.y, z=aim.z-mouth.z;
  const horizontal=Math.hypot(x,z)||1;
  const direction=offset=>{
    const dx=x-z*offset/horizontal, dz=z+x*offset/horizontal;
    const d=Math.hypot(dx,y,dz)||1;
    return {x:dx/d,y:y/d,z:dz/d};
  };
  const ball={...mouth,at:time,seat:aim.seat,dir:direction(0),speed:flowerStats(f).speed};
  if (aim.radius) ball.radius=aim.radius;
  // Leave room for a quarter-second sidestep between the two nearest shots.
  const gap=f.number>=5 ? 4.65-.09*Math.min(5,Math.max(0,f.number-9)) : 0;
  if (gap) {
    ball.flanks=f.number>=9 ? [direction(-gap),direction(gap)] :
      [direction(f.volley%2 ? -gap : gap)];
  }
  // Wait for the spread to cross the warned spot before asking that
  // player to dodge back. A high shot may keep flying long after this.
  ball.crossing=time+Math.hypot(x,y,z,gap)/ball.speed;
  return ball;
}

// The eyes lead. Bend the stem behind them and take turns in seat order.
// Commit to a spot at the start of the inhale. Movement after that can dodge.
export function trackFlower(f,players,time,dt,waterLevel=0) {
  if (!players.length) {
    if (!f.gaze && !f.charge && !f.ball && !f.older) return f;
    const next = {...f};
    delete next.gaze;
    delete next.charge;
    delete next.ball;
    delete next.older;
    return next;
  }
  if (!f.hp[FACE]) return f;
  const follow = f.charge?.seat ?? (time-f.spit<.22 ? f.last : null);
  const within = p=>Math.hypot(p.x-.13,p.z-5.73)<26;
  // One borrower skating away must not hold up the whole room. Finish
  // an announced shot, then rotate among players still in reach.
  const p = players.find(p => p.seat === follow) ||
    players.find(p => p.seat > (f.last ?? -1) && within(p)) ||
    players.find(within) || players[0];
  const aim = f.charge?.seat === p.seat ? f.charge : p;
  // Commit only the shot. The neck and pupils still follow a sidestep.
  const x = p.x-.13, z = 5.73-p.z;
  const yaw = f.gaze?.yaw || 0, pitch = f.gaze?.pitch || 0;
  const delta = Math.atan2(x,z)-yaw;
  const turn = Math.atan2(Math.sin(delta),Math.cos(delta));
  const reach = Math.hypot(x,z), tuck = f.gaze?.tuck || 0;
  const pull = Math.min(4,Math.max(0,5.5-reach));
  const nod = Math.max(-1.15, Math.atan2(p.y-5.95,Math.max(.1,reach+pull-3.6)));
  const gaze = {seat:p.seat, x:p.x,y:p.y,z:p.z, tuck:tuck+dt*8*(pull-tuck),
    yaw:yaw+dt*Math.max(-4,Math.min(4,turn*8)), pitch:pitch+dt*8*(nod-pitch)};
  const next = {...f,gaze}, stats=flowerStats(f);
  if (f.charge && aim !== f.charge) delete next.charge;
  if (next.charge) {
    if (time+1e-6 < aim.at+(aim.windup ?? WINDUP)) return next;
    const mouth = flowerRig(flowerPose(next,time),time).mouth;
    // A stray flank can still be in flight over the rim. Finish sweeping
    // it independently so a long miss never holds the next note.
    if (f.ball) next.older = [...(f.older||[]),f.ball];
    next.ball = flowerVolley(f,aim,mouth,time);
    next.volley = (f.volley||0)+1;
    next.spit = time;
    next.last = p.seat;
    delete next.charge;
  } else {
    const quick = f.number>=13 && f.volley%2;
    const wait = stats.wait*(quick ? .58 : flowerStage(f)==='face' ? .75 : 1);
    const ready = f.spit == null ? f.startedAt+stats.first : f.spit+wait;
    if (f.ball?.seat===p.seat && time<f.ball.crossing) return next;
    if (time+1e-6 >= ready && Math.abs(turn)<.32 && reach<26) {
      // Wading cuts a quarter-second sidestep to about 60 cm. Warn
      // earlier and keep the smaller ember the same size in both views.
      const wet=p.swimming || waterLevel>0 && p.y<waterLevel+1.38;
      const windup=stats.windup*(quick ? .82 : 1)+(wet ? .27 : 0);
      next.charge={at:time,windup,seat:p.seat,x:p.x,y:p.y-.62,z:p.z};
      if (wet) next.charge.radius=.15;
    }
  }
  return next;
}

function paintPart(rig,f,i,time) {
  const flash=f.hit[i]!=null && time-f.hit[i]<.07;
  return rig.part(i,flash,1-f.hp[i]/flowerStats(f).hp[i]);
}

function target(part, index, exposed, max, margin, ink) {
  const v = part.mesh, mesh = new Float32Array(v.length/2);
  const box = {xMin:Infinity, yMin:Infinity, zMin:Infinity, xMax:-Infinity, yMax:-Infinity, zMax:-Infinity};
  for (let k=0,j=0; k<v.length; k+=6,j+=3) {
    const x = mesh[j] = v[k];
    const y = mesh[j+1] = v[k+1];
    const z = mesh[j+2] = v[k+2];
    box.xMin=Math.min(box.xMin,x); box.xMax=Math.max(box.xMax,x);
    box.yMin=Math.min(box.yMin,y); box.yMax=Math.max(box.yMax,y);
    box.zMin=Math.min(box.zMin,z); box.zMax=Math.max(box.zMax,z);
  }
  const [x,y,z] = part.anchor;
  const name = names[index];
  const collider={box,mesh};
  if (ink) ink.push({box,mesh});
  if (exposed && margin) {
    collider.margin=margin;
    collider.ink=ink;
    collider.box={xMin:box.xMin-margin,xMax:box.xMax+margin,
      yMin:box.yMin-margin,yMax:box.yMax+margin,zMin:box.zMin-margin,zMax:box.zMax+margin};
  }
  return {id:'flower:'+name, name:index<FACE ? name+' petal' : name,
    flowerPart:index, exposed, max, material:'glass',
    x, y, z, box:collider.box, collider};
}

export function flowerTargets(f, time, frame) {
  // Keep the opening gesture free of hits until the sculpture is in place.
  if (flowerSize(f,time) < 1 || !f.hp[STEM]) return [];
  const stage = flowerStage(f), targets = [];
  const pose=flowerPose(f,time), rig=flowerRig(pose,time);
  const model=f.number && flowerModel(f.number), ink=model ? [] : null;
  // The client poses these same triangles for aim and for the camera.
  // Share one frame, never a previous tick or a server snapshot's ink.
  if (frame) Object.assign(frame,{f,time,pose,rig,parts:[]});
  names.forEach((name,i) => {
    if (!f.hp[i]) return;
    const part=frame ? paintPart(rig,f,i,time) : rig.part(i);
    if (frame) frame.parts[i]=part;
    targets.push(target(part,i,stage===(i<FACE ? 'petals' : name),flowerStats(f).hp[i],
      model && model.parts[i].margin,ink));
  });
  return targets;
}

// One floor collision for the low end of the ribbon. Rounds use the triangles.
const rooted = new WeakMap();
export const flowerFoot = { xMin:-.46, xMax:.69, yMin:0, yMax:2.05, zMin:5.67, zMax:5.79 };
export function inFlowerFoot(box) {
  return box.xMax > flowerFoot.xMin && box.xMin < flowerFoot.xMax &&
    box.yMax > flowerFoot.yMin && box.yMin < flowerFoot.yMax &&
    box.zMax > flowerFoot.zMin && box.zMin < flowerFoot.zMax;
}
export function flowerWalls(walls, f) {
  if (!f?.rooted || !f.hp[STEM]) return walls;
  if (!rooted.has(walls)) rooted.set(walls, [...walls, flowerFoot]);
  return rooted.get(walls);
}

// Broken petals fall whole. The face and stem come apart along the original
// changes of ink. Sample from the break time so late joiners see the same fall.
const detached = new WeakMap();
function fragments(f,i) {
  // Recordings made before the rig only have the hit times.
  const pose = f.breaks?.[i] || flowerPose(f,f.hit[i]);
  if (detached.has(pose)) return detached.get(pose);
  const {mesh,ends} = flowerRig(pose,f.hit[i]).part(i,false,1);
  const pieces = (i < FACE ? [mesh.length] : ends).map((end,j) => {
    const v = mesh.subarray(ends[j-1] || 0,end);
    const middle=[0,0,0];
    for (let k=0; k<v.length; k+=6)
      for (let a=0; a<3; a++) middle[a]+=v[k+a]/(v.length/6);
    const local=v.map((n,k) => k%6 < 3 ? n-middle[k%6] : n);
    let depth=0;
    for (let k=2; k<local.length; k+=6) depth=Math.max(depth, local[k]);
    return {x:middle[0],y:middle[1],z:middle[2],mesh:plainFlower(local),rest:depth+.01};
  });
  detached.set(pose,pieces);
  return pieces;
}
function fall(draw, f, i, age, burn) {
  const pieces=fragments(f,i);
  for (const [j,piece] of pieces.entries()) {
    const t = age - (i===STEM ? (pieces.length-j)*Math.min(.012,.48/pieces.length) : 0);
    const u = Math.max(0,t), k = i*13+j*7;
    const {x,y} = piece;
    const vx = i===0 ? 2 : i===2 ? -2 : 1.7*Math.sin(k+1);
    const vy = i===STEM ? .6 : 1.6 + .65*Math.sin(k);
    const vz = -1.4 + Math.cos(k*2);
    const land = (vy+Math.sqrt(vy*vy+2*9.81*Math.max(0,y-piece.rest)))/9.81;
    const flight = Math.min(u, land), after = Math.max(0,u-land);
    const bounce = Math.max(0,after*(1.5-4.905*after));
    const size = Math.min(1,Math.max(0,(land+1.05-u)*2));
    if (!size) continue;
    const spin = (i % 2 ? -1 : 1) * (2.2 + Math.cos(k)) * flight;
    const px=x+vx*flight, py=Math.max(piece.rest,y+vy*flight-4.905*flight*flight)+bounce, pz=piece.z+vz*flight;
    draw(piece.mesh,px,py,pz,spin,Math.PI/2*flight/land,size,spin);
    if (burn && j===0 && age<1.05) burn(px,py,pz,1-age/1.05,i);
  }
}

export function drawFlower(draw, f, time, eye, {frame,shaders,pulse,burn}={}) {
  const size = flowerSize(f,time);
  if (!size) return;
  const z = 5.73*(1-size); // The bottom stroke stays planted as the flower grows.
  const ready=frame?.f===f && frame.time===time;
  const pose=ready ? frame.pose : flowerPose(f,time), rig=ready ? frame.rig : flowerRig(pose,time);
  names.forEach((_,i) => {
    const age = f.hit[i] == null ? Infinity : Math.max(0,time-f.hit[i]);
    if (!f.hp[i]) {
      if (age < FALL_SECONDS) fall(draw,f,i,age,burn);
      return;
    }
    const flash=age<.07;
    const {mesh,marks,anchor}=ready ? frame.parts[i] : paintPart(rig,f,i,time);
    if (burn && f.hit[i]!=null) {
      const damage=1-f.hp[i]/flowerStats(f).hp[i];
      const heat=Math.min(1,damage+.42*Math.max(0,1-age/.42));
      burn(...anchor,heat,i);
      // Spread to more of the original stroke as the part loses health.
      for (let j=1;j<=damage*4;j++) {
        const k=6*Math.floor(mesh.length/6*((.382*j+.27*i)%1));
        burn(mesh[k],mesh[k+1],mesh[k+2],heat*.72,i+5*j);
      }
    }
    if (f.number && eye && !flash) {
      const part=flowerModel(f.number).parts[i];
      if (shaders) skinFlower(mesh,part,pose,pulse);
      else finishFlower(mesh,part.runs,pose,rig.mouth,eye);
    } else if (eye && shaders) {
      if (flash) glowFlower(mesh);
      else plainFlower(mesh); // Unnumbered recordings have no pattern coordinates.
      if (marks) plainFlower(marks);
    }
    draw(mesh,0,0,z,0,0,size,0);
    if (marks) draw(marks,0,0,z,0,0,size,0);
  });
  return rig.mouth;
}
