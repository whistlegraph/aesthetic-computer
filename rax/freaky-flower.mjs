// FF 0 is the sign on the stone. The simulation and the view always pose
// the same painted strokes for each of the sixteen living sculptures.
import { FLOWER_COUNT, flowerModel } from './flower-cast.mjs';
import { finishFlower } from './flower-finish.mjs';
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

// The first few fights teach the dodge. Add an alternating flank on FF 5,
// both flanks on FF 9, then narrow the gaps as the volleys speed up.
const rounds=Array.from({length:FLOWER_COUNT+1},(_,n)=>{
  if (!n) return {hp:FLOWER_HP,speed:FIRE_SPEED,damage:FIRE_DAMAGE,windup:WINDUP,wait:1.15,first:1.1};
  const k=n-1, petal=4+Math.ceil(k/2);
  return {
    hp:[petal,petal,petal,8+k,3+Math.floor(k/3)],
    speed:10.5+.6*k, damage:24+2*k, windup:1.05-.032*k,
    wait:1.38-.058*k, first:1.25-.022*k,
  };
});
export const flowerStats = f => rounds[f.number || 0];
export const nextFlower = f => f.number && f.number<FLOWER_COUNT ? f.number+1 : null;
export const plantFlower = (startedAt,number=1) => ({
  startedAt,number,hp:[...rounds[number].hp],hit:names.map(() => null),
});
export function flowerSize(f, time) {
  const t = Math.max(0, Math.min(1, (time - f.startedAt - .14) / .68));
  return t*t*(3-2*t);
}
export function flowerStage({hp}) {
  if (hp[0] || hp[1] || hp[2]) return 'petals';
  return hp[FACE] ? 'face' : hp[STEM] ? 'stem' : 'down';
}
export const resetAt = f => flowerStage(f) === 'down' ? f.hit[STEM] + (nextFlower(f) ? FALL_SECONDS : RESET_SECONDS) :
  Math.max(f.startedAt,...f.hit) + IDLE_SECONDS;
export function strikeFlower(f, part, seconds) {
  if (!f.hp[part] || flowerStage(f) !== (part < FACE ? 'petals' : names[part])) return f;
  const hp = [...f.hp], hit = [...f.hit];
  hp[part]--;
  hit[part] = seconds;
  const next = { ...f, hp, hit };
  if (!hp[part]) {
    // A detached stroke keeps the pose at separation, even as the head turns.
    next.breaks = {...f.breaks, [part]:flowerPose(f,seconds)};
    if (part === FACE) delete next.charge;
    if (part === STEM) delete next.ball;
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
  if (f.number>=5) {
    const gap=4.65-.09*Math.max(0,f.number-9);
    ball.flanks=f.number>=9 ? [direction(-gap),direction(gap)] :
      [direction(f.volley%2 ? -gap : gap)];
  }
  return ball;
}

// The eyes lead. Bend the stem behind them and take turns in seat order.
// Commit to a spot at the start of the inhale. Movement after that can dodge.
export function trackFlower(f,players,time,dt) {
  if (!players.length) {
    if (!f.gaze && !f.charge && !f.ball) return f;
    const next = {...f};
    delete next.gaze;
    delete next.charge;
    delete next.ball;
    return next;
  }
  if (!f.hp[FACE]) return f;
  const p = players.find(p => p.seat === f.charge?.seat) ||
    players.find(p => p.seat > (f.last ?? -1)) || players[0];
  const aim = f.charge?.seat === p.seat ? f.charge : p;
  const x = aim.x-.13, z = 5.73-aim.z;
  const yaw = f.gaze?.yaw || 0, pitch = f.gaze?.pitch || 0;
  const delta = Math.atan2(x,z)-yaw;
  const turn = Math.atan2(Math.sin(delta),Math.cos(delta));
  const reach = Math.hypot(x,z), tuck = f.gaze?.tuck || 0;
  const pull = Math.min(4,Math.max(0,5.5-reach));
  const nod = Math.max(-1.15, Math.atan2(aim.y-5.95,Math.max(.1,reach+pull-3.6)));
  const gaze = {seat:p.seat, x:p.x,y:p.y,z:p.z, tuck:tuck+dt*8*(pull-tuck),
    yaw:yaw+dt*Math.max(-3,Math.min(3,turn*6)), pitch:pitch+dt*6*(nod-pitch)};
  const next = {...f,gaze}, stats=flowerStats(f);
  if (f.charge && aim !== f.charge) delete next.charge;
  if (next.charge) {
    if (time+1e-6 < aim.at+(aim.windup ?? WINDUP) || f.ball) return next;
    const mouth = flowerRig(flowerPose(next,time),time).mouth;
    next.ball = flowerVolley(f,aim,mouth,time);
    next.volley = (f.volley||0)+1;
    next.spit = time;
    next.last = p.seat;
    delete next.charge;
  } else {
    const ready = f.spit == null ? f.startedAt+stats.first : f.spit+stats.wait*(flowerStage(f)==='face' ? .75 : 1);
    if (!f.ball && time+1e-6 >= ready && Math.abs(turn)<.32 && reach<26)
      next.charge = {at:time,windup:stats.windup,seat:p.seat,x:p.x,y:p.y-.62,z:p.z};
  }
  return next;
}

function target(part, index, exposed, max) {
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
  return {id:'flower:'+name, name:index<FACE ? name+' petal' : name,
    flowerPart:index, exposed, max, material:'glass',
    x, y, z, box, collider:{box,mesh}};
}

export function flowerTargets(f, time) {
  // Keep the opening gesture free of hits until the sculpture is in place.
  if (flowerSize(f,time) < 1 || !f.hp[STEM]) return [];
  const stage = flowerStage(f), targets = [];
  const rig = flowerRig(flowerPose(f,time),time);
  names.forEach((name,i) => {
    if (f.hp[i]) targets.push(target(rig.part(i), i, stage === (i < FACE ? 'petals' : name), flowerStats(f).hp[i]));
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
  const {mesh,ends} = flowerRig(pose,f.hit[i]).part(i);
  const pieces = (i < FACE ? [mesh.length] : ends).map((end,j) => {
    const v = mesh.subarray(ends[j-1] || 0,end);
    const middle=[0,0,0];
    for (let k=0; k<v.length; k+=6)
      for (let a=0; a<3; a++) middle[a]+=v[k+a]/(v.length/6);
    const local=v.map((n,k) => k%6 < 3 ? n-middle[k%6] : n);
    let depth=0;
    for (let k=2; k<local.length; k+=6) depth=Math.max(depth, local[k]);
    return {x:middle[0],y:middle[1],z:middle[2],mesh:local,rest:depth+.01};
  });
  detached.set(pose,pieces);
  return pieces;
}
function fall(draw, f, i, age) {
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
    draw(piece.mesh, x+vx*flight, Math.max(piece.rest,y+vy*flight-4.905*flight*flight)+bounce,
      piece.z+vz*flight, spin, Math.PI/2*flight/land, size, spin);
  }
}

export function drawFlower(draw, f, time, eye) {
  const size = flowerSize(f,time);
  if (!size) return;
  const z = 5.73*(1-size); // The bottom stroke stays planted as the flower grows.
  const pose=flowerPose(f,time), rig=flowerRig(pose,time);
  names.forEach((_,i) => {
    const age = f.hit[i] == null ? Infinity : Math.max(0,time-f.hit[i]);
    if (!f.hp[i]) {
      if (age < FALL_SECONDS) fall(draw,f,i,age);
      return;
    }
    const {mesh,marks} = rig.part(i,age < .07);
    if (f.number && eye && age>=.07) finishFlower(mesh,flowerModel(f.number).parts[i].runs,pose,rig.mouth,eye);
    draw(mesh,0,0,z,0,0,size,0);
    if (marks) draw(marks,0,0,z,0,0,size,0);
  });
  return rig.mouth;
}
