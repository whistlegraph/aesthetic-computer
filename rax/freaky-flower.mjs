// ff 80 • Low Poly. A sculpture rooted in the room. The server sends five
// hit counts and their last hit times. Both sides pose the original ribbons.
import { ff80 } from './ff80-mesh.mjs';

export const FLOWER_KIND = 'ff80';
export const FLOWER_GUN = 'house-ff80-smg-';
export const RESET_SECONDS = 12, IDLE_SECONDS = 60;
export const isFlowerGun = id => !!id?.startsWith(FLOWER_GUN);
const names = ['left', 'top', 'right', 'face', 'stem'];
// Leave room in one SMG clip for rounds still travelling as a petal breaks.
export const FLOWER_HP = [3, 3, 3, 5, 3];
const FACE = 3, STEM = 4;

export const plantFlower = startedAt => ({startedAt, hp:[...FLOWER_HP], hit:names.map(() => null)});
export function flowerSize(f, time) {
  const t = Math.max(0, Math.min(1, (time - f.startedAt - .14) / .68));
  return t*t*(3-2*t);
}
export function flowerStage({hp}) {
  if (hp[0] || hp[1] || hp[2]) return 'petals';
  return hp[FACE] ? 'face' : hp[STEM] ? 'stem' : 'down';
}
export const resetAt = f => flowerStage(f) === 'down' ? f.hit[STEM] + RESET_SECONDS :
  Math.max(f.startedAt,...f.hit) + IDLE_SECONDS;
export function strikeFlower(f, part, seconds) {
  if (!f.hp[part] || flowerStage(f) !== (part < FACE ? 'petals' : names[part])) return f;
  const hp = [...f.hp], hit = [...f.hit];
  hp[part]--;
  hit[part] = seconds;
  return { ...f, hp, hit };
}

// The front of a Wand export looks along +Z. Turn it toward the south
// stone, planting the first stroke in the floor. One unit in AC is 11 m here.
const scale = 11 / 1e5;
const point = (x,y,z) => [-x*scale, (y+33468)*scale, 5.5-z*scale];
function ribbon([ink, ...points]) {
  const rgb = [ink >> 16, ink >> 8 & 255, ink & 255].map(v => v/255);
  const out = [];
  for (let i=0; i+11<points.length; i+=6) {
    for (const k of [0,6,9,0,9,3])
      out.push(...point(points[i+k], points[i+k+1], points[i+k+2]), ...rgb);
  }
  return new Float32Array(out);
}

function centre(vertices) {
  let x=0, y=0, z=0;
  const n = vertices.length/6;
  for (let i=0; i<vertices.length; i+=6) {
    x+=vertices[i]; y+=vertices[i+1]; z+=vertices[i+2];
  }
  return [x/n,y/n,z/n];
}

// Keep the pivots inside the painted face. Lock targets lie on a ribbon,
// including the front fold of the stem, never the hollow middle of the coil.
const pivots = [[-7400,20400,30000],[1800,24700,30100],[6500,20000,31600]];
const anchors = [[-19000,22400,32000],[3000,33200,30600],[17000,18800,31600],[900,18200,34800],[-1000,3600,30400]];
let model;
function sculpture() {
  return model ||= names.map((name,i) => {
    const strips = ff80[name].map(ribbon);
    const vertices = new Float32Array(strips.flatMap(s => [...s]));
    const pivot = point(...(pivots[i] || anchors[i]));
    const flash = vertices.map((v,j) => j % 6 < 3 ? v : .7 + .3*v);
    const marks = name === 'right' && new Float32Array(ff80.marks.flatMap(r => [...ribbon(r)]));
    return { name, vertices, flash, marks, pivot, anchor:point(...anchors[i]),
      pieces: (i < FACE ? [vertices] : strips).map(mesh => {
        const middle = centre(mesh), [x,y,z] = middle;
        const local = mesh.map((v,k) => k%6 < 3 ? v-middle[k%6] : v);
        // At rest the local +Z axis points down into the floor.
        let depth = 0;
        for (let k=2; k<local.length; k+=6) depth = Math.max(depth, local[k]);
        return { x,y,z, mesh:local, rest:depth + .01 };
      }) };
  });
}

// Rigid rotation at the petal base. The three motion strokes in the drawing
// belong to the right petal. Its beat is larger than the other two.
function pose(part, time) {
  const [x,y] = part.pivot;
  const roll = part.name === 'right' ? .18*Math.sin(time*4) :
    part.name === 'left' ? -.075*Math.sin(time*3) :
    part.name === 'top' ? .065*Math.sin(time*3.5) : 0;
  const c = Math.cos(roll), s = Math.sin(roll);
  return { roll, c, s, dx:x-x*c+y*s, dy:y-x*s-y*c };
}

function target(part, index, time, exposed) {
  const {c,s,dx,dy} = pose(part,time);
  const v = part.vertices, mesh = new Float32Array(v.length/2);
  const box = {xMin:Infinity, yMin:Infinity, zMin:Infinity, xMax:-Infinity, yMax:-Infinity, zMax:-Infinity};
  for (let k=0,j=0; k<v.length; k+=6,j+=3) {
    const x = mesh[j] = v[k]*c-v[k+1]*s+dx;
    const y = mesh[j+1] = v[k]*s+v[k+1]*c+dy;
    const z = mesh[j+2] = v[k+2];
    box.xMin=Math.min(box.xMin,x); box.xMax=Math.max(box.xMax,x);
    box.yMin=Math.min(box.yMin,y); box.yMax=Math.max(box.yMax,y);
    box.zMin=Math.min(box.zMin,z); box.zMax=Math.max(box.zMax,z);
  }
  const [x,y,z] = part.anchor;
  return {id:'flower:'+part.name, name:index<FACE ? part.name+' petal' : part.name,
    flowerPart:index, exposed, max:FLOWER_HP[index], material:'glass',
    x:x*c-y*s+dx, y:x*s+y*c+dy, z, box, collider:{box,mesh}};
}

export function flowerTargets(f, time) {
  // Keep the opening gesture free of hits until the sculpture is in place.
  if (flowerSize(f,time) < 1) return [];
  const stage = flowerStage(f), targets = [];
  sculpture().forEach((part,i) => {
    if (f.hp[i]) targets.push(target(part, i, time, stage === (i < FACE ? 'petals' : part.name)));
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
function fall(draw, part, i, when, age) {
  const {c,s,dx,dy,roll} = pose(part,when);
  for (const [j,piece] of part.pieces.entries()) {
    const t = age - (i===STEM ? (part.pieces.length-j)*.012 : 0);
    const u = Math.max(0,t), k = i*13+j*7;
    const x = piece.x*c-piece.y*s+dx, y = piece.x*s+piece.y*c+dy;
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
      piece.z+vz*flight, spin, Math.PI/2*flight/land, size, roll+spin);
  }
}

export function drawFlower(draw, f, time) {
  const size = flowerSize(f,time);
  if (!size) return;
  const z = 5.73*(1-size); // The bottom stroke stays planted as the flower grows.
  sculpture().forEach((part,i) => {
    const age = f.hit[i] == null ? Infinity : Math.max(0,time-f.hit[i]);
    if (!f.hp[i]) {
      if (age < 3.5) fall(draw,part,i,f.hit[i],age);
      return;
    }
    const {dx,dy,roll} = pose(part,time);
    draw(age < .085 ? part.flash : part.vertices, dx*size,dy*size,z,0,0,size,roll);
    if (part.marks) draw(part.marks, dx*size,dy*size,z,0,0,size,roll);
  });
}
