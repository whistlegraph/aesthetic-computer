// The north wall and both turns of the climb are in the ship's coordinates.
// Only the press, the expiry and each climber's foothold go over the wire.
import { HZ, STAGE_HALF, carryPad, eyeHeightOf } from './world.mjs';
import { bowlHeight, BOWL_COURT } from './skate-bowl.mjs';
import { flagstones } from './flagstones.mjs';

// Half a radian to the right of north leaves the silvered tiles intact.
const bearing = -.5;
function northStone() {
  let stone;
  const socket = {u:13.16*Math.sin(bearing), v:13.16*Math.cos(bearing), spacing:1.72, capture([x,y,z], edge) {
    stone = {x,y,z,edge};
  }};
  flagstones(STAGE_HALF, (x,z) => bowlHeight(x,z,STAGE_HALF),
    {court:BOWL_COURT, socket, onlyCell:socket});
  return Object.freeze({...stone, bearing, u:socket.u, v:socket.v, spacing:socket.spacing});
}

export const OBBY_BUTTON = northStone();
export function atObby(p) {
  return !!p?.alive && !p.skyEntry && !p.seaTicks && !p.frozen &&
    Math.hypot(p.x-OBBY_BUTTON.x, p.z-OBBY_BUTTON.z) < 3.2 &&
    Math.abs(p.y-eyeHeightOf(p)-bowlHeight(p.x,p.z,STAGE_HALF)) < 1;
}

const perTurn = 12, rise = 1.36;
// An answering phrase on each half-turn, resolving from B to C at the top.
export const MELODY = Object.freeze([
  43,48,52,50,47,45, 53,57,55,60,59,62,
  64,67,71,69,65,72, 76,81,77,74,79,83, 84,
]);
export const padHz = n => 440*2**((MELODY[n-1]-69)/12);

// Safe first landing. Thorns alternate flanks, then close in from both
// sides. Drawing and collision both read these local tip positions.
function edgeSpikes(i,nx,nz,radius) {
  if (!i || i===2*perTurn || i===5 || i===11) return [];
  const side = [1,-1,-1,1,-1,1][i%6] * (i>=12 ? -1 : 1);
  const offsets = i<4 ? [-.24,.24] : [-.47,0,.47];
  return (i<17 ? [side] : [1,-1]).flatMap(sign => {
    const d = sign*(radius-.36);
    return offsets.map((offset,k)=>({
      x:nx*d+nz*offset, z:nz*d-nx*offset,
      h:.56+i*.021+(k===1 ? .29 : .07*((i+k)%3)), r:.205,
    }));
  });
}
// Leave room for a running jump and the slide after landing. The first
// stone is a shorter hop to the right as you face the switch.
export const SPIRAL = Object.freeze({x:.18*Math.sin(bearing), z:.18*Math.cos(bearing), radius:9.9});
export const STONES = Array.from({length:2*perTurn+1}, (_,i) => {
  const angle = bearing - .32 - i*2*Math.PI/perTurn;
  const nx = Math.sin(angle), nz = Math.cos(angle);
  const x = SPIRAL.x + SPIRAL.radius*nx, z = SPIRAL.z + SPIRAL.radius*nz;
  const y = (i+1)*rise, summit = i === 2*perTurn;
  const climb = i/(2*perTurn), heat = Math.min(1, Math.max(0,(i-6)/13));
  const radius = summit ? 2.25 : 2.11-.42*climb;
  const sway = summit ? 0 : .06+.85*climb**1.65;
  const speed = 2*Math.PI/((6-3.4*climb)*HZ);
  return {x,y,z,n:i+1,angle,nx,nz,radius,heat,sway,speed,summit,spikes:edgeSpikes(i,nx,nz,radius)};
});

// The server, prediction, sound and drawing all use the same room clock.
export function stoneAt(stone,run,tick) {
  const shift = stone.sway*Math.sin((tick-run.startedAt)*stone.speed+stone.n*1.81);
  return {x:stone.x+stone.nx*shift,y:stone.y,z:stone.z+stone.nz*shift,shift};
}

function stoneBox(stone,run,tick) {
  const {x,y,z,shift} = stoneAt(stone,run,tick);
  const {nx,nz,radius:r,n} = stone;
  return {platform:true,obby:n,shift,nx,nz,xMin:x-r,xMax:x+r,zMin:z-r,zMax:z+r,yMin:y-.42,yMax:y};
}

const press = 9, stagger = 11, travel = 24, retreat = 6;
const idle = 75*HZ;
const clamp = t => Math.max(0,Math.min(1,t));
const ease = t => t*t*(3-2*t);

export function buttonDepth(run, tick) {
  if (!run) return 0;
  return ease(clamp(Math.min(tick-run.startedAt,run.until-tick)/press));
}

// Time runs back down the spiral when an unused course folds away.
function phase(run, tick) {
  return Math.min((tick-run.startedAt-press-travel)/stagger,
    (run.until-tick-press-travel)/retreat);
}
export function stoneRise(run, tick, i) {
  const t = Math.min(tick-run.startedAt-press-i*stagger,run.until-tick-press-i*retreat);
  return ease(clamp(t/travel));
}
export function settledStones(run, tick) {
  return run ? Math.max(0, Math.min(STONES.length, 1+Math.floor(phase(run,tick)))) : 0;
}

// All visitors and all commands in a tick share one set of moving walls.
const cache = new WeakMap();
export function obbyWalls(walls, run, tick) {
  const count = settledStones(run,tick);
  if (!count) return walls;
  let entry = cache.get(walls);
  if (entry?.count !== count || entry.tick !== tick || entry.start !== run.startedAt) {
    entry = {count,tick,start:run.startedAt,walls:[...walls,...STONES.slice(0,count).map(s=>stoneBox(s,run,tick))]};
    cache.set(walls,entry);
  }
  return entry.walls;
}

function foothold(p, count, run, tick) {
  const feet = p.y-eyeHeightOf(p), n = Math.round(feet/rise);
  if (n < 1 || n > count || Math.abs(feet-n*rise) > .03) return 0;
  const box = stoneBox(STONES[n-1],run,tick);
  return p.x >= box.xMin && p.x <= box.xMax && p.z >= box.zMin && p.z <= box.zMax ? n : 0;
}

// Sweep the feet between commands. A normal jump can clear the points,
// and a climb up through the underside never meets a hidden hazard.
export function spikeHit(before,p,run,tick) {
  if (!run || !p.alive || before.skyEntry || p.skyEntry) return null;
  const feet = p.y-eyeHeightOf(p), from = before.y-eyeHeightOf(before);
  const n = Math.floor((Math.min(feet,from)+.025)/rise);
  if (n<1 || n>settledStones(run,tick)) return null;
  const stone = STONES[n-1], center = stoneAt(stone,run,tick);
  if (Math.abs(p.x-center.x)>stone.radius+1 || Math.abs(p.z-center.z)>stone.radius+1) return null;
  // Sweep in the moving stone's frame. A rider standing just beside a
  // thorn should never be swept into it by the pad's own displacement.
  if (before.obbyRide?.[0]===n) before = carryPad(before,stoneBox(stone,run,tick));
  const dx = p.x-before.x, dz = p.z-before.z;
  const distance2 = dx*dx+dz*dz;
  for (const spike of stone.spikes) {
    const x=center.x+spike.x, z=center.z+spike.z;
    const t=distance2 ? clamp(((x-before.x)*dx+(z-before.z)*dz)/distance2) : 1;
    const height = from+(feet-from)*t-stone.y;
    if (height>spike.h) continue;
    const reach=.19+spike.r*(1-clamp(height/spike.h));
    if (Math.hypot(x-before.x-t*dx,z-before.z-t*dz)<=reach)
      return {x,y:stone.y+spike.h,z};
  }
  return null;
}

// A visit owns its progress. A new player taking a vacated seat starts fresh.
export class Obby {
  constructor(tick) {
    this.startedAt = tick;
    this.until = tick+idle;
    this.steps = new WeakMap();
  }
  step({seats,tick}) {
    const count = settledStones(this,tick);
    for (const s of seats) {
      if (!s) continue;
      let p = s.player;
      if (!p?.alive || p.skyEntry || p.swimming) { this.steps.delete(s); continue; }
      const prior = this.steps.get(s);
      if (!p.onGround) {
        if (prior) prior.air = true;
        continue;
      }
      // A quiet connection can have no movement commands for several ticks.
      const riding = p.obbyRide?.[0];
      if (riding && riding<=count) s.player = p = carryPad(p,stoneBox(STONES[riding-1],this,tick));
      const n = foothold(p,count,this,tick);
      if (!n) { this.steps.delete(s); continue; }
      if (this.until-tick < 30*HZ) this.until = tick+idle;
      if (prior?.n === n && !prior.air) continue;
      if (n === STONES.length) this.summitAt = tick;
      this.steps.set(s,{n,landed:tick});
    }
  }
  snapshot(seats) {
    const steps = [];
    seats.forEach((s,i) => {
      const step = this.steps.get(s);
      if (step) steps.push([i,step.n,step.air ? null : step.landed]);
    });
    return {startedAt:this.startedAt, until:this.until, steps, summitAt:this.summitAt};
  }
}

export function obbyStep(run, seat) {
  return run?.steps.find(([i]) => i === seat)?.[1] || 0;
}

// Multiple feet on a key make one sustained voice. Keep progress in the
// air without holding down the last key.
export function heldPads(run) {
  const down = new Map();
  for (const [,n,at] of run.steps)
    if (at != null && at > (down.get(n) ?? -1)) down.set(n,at);
  return down;
}
