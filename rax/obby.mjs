// The north wall and both turns of the climb are in the ship's coordinates.
// Only the press, the expiry and each climber's foothold go over the wire.
import { HZ, STAGE_HALF, eyeHeightOf } from './world.mjs';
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
// Leave room for a running jump and the slide after landing. The first
// stone is a shorter hop to the right as you face the switch.
export const SPIRAL = Object.freeze({x:.18*Math.sin(bearing), z:.18*Math.cos(bearing), radius:10.5});
export const STONES = Array.from({length:2*perTurn+1}, (_,i) => {
  const angle = bearing - .32 - i*2*Math.PI/perTurn;
  const x = SPIRAL.x + SPIRAL.radius*Math.sin(angle);
  const z = SPIRAL.z + SPIRAL.radius*Math.cos(angle);
  const y = (i+1)*rise, summit = i === 2*perTurn;
  const radius = summit ? 2.25 : i%6 === 0 ? 2 : 1.88;
  // A platform catches descending feet and lets jumpers through from below.
  const box = {platform:true, obby:i+1, xMin:x-radius, xMax:x+radius,
    zMin:z-radius, zMax:z+radius, yMin:y-.42, yMax:y};
  return {x,y,z,angle,radius,box,summit};
});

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

// Reuse the room's walls between landings, including for prediction replays.
const cache = new WeakMap();
export function obbyWalls(walls, run, tick) {
  const count = settledStones(run,tick);
  if (!count) return walls;
  let entry = cache.get(walls);
  if (entry?.count !== count) {
    entry = {count, walls:[...walls,...STONES.slice(0,count).map(s => s.box)]};
    cache.set(walls,entry);
  }
  return entry.walls;
}

function foothold(p, count) {
  const feet = p.y-eyeHeightOf(p), n = Math.round(feet/rise);
  if (n < 1 || n > count || Math.abs(feet-n*rise) > .03) return 0;
  const {box} = STONES[n-1];
  return p.x >= box.xMin && p.x <= box.xMax && p.z >= box.zMin && p.z <= box.zMax ? n : 0;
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
      const p = s.player;
      if (!p?.alive || p.skyEntry || p.swimming) { this.steps.delete(s); continue; }
      if (!p.onGround) continue;
      const n = foothold(p,count);
      if (!n) { this.steps.delete(s); continue; }
      if (this.until-tick < 30*HZ) this.until = tick+idle;
      if (n === STONES.length && this.steps.get(s) !== n) this.summitAt = tick;
      this.steps.set(s,n);
    }
  }
  snapshot(seats) {
    const steps = [];
    seats.forEach((s,i) => {
      const n = this.steps.get(s);
      if (n) steps.push([i,n]);
    });
    return {startedAt:this.startedAt, until:this.until, steps, summitAt:this.summitAt};
  }
}

export function obbyStep(run, seat) {
  return run?.steps.find(([i]) => i === seat)?.[1] || 0;
}
