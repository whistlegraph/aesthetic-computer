// The smaller hull travels alongside Origin. Both centres are fixed in
// deck coordinates. A second jump near the apex clears the channel.
import { WALK } from './bowl-walk.mjs';
import { BOWL_COURT, bowlHeight, bowlRay } from './skate-bowl.mjs';
import { BOWL_TRAMPOLINE } from './trampoline.mjs';

const half = 12.6, outer = 13.5, gap = 7.5, heave = .36;
const x = 0, z = -(WALK.outer + gap + outer);
const lip = bowlHeight(half, 0, half);
// Half the width of the crossing between the two rims.
const lane = 6;
export const TRAMP_BOWL = Object.freeze({ x, z, half, outer, lip, gap, heave, lane });
// Radius and height above the bed, from the coping down to the keel.
export const TRAMP_HULL = [
  [outer,lip], [outer,lip-.2], [outer-.04,lip-.31], [outer-.18,.35],
  [outer-.21,.04], [outer-.5,-2], [outer-2,-4], [0,-5],
];
export function trampRadius(y) {
  if (y >= lip) return outer;
  for (let i=1;i<TRAMP_HULL.length;i++) {
    const [r,h]=TRAMP_HULL[i];
    if (y < h) continue;
    const [a,b]=TRAMP_HULL[i-1];
    return r+(a-r)*(y-h)/(b-h);
  }
  return 0;
}
// The entire flat part of the bowl is sprung, up to the foot of the bank.
// As on the main court, height is relative to the bottom of the bowl.
const ring = .22;
export const TRAMP_BED = Object.freeze({
  ...BOWL_TRAMPOLINE, x, z, half: BOWL_COURT * half / 14 - ring, ring,
  springs: .16, dip: .66, pit: .72, thump: 1.85, returnBoost: 4,
  // More of the bed gives a full rebound, even just inside the bank.
  aimEdge: .02, aimSpan: .4,
});

export function inTrampBowl(px, pz, margin = 0) {
  return (px-x)**2 + (pz-z)**2 <= (outer+margin)**2;
}

// Give a standing jumper room to accelerate again after the glass has
// stopped their run. The same approach works in both directions.
export function trampCrossing(p, feet) {
  return Math.abs(p.x-x) < lane && p.z <= -WALK.inner+.55 && p.z >= z+half-.55 &&
    feet >= WALK.y-.4 && feet <= WALK.y+2;
}

// A broad hull averages out the short chop. The two rims rise together
// with the main deck, with a little independent travel on the long swells.
export function trampHeave(waves) {
  let rise = 0;
  for (const wave of waves) {
    const phase = wave.phase + x*wave.kx + z*wave.kz;
    rise += wave.height * Math.cos(phase) / (1 + (wave.k*half)**2);
  }
  return heave * Math.tanh(rise);
}

// A null heave means the hull is absent. Zero is a level, solid deck.
export const trampFloor = course => course?.trampHeave === null ? null : WALK.y - lip + (course?.trampHeave ?? 0);
export function trampBank(px, pz) {
  return bowlHeight(Math.min(half, Math.hypot(px-x, pz-z)), 0, half);
}

// Resolve the outside wall separately from the bank. A swimmer touching
// the hull can slide around it but cannot be lifted onto the cloth.
export function stopAtTrampHull(before, next, feet, floor, radius) {
  if (floor == null || feet >= floor+lip || (inTrampBowl(before.x,before.z) && before.y >= floor)) return;
  const wall = trampRadius(next.y-floor);
  if (!wall) return;
  const dx = next.x-x, dz = next.z-z, r = Math.hypot(dx,dz);
  if (r >= wall+radius) return;
  if (!r || (before.y < floor && r < wall-radius)) {
    // An ascent from below the keel meets its underside, never the mat.
    next.y = before.y;
    next.vy = Math.min(0,next.vy);
    return;
  }
  const nx = dx/r, nz = dz/r, inward = Math.min(0, next.vx*nx + next.vz*nz);
  next.x = x + (wall+radius)*nx;
  next.z = z + (wall+radius)*nz;
  next.vx -= inward*nx;
  next.vz -= inward*nz;
}

// Never let the open sea show through a compressed bed. The coarse
// triangles at the waterline can span several metres in one stride.
export function trampWater(px, pz, floor, height) {
  if (floor == null || height < floor - TRAMP_BED.pit || !inTrampBowl(px, pz, 2.5)) return height;
  const r = Math.hypot(px-x, pz-z);
  return Math.min(height, floor - TRAMP_BED.pit - .12 + Math.max(0, r-half)*1.7);
}

export function trampRay(origin, dir, max, floor = trampFloor()) {
  if (floor == null || !inTrampBowl(origin.x, origin.z, max)) return null;
  const p = {x:origin.x-x, y:origin.y-floor, z:origin.z-z};
  // Most sights start on the other court. Skip the bank's conical bands
  // unless the ray segment actually reaches the outside cylinder.
  const outside = p.x*p.x+p.z*p.z-outer*outer;
  if (outside > 0) {
    const speed=dir.x*dir.x+dir.z*dir.z, along=p.x*dir.x+p.z*dir.z;
    const disc=along*along-speed*outside;
    if (along>=0 || disc<0) return null;
    const t=(-along-Math.sqrt(disc))/speed, h=p.y+t*dir.y;
    if (t>max) return null;
    if (h<=lip && h>=0) return {t,normal:{x:(p.x+dir.x*t)/outer,y:0,z:(p.z+dir.z*t)/outer}};
  }
  const hit = bowlRay(p, dir, max, half);
  if (dir.y < 0 && p.y >= lip) {
    const t = (lip-p.y)/dir.y;
    const r = Math.hypot(p.x+dir.x*t,p.z+dir.z*t);
    if (t <= (hit?.t ?? max) && r >= half && r <= outer)
      return {t, normal:{x:0,y:1,z:0}};
  }
  return hit;
}
