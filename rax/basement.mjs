import { PLANET } from './planet.mjs';

// The basement uses metres above its own floor. Its upper landing meets the plaza.
export const BASEMENT = 'basement';
export const DEPTH = 4;
export const STAIR = { left: 3.2, right: 5.6, lip: 2.2, end: 6.4, landing: 1.4, steps: 16 };
const { left, right, lip, end, landing, steps } = STAIR;
const tread = (end - lip) / steps;
export const stairHeight = z => DEPTH * Math.max(0, Math.min(steps, Math.ceil((end - z) / tread))) / steps;

const block = (xMin, xMax, zMin, zMax, yMin, yMax, ink) =>
  ({ type: 'box', xMin, xMax, zMin, zMax, yMin, yMax, ink });
const stone = 0x415266, edge = 0x748a98;
export const treads = Array.from({ length: steps }, (_, i) =>
  ({ ...block(left, right, lip + i * tread, lip + (i + 1) * tread, 0, DEPTH * (steps - i) / steps, i % 2 ? stone : edge), stair: true }));
treads.push({ ...block(left, right, landing, lip, 0, DEPTH, edge), stair: true });
export const cellarWalls = [
  block(7.8,8,-8,8,0,DEPTH,stone),
  block(-1.7,7.8,-8,-7.8,0,DEPTH,stone), block(-1.7,7.8,7.8,8,0,DEPTH,stone),
  block(left-0.12,left,lip,end,0,DEPTH+0.35,edge), block(right,right+0.12,lip,end,0,DEPTH+0.35,edge),
  ...[0].map(x => block(x-0.24,x+0.24,-2.25,-1.75,0,DEPTH,edge)),
];
export const ceiling = [
  [-1.7,left,-8,8], [right,8,-8,8], [left,right,-8,landing], [left,right,end,8],
].map(([a,b,c,d]) => ({ ...block(a,b,c,d,DEPTH-0.18,DEPTH,0x354352), ceiling: true }));

export function stairPassage(room, p) {
  if (!p?.alive || p.x < left || p.x > right) return null;
  if (room === 'lobby' && p.z >= lip + 0.06 && p.z < end && p.y <= 2.15)
    return { room: BASEMENT, y: p.y + DEPTH };
  if (room === BASEMENT && p.z >= landing - 0.25 && p.z < lip - 0.06 && p.y >= DEPTH + 1.5)
    return { room: 'lobby', y: Math.max(1.7, p.y - DEPTH) };
  return null;
}

// The inner sea follows the same sphere as the terrain, eight metres below B1.
export const POOL = { water: true, level: -8, bottom: -11 };
export const SEA_HALF = Math.PI * PLANET;
export const deck = { ...block(-1.7,8,-8,8,-0.2,0,stone), stair: true };
export const seaStairs = Array.from({ length: 40 }, (_, i) => {
  const x = deck.xMin - i * 0.38, top = -(i + 1) * 0.24;
  return { ...block(x-0.38,x,3.4,5.4,top-0.14,top,i % 2 ? stone : edge), stair: true };
});
export const berths = [{ x: -14.4, z: 2.65 }, { x: -14.4, z: 6.15 }];
export function mooredBoats(riders) {
  return berths.flatMap((b,i)=>riders.some(p=>p?.boat && Math.hypot(p.x-b.x,p.z-b.z)<1.3) ? [] :
    [{id:'rowboat-'+(i+1),name:'Rowboat',code:'7sl',vehicle:true,...b,y:POOL.level+.1,
      box:{xMin:b.x-.4,xMax:b.x+.4,yMin:POOL.level-.09,yMax:POOL.level+.3,zMin:b.z-.94,zMax:b.z+.94}}]);
}

const plank = (x0, x1, z0, z1, top) => ({ ...block(x0,x1,z0,z1,0,top,0xba956b), stair: true });
export const scaffold = [
  plank(-1.7,-0.35,-3.4,0.8,0.88),
  ...Array.from({length: 4}, (_, i) => plank(-1.7,-0.35,0.8+i*0.4,1.2+i*0.4,0.88-i*0.22)),
];
// Open rail on the scaffold, with a sightline down to the sea.
export const windowFrame = [
  block(-1.78,-1.66,-3.25,-0.38,1.32,1.38,0x438a91),
  ...[-3.25,-0.5].map(z => block(-1.78,-1.66,z,z+0.12,0.88,3.72,0x789398)),
  { ...block(-1.78,-1.66,-3.25,-0.38,3.58,3.72,0x789398), ceiling: true },
];
export const cellarFixtures = [deck, ...seaStairs, ...treads, ...cellarWalls, ...ceiling, ...scaffold, ...windowFrame, POOL];

const abovePool = (p, water = POOL) => p.y > water.level + 1.75 || (p.onGround && p.y > water.level + 0.5);
export const canUseBoat = p => !!p && !abovePool(p) &&
  (p.boat || berths.some(b => Math.hypot(p.x - b.x, p.z - b.z) < 0.86));

// (`water` is the room's: the inner sea's by default, or another's, as the cliff's basin: dive.mjs.)
// 🐬 Jump at the surface leaps a swimmer out of the water (2026-12-13, @jeffrey: "you should be able to jump / butterfly out of the water"): up at `LEAP` m/s, a little more than a jump off stone, and in the air from then (`leapt`) until it comes down to the water again. Wings flap from there (wings.mjs).
export const LEAP = 12;
export function floatInPool(previous, next, cmd, dt, water = POOL, tread = water.level + .48) {
  const pressed = !!(cmd.buttons & 1);
  if (previous.leapt && !next.onGround && (next.vy > 0 || next.y > water.level + 0.48)) {
    next.boat = false; next.swimming = false; next.poolJump = pressed; next.leapt = true;
    return;
  }
  delete next.leapt;
  if (abovePool(next, water)) {
    next.boat = false; next.swimming = false; next.poolJump = pressed;
    return;
  }
  let boat = !!previous.boat;
  if ((cmd.bike || (pressed && !previous.poolJump)) && (boat || (water === POOL && canUseBoat(next)))) boat = !boat;
  next.boat = boat;
  next.swimming = !boat;
  next.poolJump = pressed;
  const diving = (cmd.buttons & 2) || (cmd.fwd > 0.1 && cmd.pitch < -25);
  if (!boat && previous.swimming && pressed && !previous.poolJump && !diving && previous.y > water.level) {
    next.swimming = false; next.leapt = true; next.vy = LEAP; next.onGround = false;
    return;
  }
  if (boat) {
    next.y = previous.y + (water.level + 1.42 - previous.y) * (1 - Math.exp(-dt * 10));
    next.vy = (next.y - previous.y) / dt;
  } else {
    // Keep the incoming vertical momentum. Drag and buoyancy arrest a fall, then lift
    // the swimmer. Holding dive moves the resting depth down with each stroke.
    const bed = water.bottom + 1.55;
    const target = diving ? Math.max(bed, Math.min(water.level - 0.45, previous.y - 0.50)) : tread;
    const omega = 6.5, displacement = previous.y - target;
    const velocity = Math.max(-48, Math.min(12, previous.vy || 0));
    const b = velocity + omega * displacement, decay = Math.exp(-omega * dt);
    const floor = Math.max(bed, next.onGround ? next.y : -Infinity);
    next.y = Math.max(floor, target + (displacement + b * dt) * decay);
    next.vy = (velocity - omega * b * dt) * decay;
    if (next.y <= floor) next.vy = Math.max(0, next.vy);
  }
  next.onGround = false;
}
