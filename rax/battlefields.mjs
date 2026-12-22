// Two open-air partitions and a sealed pump house. Coordinates are in metres, with +z north. The
// renderer and both simulations use the same boxes, including the undersides
// of the bridges. The low point of each room is its slab at y = 0.
import { FOUNDRY, SILT } from './partitions.mjs';
import { BOWL_TRAMPOLINE } from './trampoline.mjs';

// Blackout is isolated from the lattice and always runs the co-op rules.
export const BLACKOUT = Object.freeze({name:'blackout',key:'blackout',half:13});
export const REVOLVER = Object.freeze({shots:6, reload:1.38, interval:.34});
export const revolverId = id => typeof id==='string' && id.startsWith('house-blackout-');

export const FOUNDRY_MAT = Object.freeze({
  ...BOWL_TRAMPOLINE, half: 2.4, startBoost: 8, returnBoost: 4, maxLaunch: 24,
});

function build(part, height, layout) {
  const boxes = [], starts = [], arches = [];
  function block(surface, x0, x1, z0, z1, bottom, top) {
    boxes.push(Object.freeze({ type:'box', field:surface, xMin:x0, xMax:x1,
      zMin:z0, zMax:z1, yMin:bottom, yMax:top, ...(surface === 'floor' && {slab:true, fieldKey:part.key}) }));
  }
  const h = part.half, edge = h - .5;
  block('floor', -h, h, -h, h, -.6, 0);
  block('wall', -h, -edge, -h, h, 0, height);
  block('wall', edge, h, -h, h, 0, height);
  block('wall', -edge, edge, -h, -edge, 0, height);
  block('wall', -edge, edge, edge, h, 0, height);

  // Each flight rises 30 cm per tread. The run clears a player's radius
  // before the next riser reaches their feet, even at a walking pace.
  function stairs(x0, x1, from, to, count) {
    const z = i => from + (to - from) * i / count;
    for (let i = 0; i < count; i++)
      block('step', x0, x1, Math.min(z(i),z(i+1)), Math.max(z(i),z(i+1)), 0, (i+1)*.3);
  }
  function start(x, z, floor, yaw, pitch = 0) {
    starts.push(Object.freeze({ x, z, floor, yaw, pitch }));
  }
  layout({ block, stairs, start, arches });
  return Object.freeze({
    ...part, boxes:Object.freeze(boxes), slab:boxes[0],
    sun:part===BLACKOUT ? .5 : part===FOUNDRY ? .785 : .395,
    weather:Object.freeze(part===BLACKOUT ? {rain:0,snow:0,cloud:1,wind:0,gust:0,from:0} : part===FOUNDRY
      ? {rain:.66, snow:0, cloud:.83, wind:3, gust:5, from:285}
      : {rain:0, snow:0, cloud:.05, wind:1.2, gust:2, from:155}),
    starts:Object.freeze(starts), arches:Object.freeze(arches),
  });
}

// Foundry. Open bays below a ring of galleries. The bridge crosses the
// north bay, while the split south span leaves the spring open to the sky.
function foundry({block, stairs, start}) {
  const deck = (x0,x1,z0,z1) => block('deck',x0,x1,z0,z1,3.25,3.6);
  deck(-10,10,6.8,10);
  deck(-10,10,-10,-6.8);
  deck(-10,-6.8,-6.8,6.8);
  deck(6.8,10,-6.8,6.8);
  deck(-6.8,6.8,3.2,5.6);
  deck(-6.8,-2.7,-5.6,-3.2);
  deck(2.7,6.8,-5.6,-3.2);
  for (const x of [-8.4,8.4]) for (const z of [-8.4,8.4])
    block('pier',x-1.12,x+1.12,z-1.12,z+1.12,0,3.25);
  stairs(-13.3,-10,-5.2,1.4,12);
  stairs(10,13.3,5.2,-1.4,12);
  deck(-13.3,-10,1.4,4.2);
  deck(10,13.3,-4.2,-1.4);
  block('kiln',-5.8,-3.4,-1.8,1,0,5.9);
  block('kiln',3.4,5.8,-1,1.8,0,5.9);
  block('baffle',.65,4.6,-9,-7,0,2.5);
  block('baffle',-4.6,-.65,7,9,0,2.5);
  block('crate',-9.6,-7.2,-2,0,0,1.25);
  block('crate',7.2,9.6,0,2,0,1.25);
  // The high landings are shortcuts for a rocket or a second bounce.
  block('deck',-5.8,5.8,11.7,15.5,6.35,6.7);
  block('deck',-5.8,5.8,-15.5,-11.7,6.35,6.7);
  block('crate',-1.6,1.6,-9.4,-7.7,3.6,5.5);
  block('crate',-1.6,1.6,7.7,9.4,3.6,5.5);
  block('crate',-9.4,-7.3,1,2.5,3.6,4.85);
  block('crate',7.3,9.4,-2.5,-1,3.6,4.85);
  start(4.9,-8.6,3.6,-30,-10); start(-4.9,8.6,3.6,150,-10);
  start(-11.7,-10,0,15); start(11.7,10,0,195);
  start(-3.4,-12.8,0,18); start(3.4,12.8,0,198);
  start(-8.6,5.5,3.6,106); start(8.6,-5.5,3.6,-74);
  start(12,-9,0,-54); start(-12,9,0,126);
  start(-5,-8.4,3.6,33); start(5,8.4,3.6,213);
  start(-8.4,-4.3,0,60); start(8.4,4.3,0,240);
  start(0,-13.8,6.7,0,-18); start(0,13.8,6.7,180,-18);
}

// Silt. A dry watercourse runs east–west under two causeways. A light well
// in the plaza is a one-way drop. Stairs at opposite ends rejoin the market.
function silt({block, stairs, start, arches}) {
  const bank = (x0,x1,z0,z1) => block('bank',x0,x1,z0,z1,0,3);
  bank(-13.5,17.5,-17.5,-3);
  bank(-17.5,13.5,3,17.5);
  bank(-17.5,-13.5,-17.5,-9);
  bank(13.5,17.5,9,17.5);
  stairs(-17.5,-13.5,-3,-9,10);
  stairs(13.5,17.5,3,9,10);
  block('bridge',-13.5,-2.3,-3,3,2.55,3);
  block('bridge',2.3,13.5,-3,3,2.55,3);
  block('pier',-9,-7.6,-3,-.8,0,2.55);
  block('pier',7.6,9,.8,3,0,2.55);
  // The two wind towers break the sight line between the gates.
  block('tower',-10.6,-6.8,-5.4,2.1,3,10);
  block('tower',6.8,10.6,-2.1,5.4,3,11.4);
  // Gateways share a radius and spring line with the painted voussoirs.
  function gate(x,z) {
    const r = 1.8, foot = 5.15, top = 7.65;
    for (const side of [-1,1]) {
      const jamb = x + side * r;
      block('gate',jamb-.7*(side<0),jamb+.7*(side>0),z-.6,z+.6,3,foot);
      for (let i=0; i<6; i++) {
        const span = Math.sqrt(1-(i/6)**2)*r;
        const a = x + side*span, b = x + side*2.5;
        block('gate',Math.min(a,b),Math.max(a,b),z-.6,z+.6,foot+i*.3,foot+(i+1)*.3);
      }
    }
    block('gate',x-2.5,x+2.5,z-.6,z+.6,foot+r,top);
    arches.push({x,z,r,foot});
  }
  gate(-4.3,2.4);
  gate(4.3,-2.4);
  block('screen',-1.8,1.8,-6.9,-5.6,3,5.6);
  block('screen',-1.8,1.8,5.6,6.9,3,5.6);
  block('parapet',-2.3,2.3,-3.5,-3,3,3.85);
  block('parapet',-2.3,2.3,3,3.5,3,3.85);
  block('parapet',-13.5,-11.8,-1.5,1.5,3,4);
  block('parapet',11.8,13.5,-1.5,1.5,3,4);
  block('stall',-13,-7.65,-13.2,-10.4,3,6.6);
  block('stall',7.65,13,10.4,13.2,3,6.6);
  block('stall',7.2,10.4,-12.6,-7.8,3,6);
  block('stall',-10.4,-7.2,7.8,12.6,3,6);
  block('parapet',-6.2,-2.8,-11.45,-10.5,3,4.3);
  block('parapet',2.8,6.2,10.5,11.45,3,4.3);
  block('screen',12.7,14.4,-9.2,-6.2,3,5.45);
  block('screen',-14.4,-12.7,6.2,9.2,3,5.45);
  start(3.6,-14.3,3,-8); start(-3.6,14.3,3,172);
  start(-15.6,-12.5,3,0); start(15.6,12.5,3,180);
  start(15.7,-12.6,3,-9); start(-15.7,12.6,3,171);
  start(-12.3,0,0,90); start(12.3,0,0,-90);
  start(-3.8,-14.3,3,-12); start(3.8,14.3,3,168);
  start(11.6,-4,3,-20); start(-11.6,4,3,160);
  start(-4,-6.6,3,0); start(4,6.6,3,180);
  start(-11.9,-7.5,3,42); start(11.9,7.5,3,222);
}

// Pump House 06. A long sight line, two loops through the pump bays and
// short blind corners between the tanks. Keep the roof in the shared world
// so high shots, jump clearance, shadows and pathfinding see the same space.
function blackout({block,start}) {
  block('ceiling',-12.5,12.5,-12.5,12.5,5.6,6);
  for (const s of [-1,1]) {
    for (const z of [-4.6,4.6])
      block('pier',s*3.65-.58,s*3.65+.58,z-.64,z+.64,0,5.6);
    for (const z of [-6.9,6.9])
      block('tank',s*8.35-1.25,s*8.35+1.25,z-1.55,z+1.55,0,3.65);
    block('pump',s*7.3-1.8,s*7.3+1.8,-1.16,1.16,0,2.55);
    block('locker',s*4.7-1.85,s*4.7+1.85,s*11.9-.6,s*11.9+.6,0,2.7);
    block('locker',s*11.9-.6,s*11.9+.6,-s*3.5-1.55,-s*3.5+1.55,0,2.7);
  }
  start(0,-9.25,0,0,-5); start(1.8,-9.25,0,-9,-5);
  start(-1.8,-9.25,0,9,-5); start(0,-6.8,0,0,-5);
  for (const s of [-1,1]) {
    start(s*4.85,-8.8,0,-s*23,-5);
    start(s*10.9,-9.95,0,-s*36,-5);
    start(s*5.6,3.05,0,-s*105,-4);
    start(s*10.95,9.7,0,-s*135,-5);
    start(s*5.5,9.4,0,-s*148,-4);
    start(s*1.4,8.3,0,-s*169,-5);
  }
}

// Each co-op game has its own clock and socket, separate from PvP and the bowl.
export const zombieField = room => room===BLACKOUT.key ? BLACKOUT : room === 'foundry-zombies' ? FOUNDRY : room === 'silt-zombies' ? SILT : null;
export function fieldWord(room) {
  return zombieField(room) ? room : battlefield(room)?.name;
}
export function fieldCommand(text, here, home) {
  const line = text.trim().toLowerCase().replace(/\s+/g,' ');
  if (line === '/bowl') return home;
  if (line==='/blackout' || line==='/zombies blackout' || (line==='/zombies' && here===BLACKOUT.key)) return BLACKOUT.key;
  if (line === '/zombies') return (battlefield(here)?.name ?? FOUNDRY.name)+'-zombies';
  for (const part of [FOUNDRY,SILT]) {
    if (line === '/'+part.name) return part.key;
    if (line === '/zombies '+part.name || line === '/'+part.name+' zombies' || line === '/'+part.name+'-zombies')
      return part.name+'-zombies';
  }
  return null;
}

// One new room per clear, clockwise from north. Each has two ways back
// into the yard. Silt's east and west rooms also join the canal to the market.
const wings = [
  ['north', 0, 1, 'Forge', 'Bazaar'],
  ['east',  1, 0, 'Depot', 'Cistern'],
  ['south', 0,-1, 'Mill',  'Court'],
  ['west', -1, 0, 'Press', 'Vault'],
];
export const ZOMBIE_WAVES = 1 + wings.length;
export const WING_DEPTH = 9;

function zombieYard(base, room, space) {
  const metal = base.key === FOUNDRY.key, edge = base.half - .5;
  const slab = Object.freeze({...base.slab, fieldKey:room, space});
  const boxes = [slab, ...base.boxes.filter(b => !b.slab && b.field !== 'wall')];
  const height = base.boxes.find(b => b.field === 'wall').yMax;
  const gates = [];
  for (const [i,[side,dx,dz,steelName,stoneName]] of wings.entries()) {
    const wave = i+2, name = metal ? steelName : stoneName, canal = !metal && dx!==0;
    // u runs along the wall, v out from its inner face.
    const at = (u,v) => ({x:dx*(edge+v)+dz*u, z:dz*(edge+v)-dx*u});
    function block(field,u,U,v,V,y,Y) {
      const a=at(u,v), b=at(U,V);
      boxes.push(Object.freeze({type:'box',field,yMin:y,yMax:Y,
        xMin:Math.min(a.x,b.x),xMax:Math.max(a.x,b.x),
        zMin:Math.min(a.z,b.z),zMax:Math.max(a.z,b.z)}));
    }
    const end = dx ? base.half : edge;
    let from = -end;
    const entries = canal ? [[-11.5,3],[0,0]] : [[-6.5,metal?0:3],[6.5,metal?0:3]];
    for (const [u,floor] of entries) {
      gates.push(Object.freeze({wave,name,side,dx,dz,...at(u,0),floor}));
      if (wave > space) continue;
      block('wall',from,u-2,0,.5,0,height);
      block('wall',u-2,u+2,0,.5,floor+3.5,height);
      if (floor) block('bank',u-2,u+2,0,.5,0,floor);
      from = u+2;
    }
    block('wall',from,end,0,.5,0,height);
    // A locked room has no floor beyond the wall, even for a rocket jump.
    if (wave > space) continue;
    const lo = canal ? -14.5 : -10, hi = canal ? 3 : 10;
    block('wall',lo-.5,lo,.5,WING_DEPTH,0,height);
    block('wall',hi,hi+.5,.5,WING_DEPTH,0,height);
    block('wall',lo-.5,hi+.5,WING_DEPTH,WING_DEPTH+.5,0,height);
    if (canal) {
      block('floor',lo,hi,.5,WING_DEPTH,-.6,0);
      block('bank',lo,-9,.5,WING_DEPTH,0,3);
      for (let k=0;k<10;k++) block('step',-3-(k+1)*.6,-3-k*.6,5,WING_DEPTH,0,(k+1)*.3);
      block('pier',-5.5,-4,.5,2,0,4.5);
      if (dx>0) block('pier',-1,1,4,5.5,0,5);
      else block('parapet',-12.5,-10.5,3.5,5,3,4.3);
    } else if (metal) {
      block('floor',lo,hi,.5,WING_DEPTH,-.6,0);
      if (side==='north') block('kiln',-1.2,1.2,3,6,0,5.9);
      if (side==='south') block('baffle',-3,3,4,5,0,2.5);
      for (const s of [-1,1]) {
        if (side==='north') block('crate',5*s-1,5*s+1,3,5,0,1.25);
        if (side==='east') block('crate',3*s-1,3*s+1,3.5+1.5*s,5.5+1.5*s,0,1.25);
        if (side==='south') block('pier',5*s-1,5*s+1,3,5,0,3);
        if (side==='west') block('pier',3*s-1,3*s+1,3,5,0,5);
      }
    } else {
      block('bank',lo,hi,.5,WING_DEPTH,-.6,3);
      if (dz===1) block('stall',-2,2,3.5,6,3,6.6);
      for (const s of [-1,1]) {
        const u = s*(dz===1 ? 6 : 3);
        block(dz===1 ? 'parapet' : 'screen',u-1.5,u+1.5,4,5,3,dz===1 ? 4.3 : 5.6);
      }
    }
  }
  return Object.freeze({...base,slab,space,gates:Object.freeze(gates),boxes:Object.freeze(boxes),
    half:base.half+(space>1 ? WING_DEPTH : 0)});
}

let steel, stone, dark;
const yards = new Map();
// Omitting the space requests the common court (addresses, racks and starts).
// Live co-op geometry is immutable and shared by movement, shots and drawing.
export function battlefield(room, space) {
  const part = zombieField(room), key = part?.key ?? room;
  if (key===BLACKOUT.key) return dark ??= build(BLACKOUT,6,blackout);
  const base = key===FOUNDRY.key ? steel ??= build(FOUNDRY, 9.4, foundry)
    : key===SILT.key ? stone ??= build(SILT, 8, silt) : null;
  if (!part || space == null) return base;
  space = Math.max(1,Math.min(ZOMBIE_WAVES,space));
  if (!yards.has(room)) yards.set(room,[]);
  return yards.get(room)[space] ??= zombieYard(base,room,space);
}

export function fieldSpawn(field, seat, eyeHeight) {
  const {x,z,floor,yaw,pitch} = field.starts[seat];
  return {x,z,y:floor+eyeHeight,yaw,pitch};
}
