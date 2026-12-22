// 🧩 Partitions: the cubes of the lattice (lattice.mjs, GEOMETRY.md) that are
// rooms of their own. Until every cube is a room, a cube asked for by its
// numbers is home (world.mjs `worldPlace`); a cube listed here is not: it has
// its own authority, its own platform and what its module stands on it, and
// it is reached by its numbers (`rax.ac/~-4,0,0`) or by any of its words
// (`rax.ac/~dive`). A partition may have a chat: one of AC's chat rooms,
// heard in it and spoken into from it (partition-chat.mjs). The room's key is the cube's (`c0xm4y0z0`), so the HUD
// and `rax.state().cube` say where it is as they do for any cube.
//
// 🏘️ Where they stand. A cube of level 1 is PER cubes on an edge: the origin
// is in the level-1 cube that holds x and z 0 … 3, and the stage's disc and
// the tower under it take up the cubes round the origin. So a partition
// stands in another level-1 cube, a neighbourhood beside the origin's, never
// in the origin's own. A drone can cross into the room in flight.
//
// One more line here is one more partition; what stands in it is its own module's.
import { cube, key, word, outside, same, middle, ORIGIN } from './lattice.mjs';

export const GIB_PARTITION = Object.freeze({name:'gib',words:['gib','shop','store','gib-shop'],cube:cube(0,-4,0),key:key(cube(0,-4,0)),address:'0,-4,0'});
export const GIB_ROOM = GIB_PARTITION.key;
export const DIVE_PARTITION = Object.freeze({name:'dive',words:['dive','cliff','cliffs','cliffdive'],cube:cube(-4,0,0),key:key(cube(-4,0,0)),address:'-4,0,0',debug:'cliffs'});
// ✏️ Fungushead's room (fungus-room.mjs): the first world read out of one of Jeffrey's drawings. The picture stone in the bowl's north bank leads to it (fungus-stone.mjs).
// It stands twelve cubes north, 192 m off, and not in the first cube clear of the origin's neighbourhood (`0,0,4`, 64 m), where it was first put:
// from home a partition is seen where its cube is, and so near it stood in the sea beside the bowl and read as a place to jump to (2026-12-20, @jeffrey:
// "why cant smomeone jump into the room", "i see it in the ocean", "can it be like moved further"). Out there it is a mark on the horizon (world.mjs HORIZON is 240 m).
export const FUNGUS_PARTITION = Object.freeze({name:'fungushead',words:['fungushead','fungus','drawings'],cube:cube(0,0,12),key:key(cube(0,0,12)),address:'0,0,12'});
// The cube anchors the floor. Change drone authority just outside its walls,
// including at the ends of a floor that spans more than one cube.
function field(name, z, half) {
  const at = cube(0, 0, z);
  return Object.freeze({ name, words: [name], cube: at, key: key(at), address: word(at), half });
}
export const FOUNDRY = field('foundry', 7, 16);
export const SILT = field('silt', -7, 18);
const configured = globalThis.process?.env?.RAX_DEBUG_REGIONS ??
  globalThis.document?.querySelector('meta[name="rax-debug-regions"]')?.content ?? '';
const enabled = new Set(configured.split(',').map(s=>s.trim()));
export const PARTITIONS = Object.freeze([GIB_PARTITION,FOUNDRY,SILT,DIVE_PARTITION,FUNGUS_PARTITION].filter(p=>!p.debug || enabled.has(p.debug) || enabled.has('all'))); // ('all': every hidden region, as a film shoot asks: film/regions.mjs)
export const inactiveRegion = room => ['laklok','laer-klokken','klokken','c0x4y0z0','4,0,0'].includes(room) ||
  (!PARTITIONS.includes(DIVE_PARTITION) && [DIVE_PARTITION.key,DIVE_PARTITION.address,...DIVE_PARTITION.words].includes(room));

// The partition a room's key or one of its words names, or null.
export const partition = (room) => PARTITIONS.find((p) => p.key === room || p.address === room || p.words.includes(room)) || null;
export const partitionKey = (room) => partition(room)?.key || null;
// Render landmarks and live activity in the same frame, wherever the observer stands.
const centres = new Map(PARTITIONS.map(part => [part.key, middle(part.cube)]));
const originCentre = middle(ORIGIN);
export const latticeCentre = (room, home) => room === home ? originCentre : centres.get(room);
export function sightOffset(here, there, horizon) {
  if (!here || !there) return null;
  const x = there.x - here.x, y = there.y - here.y, z = there.z - here.z;
  return x*x + y*y + z*z <= horizon*horizon ? { x, y, z } : null;
}
// In open space the nearest placed room simulates the round. Its local
// coordinates change at the bisector; its world position and velocity do not.
export function roundRouter(room, home, horizon) {
  const here = latticeCentre(room, home);
  if (!here || room === GIB_ROOM) return null;
  const neighbours = [];
  for (const to of [home, ...centres.keys()]) {
    if (to === room || to === GIB_ROOM) continue;
    const offset = sightOffset(here, latticeCentre(to, home), horizon);
    if (offset) neighbours.push({ to, ...offset });
  }
  return p => {
    let nearest = p.x*p.x + p.y*p.y + p.z*p.z, next = null;
    for (const place of neighbours) {
      const x = p.x - place.x, y = p.y - place.y, z = p.z - place.z;
      const distance = x*x + y*y + z*z;
      if (distance < nearest) { nearest = distance; next = place; }
    }
    return next;
  };
}
// Whether a cube may hold a partition: not one of the origin's neighbourhood.
export const clearOfOrigin = (c) => !same(outside(c), outside(ORIGIN));

// 🧭 Going between home and a partition through the air. A partition stands
// where its cube is: from home it is seen there (view.mjs), and an eye that
// flies into its cube is in it; one that flies out of it is home again, at
// the same place in the lattice. (Home's middle is the lattice's: 0,0,0.)
// In at IN metres of the cube's middle, out at OUT: the two do not chatter.
// A partition's structure may stand taller than its cube: TALL over the deck.
export const CROSS = Object.freeze({ IN: 8, OUT: 10, TALL: 40, UNDER: 8 });
// → { to, at } (the room to go to, and where the eye is in its metres), or null. `p` is the eye in `room`'s metres.
export function crossing(room, home, p) {
  if (!p || ![p.x, p.y, p.z].every(Number.isFinite)) return null;
  const { IN, OUT, TALL, UNDER } = CROSS;
  if (room === home) {
    for (const part of PARTITIONS) {
      const m = middle(part.cube), x = p.x - m.x, y = p.y - m.y, z = p.z - m.z;
      const radius = part.half ? part.half + 1 : IN;
      if (Math.abs(x) < radius && Math.abs(z) < radius && y > -UNDER && y < TALL) return { to: part.key, at: { x, y, z } };
    }
    return null;
  }
  const part = PARTITIONS.find((q) => q.key === room);
  if (!part) return null;
  const radius = part.half ? part.half + 1 + (OUT - IN) : OUT;
  if (Math.abs(p.x) <= radius && Math.abs(p.z) <= radius && p.y >= -UNDER - (OUT - IN) && p.y <= TALL + (OUT - IN)) return null;
  const m = middle(part.cube);
  return { to: home, at: { x: p.x + m.x, y: p.y + m.y, z: p.z + m.z } };
}
