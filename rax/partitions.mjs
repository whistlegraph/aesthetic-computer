// 🧩 Partitions: the cubes of the lattice (lattice.mjs, GEOMETRY.md) that are
// rooms of their own. Until every cube is a room, a cube asked for by its
// numbers is home (world.mjs `worldPlace`); a cube listed here is not: it has
// its own authority, its own platform and what its module stands on it, and
// it is reached by its numbers (`rax.ac/~4,0,0`) or by any of its words
// (`rax.ac/~laklok`). A partition may have a chat: one of AC's chat rooms,
// heard in it and spoken into from it (partition-chat.mjs). The room's key is the cube's (`c0x4y0z0`), so the HUD
// and `rax.state().cube` say where it is as they do for any cube.
//
// 🏘️ Where they stand. A cube of level 1 is PER cubes on an edge: the origin
// is in the level-1 cube that holds x and z 0 … 3, and the stage's disc and
// the tower under it take up the cubes round the origin. So a partition
// stands in another level-1 cube, a neighbourhood beside the origin's, never
// in the origin's own (test/partitions.test.mjs holds every line to that).
// No face is walked through yet: nothing leads from one to another but its address.
//
// One more line here is one more partition; what stands in it is its own module's.
import { cube, key, word, outside, same, ORIGIN } from './lattice.mjs';

export const PARTITIONS = Object.freeze([
  // 🔔 The top of the clock tower (laklok.mjs): the first cube of the neighbourhood east of the origin's.
  // (💬 its chat is AC's `laer-klokken` room: partition-chat.mjs)
  { name: 'laklok', words: ['laklok', 'laer-klokken', 'klokken'], cube: cube(4, 0, 0), chat: Object.freeze({ room: 'laer-klokken', host: 'chat-clock.aesthetic.computer' }) },
].map((p) => Object.freeze({ ...p, key: key(p.cube), address: word(p.cube) })));

// The partition a room's key or one of its words names, or null.
export const partition = (room) => PARTITIONS.find((p) => p.key === room || p.words.includes(room)) || null;
export const partitionKey = (room) => partition(room)?.key || null;
// Whether a cube may hold a partition: not one of the origin's neighbourhood.
export const clearOfOrigin = (c) => !same(outside(c), outside(ORIGIN));
