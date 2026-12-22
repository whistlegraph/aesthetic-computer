// ✏️ The picture stone: a stone in the north bank of the bowl with a small
// picture of Fungushead's room cut in it (2026-12-20, @jeffrey: "add a small
// stone in the rax wall with a image of this", "so i can transport there /
// similar to jungle door"). Push it and the body that pushed it is in the
// room (fungus-room.mjs). It is in the north bank because the room's cube,
// `0,0,12`, is north of the origin's, and it stands aside from due north,
// toward the Flying Heads stone, so that a push meant for the pool's panel
// under the radio is never taken for one on it. The way back is the paper
// door in the room's south wall (fungus-room.mjs inFungusDoor).
//
// The stone is a bank stone like the others (bank-stone.mjs). Nothing parts
// and no room keeps a state for it: the push is the page's own travel.
import { bankButton, atButton, atDoorStone } from './bank-stone.mjs';

// Leave the outermost mirror tile and the Flying Heads socket intact.
export const DRAWING_STONE = bankButton(.444);
// Keep the normal ground check up to the rim. A swimmer can reach down
// to the picture from the surface, just like the palm.
export const atDrawingStone = p => p?.swimming ? atDoorStone(p, DRAWING_STONE) : atButton(p, DRAWING_STONE);

// The picture, twelve squares by twelve: two trumpets, the head with its two
// ringed eyes and its teeth, the crate it lies on, and the pole beside it.
export const DRAWING_PICTURE = Object.freeze([
  '.ll..ll...t.',
  '.ll..ll...g.',
  '..s..s....t.',
  '.bbbbbbbb.t.',
  'bppppppppbg.',
  'bprypprypbt.',
  'bpykppykpbt.',
  'bppppppppbg.',
  'bwkwkwkwpbt.',
  '.bbbbbbbb.t.',
  'oooooooooot.',
  'okokokokoot.',
]);
export const DRAWING_INKS = Object.freeze({ l: 0xc8a4dc, s: 0xdcd6cc, b: 0x3c6ed0, p: 0xf2cece, r: 0xd43e3e, y: 0xfade2c, k: 0x16131c, w: 0xf2f2ea, o: 0xb0c428, t: 0x5ec8b8, g: 0x6fd24a });
