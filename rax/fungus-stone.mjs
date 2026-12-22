// ✏️ The north-bank window looks into Fungushead's room, toward its
// cube at 0,0,12. Its position leaves the pool panel under the radio
// clear. The matching return is set in the room's south wall.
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
