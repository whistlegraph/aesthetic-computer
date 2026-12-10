// ⚪ The pavilion (2026-12-07, @jeffrey: "the pavialian shoudl be furhter …
// larger like a big white disk … i habve to butterfly too"): a white disc in
// the clouds south of the origin bowl, its top level with the walkway round
// the lip (bowl-walk.mjs WALK), and too far to jump to: it is reached on the
// butterfly wings (wings.mjs), or by a drone. (Its mirror on a plinth went on
// 2026-12-09 for the glass in the bowl: glass.mjs.) One module says where it
// all is: the solids bodies meet (world.mjs roofBoxes) and the disc that is
// drawn (view.mjs buildArena).
import { WALK } from './bowl-walk.mjs';

const TURN = Math.PI * 2;
// The disc: its middle in the room's metres, its radius, its top and how thick it is.
export const PAVILION = Object.freeze({ x: 0, z: -32, r: 8, y: WALK.y, thick: 0.45 });

let solids;
export function pavilionBoxes() {
  if (solids) return solids;
  const { x, z, r, y, thick } = PAVILION, list = [], strips = 32;
  const box = (part, xMin, xMax, yMin, yMax, zMin, zMax, flags) => list.push({ type: 'box', xMin, xMax, yMin, yMax, zMin, zMax, pavilion: part, ...flags });
  // The floor: strips across the disc, each as long as the disc is at its outer side, so that no corner is a floor out past the edge. Stood on from above, flown up through from below.
  for (let k = 0; k < strips; k++) {
    const x0 = -r + k * 2 * r / strips, x1 = x0 + 2 * r / strips, out = Math.max(Math.abs(x0), Math.abs(x1));
    const half = Math.sqrt(Math.max(0, r * r - out * out));
    if (half > 0.05) box('floor', x + x0, x + x1, y - thick, y, z - half, z + half, { platform: true });
  }
  return (solids = list);
}

// 🎨 How it is drawn (view.mjs buildArena): a white top, its rim a little greyer the further from the sun, and its underside in shade.
export function drawPavilion({ tri, quad }, { tint }) {
  const { x, z, r, y, thick } = PAVILION, sides = 72, low = y - thick;
  const at = (k, radius, height) => [x + Math.sin(k * TURN / sides) * radius, height, z + Math.cos(k * TURN / sides) * radius];
  for (let k = 0; k < sides; k++) {
    const lit = .8 + .2 * Math.cos((k + .5) * TURN / sides - 2.4);
    tri([x, y, z], at(k, r, y), at(k + 1, r, y), 0xf4f2ec);
    tri([x, low, z], at(k + 1, r * .9, low - .12), at(k, r * .9, low - .12), 0x9d9a93);
    quad(at(k, r, low), at(k + 1, r, low), at(k + 1, r, y), at(k, r, y), tint(0xdcd8cf, lit));
    quad(at(k, r * .9, low - .12), at(k + 1, r * .9, low - .12), at(k + 1, r, low), at(k, r, low), tint(0xb9b5ad, lit));
  }
}
