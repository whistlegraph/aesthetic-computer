// 🎨 The picture stone, drawn (view.mjs): the stone and the picture cut in it.
// What it is and where: fungus-stone.mjs.
import { stonePlug } from './stone-plug.mjs';
import { stoneSign } from './neon.mjs';
import { DRAWING_STONE, DRAWING_PICTURE, DRAWING_INKS } from './fungus-stone.mjs';

const plug = stonePlug(DRAWING_STONE);
export const drawingSocket = plug.socket;
// Away from it the picture is the stone's own greys, each square as light as its colour is; in reach it takes its colours.
const grey = (ink) => {
  const light = (0.3 * ((ink >> 16) & 255) + 0.59 * ((ink >> 8) & 255) + 0.11 * (ink & 255)) / 255, v = Math.round(0x48 + light * 0x4c);
  return (v << 16) | (v << 8) | v;
};
export function drawingStone(texture) {
  const icon = (lit) => plug.plug(texture, ({ quad, mark }) => {
    const s = 0.094, half = DRAWING_PICTURE.length / 2;
    DRAWING_PICTURE.forEach((row, r) => {
      for (let c = 0; c < row.length; c++) {
        const ink = DRAWING_INKS[row[c]];
        if (ink == null) continue;
        const u = (c - half) * s, v = (half - r) * s;
        quad(mark(u, v), mark(u + s, v), mark(u + s, v - s), mark(u, v - s), lit ? ink : grey(ink));
      }
    });
  });
  const idle = icon(false), ready = icon(true);
  stoneSign('drawing', plug.plane, [idle, ready], [ready], { pitch: 0.094 });
  return (draw, near, pressed) => plug.press(draw, near ? ready : idle, pressed ? 1 : 0);
}
