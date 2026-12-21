// 🎨 The door in the wall of the bowl, drawn (view.mjs): the palm stone, the
// dark of the doorway and the two leaves of bank stone that slide off it.
// What it is and when it is open: jungle-door.mjs.
import { STAGE_HALF } from './world.mjs';
import { bowlHeight } from './skate-bowl.mjs';
import { stonePlug, stoneMesh } from './stone-plug.mjs';
import { symbolSquares } from './symbols.mjs';
import { model } from './paint.mjs';
import { stoneSign } from './neon.mjs';
import { JUNGLE_STONE, WALL_DOOR, DOOR_AXES } from './jungle-door.mjs';

const { n, t } = DOOR_AXES;
const plug = stonePlug(JUNGLE_STONE);
export const jungleSocket = plug.socket;
export const jungleNormal = plug.normal;
export function jungleStone(texture) {
  const plain = plug.plug(texture);
  const icon = (lit) => plug.plug(texture, ({ quad, mark }) => {
    symbolSquares('palm', 0x3fae4a, (x, y, ink) => {
      const s = 0.12, u = (x - 4) * s, v = (4 - y) * s, color = lit ? ink : 0x6c6c6c;
      quad(mark(u, v), mark(u + s, v), mark(u + s, v - s), mark(u, v - s), color);
    });
  });
  const idle = icon(false), ready = icon(true);
  stoneSign('jungle', plug.plane, [idle, ready], [ready], { pitch: 0.12 });
  return (draw, enabled, near, pressed) => (enabled ? plug.press(draw, near ? ready : idle, pressed ? 1 : 0) : draw(plain, 0, 0, 0));
}
// A point of the door: r out from the centre, u along the bank, lifted off the stone.
const on = (r, u, lift) => {
  const x = n.x * r + t.x * u, z = n.z * r + t.z * u;
  return [x, bowlHeight(x, z, STAGE_HALF) + lift, z];
};
const ROWS = 12;
const sheet = (quad, u0, u1, lift, ink) => {
  for (let k = 0; k < ROWS; k++) {
    const a = WALL_DOOR.from + (WALL_DOOR.to - WALL_DOOR.from) * k / ROWS, b = WALL_DOOR.from + (WALL_DOOR.to - WALL_DOOR.from) * (k + 1) / ROWS;
    quad(on(a, u0, lift), on(a, u1, lift), on(b, u1, lift), on(b, u0, lift), ink(k / ROWS, (k + 1) / ROWS));
  }
};
const mix = (a, b, f) => [16, 8, 0].reduce((c, s) => c | (Math.round(((a >> s) & 255) * (1 - f) + ((b >> s) & 255) * f) << s), 0);
// What shows between the stones: the dark of the way through, the jungle's green deep in it, and leaves hung in the top of it.
export function doorway() {
  const DARK = 0x04100a, GLOW = 0x3fd46a, h = WALL_DOOR.wide / 2;
  return model(({ quad, tri }) => {
    sheet(quad, -h, h, 0.05, (a, b) => { const c = (f) => mix(DARK, GLOW, 0.5 * Math.max(0, 1 - Math.abs(f - 0.45) * 2.6)); return [c(a), c(a), c(b), c(b)]; });
    for (const side of [-1, 1]) sheet(quad, side * h - 0.14, side * h + 0.14, 0.12, () => 0x3c3c3c); // (the jambs)
    quad(on(WALL_DOOR.to - 0.22, -h - 0.14, 0.12), on(WALL_DOOR.to - 0.22, h + 0.14, 0.12), on(WALL_DOOR.to + 0.06, h + 0.14, 0.12), on(WALL_DOOR.to + 0.06, -h - 0.14, 0.12), 0x3c3c3c); // (the lintel)
    for (let k = 0; k < 7; k++) { // (leaves down from the lintel)
      const u = -h + (k + 0.5) * (2 * h / 7), long = 0.5 + 0.35 * ((k * 7) % 3);
      tri(on(WALL_DOOR.to, u - 0.16, 0.07), on(WALL_DOOR.to, u + 0.16, 0.07), on(WALL_DOOR.to - long, u, 0.07), k % 2 ? 0x2c7a36 : 0x1f5a2a);
    }
  });
}
// One leaf of the door: half its width of the bank's own stone, standing a little proud of it. Drawn twice, slid apart.
export function doorLeaf(texture, side) {
  const h = WALL_DOOR.wide / 2, u0 = side < 0 ? -h : 0, u1 = side < 0 ? 0 : h;
  return stoneMesh(texture, ({ quad }) => {
    sheet(quad, u0, u1, 0.1, () => 0x8a8a8a);
    const edge = side < 0 ? u1 : u0; // (the edge that meets the other leaf, so it reads as a slab and not a sheet)
    sheet(quad, edge - 0.03, edge + 0.03, 0.105, () => 0x4a4a4a);
  });
}
// How far along the bank a leaf has slid, in world metres, for draw(mesh, x, y, z).
export const leafSlide = (side, gap) => ({ x: t.x * side * gap * WALL_DOOR.wide / 2, z: t.z * side * gap * WALL_DOOR.wide / 2 });
