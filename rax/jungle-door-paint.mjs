// The palm stone and the two rims of the passage.
import { stonePlug } from './stone-plug.mjs';
import { screen } from './project.mjs';
import { JUNGLE_DOOR } from './jungle.mjs';
import { JUNGLE_STONE, WALL_DOOR } from './jungle-door.mjs';
import { symbolSquares } from './symbols.mjs';
import { model } from './paint.mjs';
import { stoneSign } from './neon.mjs';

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

// In door coordinates the viewer approaches along +z at either end.
export const doorPose = back => back
  ? [JUNGLE_DOOR.x, 0, JUNGLE_DOOR.z, Math.PI]
  : [WALL_DOOR.x, WALL_DOOR.y, WALL_DOOR.z, JUNGLE_STONE.bearing];

const open = [];
export function doorway(back, gap) {
  const end = Number(back);
  if (gap === 1 && open[end]) return open[end];
  const w = WALL_DOOR.wide/2, h = WALL_DOOR.tall, a = w*gap;
  // A shallow cut at the feet leaves room for a swimmer or a low slide.
  const edge = (d, z) => {
    const x = a+d, toe = .17*gap+d*.55, crown = .45*gap+d*.55;
    const foot = .14-d;
    return [[-x+toe,foot,z],[x-toe,foot,z],[x,toe+foot,z],[x,h+d-crown,z],
      [x-crown,h+d,z],[-x+crown,h+d,z],[-x,h+d-crown,z],[-x,toe+foot,z]];
  };
  const mouth = edge(0,0);
  const face = screen(model(({tri}) => {
    for (let i=0; i<8; i++) tri([0,h/2,0], mouth[i], mouth[(i+1)%8], 0x184337);
  }));
  const rim = screen(model(({quad}) => {
    const band = (inside, outside, c, d) => {
      for (let i=0; i<8; i++) {
        const j=(i+1)%8;
        quad(inside[i], inside[j], outside[j], outside[i], [c,c,d,d]);
      }
    };
    const glow = back ? 0xffa12b : 0x08f3aa, core = back ? 0xffffc3 : 0xd8fffc;
    const shade = back ? 0x633411 : 0x005950;
    const cut = edge(.025,-.03), light = edge(.06,-.052), lip = edge(.115,-.042);
    band(mouth, cut, glow, core);
    band(cut, light, core, core);
    band(light, lip, glow, shade);
    band(lip, edge(.175,.012), shade, 0x13231f);
  }));
  // The arch has jambs of its own. The bank falls away behind the rim,
  // so return the bevels into the bank and slide two slabs to either side.
  const stone = back ? null : model(({quad}) => {
    const front=edge(.17,.016), backEdge=edge(.28,1.6);
    for (let i=0; i<8; i++) {
      const j=(i+1)%8;
      quad(front[i], front[j], backEdge[j], backEdge[i], [0x324742,0x324742,0x152622,0x152622]);
    }
    if (gap<1) for (const side of [-1,1]) {
      // Fold the two leaves into the slope. Their seams narrow with them.
      const at=(u,y,z) => [side*(a+.15+(w-a)*u), y, .035+(1-gap)*z];
      for (let k=0; k<4; k++) {
        const lo=h*k/4+.008, hi=h*(k+1)/4-.008;
        const foot=k===0 ? .2 : 0, crown=k===3 ? .38 : 0;
        quad(at(0,lo,0),at(.87,lo+foot,.46),at(.87,hi-crown,.46),at(0,hi,0),
          [0x25453e,0x405952,0x84a797,0x567e70]);
        quad(at(.87,lo+foot,.46),at(1,lo+foot+.05,.61),at(1,hi-crown-.05,.61),at(.87,hi-crown,.46),0x243834);
        quad(at(0,hi,0),at(.87,hi-crown,.46),at(.87,hi-crown,.58),at(0,hi,.12),0x97c5aa);
      }
    }
  });
  const result = {face, rim, stone};
  if (gap === 1) open[end] = result;
  return result;
}

// Small travelling highlights pick out the direction of each threshold.
const glint = screen(model(({quad}) =>
  quad([-.045,0,0],[0,-.14,0],[.045,0,0],[0,.14,0],0xffffff)));
export function doorGlints(draw, back, gap, time) {
  const [x,y,z,yaw] = doorPose(back);
  const a = WALL_DOOR.wide/2*gap+.073;
  for (const side of [-1,1]) for (let i=0; i<3; i++) {
    const t=(time*.34+i/3+side*.13+1)%1, u=a*side;
    draw(glint, x+u*Math.cos(yaw)-.063*Math.sin(yaw), y+.21+t*(WALL_DOOR.tall-.7),
      z-u*Math.sin(yaw)-.063*Math.cos(yaw), yaw,0,Math.sin(Math.PI*t));
  }
}
