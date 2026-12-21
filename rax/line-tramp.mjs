import * as graph from './ac/lib/graph.mjs';
import { randIntRange } from './ac/lib/num.mjs';
import { TRAMP_SIDE as side, TRAMP_SOURCES } from './videotramp.mjs';
import { createTrampPainter, runTramp } from './tramp-gpu.mjs';
import { createLineEngine } from './line-kernel.mjs';

const pack = (a, b, c, d) => (a | b << 8 | c << 16 | d << 24) >>> 0;
// A bare graph.line() draws four inclusive random coordinates in this order.
const coordinate = () => randIntRange(0, side);

export async function videotramp(host, code) {
  if (code !== 'berz' && code !== 'bop') throw Error('Unsupported line score');
  const berz = code === 'berz', count = berz ? 100 : 1;
  const lines = new Uint32Array(count + 1);
  let n, spin, zoom, blur;
  const paint = await createTrampPainter(TRAMP_SOURCES[code], {
    line(...args) {
      const ink = pack(...graph.c);
      if (args.length || n >= count || graph.c[3] !== 255 || (n && lines[0] !== ink)) {
        throw Error('Expected bare lines in one opaque ink');
      }
      lines[0] = ink;
      lines[++n] = pack(coordinate(), coordinate(), coordinate(), coordinate());
    },
    spin(value) { spin = value; },
    zoom(value) { zoom = value; },
    blur(value) { blur = value; },
  });
  const background = pack(...graph.findColor(berz ? 'black' : 'purple'));
  const engine = await createLineEngine(host.device, code, lines, background);
  return runTramp(host, engine, () => {
    n = spin = zoom = blur = 0;
    paint();
    // The screen wipes its display before each paint. graph.clear() resets
    // the blur accumulator, so $berz's 1/3 never reaches the 0.5 threshold.
    if (n !== count || (berz ? spin !== 1 || zoom !== 1.05 || blur !== 1 : spin || zoom || blur !== 5)) {
      throw Error('Unexpected $' + code + ' frame');
    }
    return lines;
  });
}
