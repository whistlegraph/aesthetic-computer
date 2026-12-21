import * as graph from './ac/lib/graph.mjs';
import { ROZ_SOURCE } from './roz-wallpaper.mjs';
import { createEngine, program } from './roz-kernel.mjs';
import { TRAMP_SIDE as side } from './videotramp.mjs';
import { createTrampPainter, runTramp } from './tramp-gpu.mjs';

export async function videotramp(host) {
  if (program !== ROZ_SOURCE) throw Error('The $roz kernel needs rebuilding');
  let nodes, spin = 0, sx = 0, sy = 0;
  const paint = await createTrampPainter(ROZ_SOURCE, {
    line(x, y, x1, y1) {
      if (x !== side / 2 || x1 !== x || y !== 0 || y1 !== side) throw Error('Unexpected $roz line');
      nodes.push({ op: 'line', color: graph.c.slice() });
      return this;
    },
    spin(value) {
      spin += value;
      const whole = Math.floor(spin);
      spin -= whole;
      if (whole) nodes.push({ op: 'spin', value: whole });
      return this;
    },
    zoom(value) { nodes.push({ op: 'zoom', value }); return this; },
    contrast(value) { nodes.push({ op: 'contrast', value }); return this; },
    scroll(dx, dy) {
      sx += dx;
      sy += dy;
      const x = Math.trunc(sx), y = Math.trunc(sy);
      sx -= x;
      sy -= y;
      if (x || y) nodes.push({ op: 'scroll', x, y });
      return this;
    },
    circle(x, y, radius, fill) {
      if (x !== side / 2 || y !== side / 2 || fill !== true) throw Error('Unexpected $roz circle');
      nodes.push({ op: 'circle', radius, color: graph.c.slice() });
      return this;
    },
  });
  return runTramp(host, await createEngine(host.device), () => {
    nodes = [];
    paint();
    return nodes;
  });
}
