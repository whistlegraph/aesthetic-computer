// The Bowl owns the device, layer and clock. KidLisp still resolves the six
// drawing calls. Only the pixel work moves into the feedback graph.
import { KidLisp } from './ac/lib/kidlisp.mjs';
import * as graph from './ac/lib/graph.mjs';
import { ROZ_SOURCE } from './roz-wallpaper.mjs';
import { createEngine, program } from './roz-kernel.mjs';

const side = 128;

async function createControls() {
  const lisp = new KidLisp();
  const screen = { width: side, height: side, pixels: new Uint8ClampedArray(side * side * 4) };
  let nodes, spin = 0, sx = 0, sy = 0;
  const api = {
    screen, paintCount: 0, params: [], colon: [], sound: {}, net: {},
    clock: { time: () => new Date(), resync() {} }, system: { fps: 60 },
    hud: { hidden: () => true, label() {}, tinyLabel() {}, qr() {} },
    // The GPU owns the two pages, their initial gradient and the final paste.
    page() {}, wipe() {}, paste() {}, unmask() {}, fps() {}, needsPaint() {}, toggleHUD() {},
    inkrn: () => graph.c.slice(),
    ink(...args) { graph.color(...graph.findColor(...args)); return api; },
    line(x, y, x1, y1) {
      if (x !== side / 2 || x1 !== x || y !== 0 || y1 !== side) throw Error('Unexpected $roz line');
      nodes.push({ op: 'line', color: graph.c.slice() });
      return api;
    },
    spin(value) {
      spin += value;
      const whole = Math.floor(spin);
      spin -= whole;
      if (whole) nodes.push({ op: 'spin', value: whole });
      return api;
    },
    zoom(value) { nodes.push({ op: 'zoom', value }); return api; },
    contrast(value) { nodes.push({ op: 'contrast', value }); return api; },
    scroll(dx, dy) {
      sx += dx;
      sy += dy;
      const x = Math.trunc(sx), y = Math.trunc(sy);
      sx -= x;
      sy -= y;
      if (x || y) nodes.push({ op: 'scroll', x, y });
      return api;
    },
    circle(x, y, radius, fill) {
      if (x !== side / 2 || y !== side / 2 || fill !== true) throw Error('Unexpected $roz circle');
      nodes.push({ op: 'circle', radius, color: graph.c.slice() });
      return api;
    },
  };
  lisp.setAPI(api);
  const piece = lisp.module(ROZ_SOURCE, true);
  lisp.cacheInitiated = true;
  await piece.boot(api);
  return () => {
    nodes = [];
    api.paintCount++;
    graph.color(255, 255, 255, 255);
    piece.paint(api);
    return nodes;
  };
}

export async function videotramp(host) {
  if (program !== ROZ_SOURCE) throw Error('The $roz kernel needs rebuilding');
  const next = await createControls();
  const { device } = host;
  const engine = await createEngine(device);
  let failure;
  const failed = error => { if (error) failure = error; };
  return {
    get pending() { return engine.pending; },
    get failure() { return failure || engine.failure; },
    step(layer) {
      const nodes = next();
      // Limit the validation scope to our own synchronous encoding/submission.
      // Never wait for a queue fence in the game's render loop.
      device.pushErrorScope('validation');
      let submitted;
      try {
        submitted = engine.render(nodes, { texture: host.pictures, layer, waitForCompletion: false });
        submitted.catch(failed);
      } finally { device.popErrorScope().then(failed, failed); }
      host.textureScale(layer, side, side);
      return { nodes, submitted };
    },
    dispose: () => engine.dispose(),
  };
}
