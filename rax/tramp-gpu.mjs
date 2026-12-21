// A videotramp borrows the Bowl's device, texture layer and clock. KidLisp
// resolves the commands. Each kernel owns its feedback between paints.
import { KidLisp } from './ac/lib/kidlisp.mjs';
import * as graph from './ac/lib/graph.mjs';
import { TRAMP_SIDE as side } from './videotramp.mjs';

export async function createTrampPainter(source, drawings) {
  const lisp = new KidLisp();
  const screen = { width: side, height: side, pixels: new Uint8ClampedArray(side * side * 4) };
  const api = {
    screen, paintCount: 0, params: [], colon: [], sound: {}, net: {},
    clock: { time: () => new Date(), resync() {} }, system: { fps: 60 },
    hud: { hidden: () => true, label() {}, tinyLabel() {}, qr() {} },
    // The kernel owns both pages, their initial fill and the final paste.
    page() {}, wipe() {}, paste() {}, unmask() {}, fps() {}, needsPaint() {}, toggleHUD() {},
    inkrn: () => graph.c.slice(),
    ink(...args) { graph.color(...graph.findColor(...args)); return api; },
    ...drawings,
  };
  lisp.setAPI(api);
  const piece = lisp.module(source, true);
  lisp.cacheInitiated = true;
  await piece.boot(api);
  return () => {
    api.paintCount++;
    graph.color(255, 255, 255, 255);
    piece.paint(api);
  };
}

export function runTramp(host, engine, next) {
  const { device } = host;
  let failure;
  const failed = error => { if (error) failure = error; };
  return {
    get pending() { return engine.pending; },
    get failure() { return failure || engine.failure; },
    step(layer) {
      const nodes = next();
      // Scope only our own synchronous submission. The Bowl must never
      // wait for a fence or capture an error from another drawing.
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
