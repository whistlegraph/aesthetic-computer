import test from 'node:test';
import assert from 'node:assert/strict';
import {constants, runInNewContext} from 'node:vm';
import {gameWorker} from '../../public/oskie/runtime.mjs';

// Drive the serialized worker with a display clock and a 5 ms paint.
async function player(display = true) {
  let now = 100, callback;
  const stats = {paints:0, steps:0};
  const self = {addEventListener(){}, postMessage(d){assert.equal(d.type, 'ready', d.error);}};
  if (display) self.requestAnimationFrame = fn => { callback = fn; };
  const source = 'export function sim(a){a.tone(440)} export function paint(a){a.wipe()}';
  const canvas = {width:390, height:844, getContext:() => ({
    setTransform(){}, fillRect(){stats.paints++; now += 5;},
  })};
  runInNewContext('('+gameWorker+')()', {
    self, Blob, performance:{now:() => now}, postMessage(){stats.steps++;},
    URL:{createObjectURL:() => 'data:text/javascript,' + encodeURIComponent(source)},
    setTimeout(fn, ms){callback = fn; stats.delay = ms;},
  }, {importModuleDynamically:constants.USE_MAIN_CONTEXT_DEFAULT_LOADER});
  const bundle = {manifest:{entry:'game.mjs'}, files:{'game.mjs':{text:source}}};
  await self.onmessage({data:{type:'start', canvas, bundle}});
  return {stats, tick(ms){now = 100 + ms; callback(now);}};
}

test('standalone games paint at most 60 times per second and simulate at 60 Hz', async () => {
  for (const hz of [30,60,66,90,120,144]) {
    const {stats, tick} = await player();
    for (let i=1; i<=hz*3; i++) tick(1000*i/hz);
    assert.ok(Math.abs(stats.paints - 1 - Math.min(hz,60)*3) <= 1, hz+' Hz paints '+stats.paints);
    assert.ok(Math.abs(stats.steps - 180) <= 1, hz+' Hz steps '+stats.steps);
    const before = {...stats};
    tick(9000);
    tick(9008);
    assert.equal(stats.paints, before.paints + 1, 'no burst after a suspension');
    assert.ok(stats.steps <= 180 + 6, 'at most 100 ms of the suspension is simulated');
  }
});

test('a worker without animation frames subtracts paint time from the timer', async () => {
  const {stats, tick} = await player(false);
  assert.equal(stats.delay, 1000/60 - 5);
  tick(5 + stats.delay);
  assert.equal(stats.paints, 2);
});
