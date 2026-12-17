import assert from 'node:assert/strict';
import test from 'node:test';
import { exitTarget } from '../prompt-layer.mjs';

test('the default exit remains the AC prompt', () => {
  assert.equal(exitTarget,'prompt');
});

test('Steam requests its own menu without creating an AC frame or changing rooms', async t => {
  const events = [];
  const saved = Object.getOwnPropertyDescriptors(globalThis);
  t.after(() => {
    for (const key of ['window','raxSteam']) {
      if (saved[key]) Object.defineProperty(globalThis,key,saved[key]);
      else delete globalThis[key];
    }
  });
  globalThis.raxSteam = true;
  globalThis.window = new EventTarget();
  window.addEventListener('rax:menu', e => events.push(e.type));
  const {promptLayer,exitTarget} = await import('../prompt-layer.mjs?steam-test');
  assert.equal(exitTarget,'menu');
  const layer = promptLayer({enter:()=>assert.fail('game lost its seat')});
  layer.warm();
  layer.chart(null);
  layer.retune();
  assert.equal(layer.restore(),false);
  assert.deepEqual(events,[]);
  layer.show();
  assert.deepEqual(events,['rax:menu']);
});
