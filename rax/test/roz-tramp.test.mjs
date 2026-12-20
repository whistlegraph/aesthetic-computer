import test from 'node:test';
import assert from 'node:assert/strict';
import { createTextures, keyOf } from '../textures.mjs';
import { VIDEOTRAMP } from '../trampoline-props.mjs';
import { ROZ_SOURCE } from '../roz-wallpaper.mjs';
import { program, tableDigest } from '../roz-kernel.mjs';

const flush = () => new Promise(resolve => setTimeout(resolve, 0));
function rig({ webgpu = true, setup } = {}) {
  const log = [], key = keyOf(VIDEOTRAMP);
  const gpu = {
    pending: 0,
    step: layer => log.push(['gpu', layer]),
    dispose: () => log.push(['dispose']),
  };
  const host = {
    ...(webgpu ? { device: {}, pictures: {}, textureScale() {} } : {}),
    texture(layer, picture) {
      log.push(['cpu', layer]);
      return picture.pixels.byteLength;
    },
  };
  const textures = createTextures({
    host, layers: 2, now: () => 0,
    loaders: {
      async kidlisp(code, { width, height }) {
        return { width, height, step: () => new Uint8ClampedArray(width * height * 4) };
      },
      async videotramp(h) {
        assert.equal(h, host);
        log.push(['setup']);
        return setup ? setup(gpu) : gpu;
      },
    },
  });
  const open = async (id = key) => { textures.resolve(id); await flush(); };
  return { textures, gpu, key, open, log };
}

test('only the live $roz:128 mat asks for the baked kernel', async () => {
  assert.equal(program, ROZ_SOURCE);
  assert.match(tableDigest, /^[0-9a-f]{64}$/);
  for (const name of ['$roz', '$roz:64', '$roz:still:128', '$bop:128', VIDEOTRAMP]) {
    const { open, textures, log } = rig({ webgpu: name !== VIDEOTRAMP });
    await open(keyOf(name));
    textures.tick(1);
    assert.deepEqual(log, [['cpu', 0]]);
  }
});

test('the mat respects distance, holds busy feedback and reacquires an evicted layer', async () => {
  const { textures: t, key, open, log, gpu } = rig();
  t.config.keepFrames = 1;
  await open();
  t.hint(key, 6);
  assert.equal(t.tick(0), 0);
  assert.equal(t.sources()[0].backend, 'webgpu');
  t.resolve(key);
  t.tick(49);
  gpu.pending = 2;
  t.resolve(key);
  t.tick(50);
  assert.equal(t.sources()[0].frames, 1);
  gpu.pending = 0;
  t.resolve(key);
  t.tick(51);
  t.tick(52); t.tick(53);
  assert.equal(t.sources()[0].layer, -1);
  await open(keyOf('$bop:128'));
  t.tick(54);
  t.resolve(key);
  t.tick(101);
  assert.deepEqual(log, [['setup'], ['gpu', 0], ['gpu', 0], ['cpu', 0], ['gpu', 1]]);
  assert.equal(t.sources()[0].frames, 3);
  t.destroy(); t.destroy();
  assert.equal(log.filter(([what]) => what === 'dispose').length, 1);
});

test('failed setup, rejection and a synchronous draw fault fall back to the CPU', async () => {
  for (const error of ['setup', 'lost', 'draw']) {
    const fail = () => { throw Error('test failure'); };
    const { textures: t, gpu, key, open, log } = rig({ setup: error === 'setup' ? fail : null });
    await open();
    if (error === 'lost') gpu.failure = 'lost';
    if (error === 'draw') gpu.step = fail;
    assert.equal(t.tick(0), 65536);
    t.resolve(key);
    assert.equal(t.tick(60), 65536);
    assert.deepEqual(log.slice(-2), [['cpu', 0], ['cpu', 0]]);
    assert.equal(log.filter(([what]) => what === 'dispose').length, Number(error !== 'setup'));
    assert.equal(t.sources()[0].backend, undefined);
    assert.equal(t.picture(key).pixels.length, 65536);
    assert.deepEqual(t.stats().failed, []);
  }
});

test('a graph that finishes loading after the view closes is released', async () => {
  let complete;
  const { textures, open, log } = rig({ setup: gpu => new Promise(res => { complete = () => res(gpu); }) });
  await open();
  textures.destroy();
  complete();
  await flush();
  assert.deepEqual(log, [['setup'], ['dispose']]);
});
