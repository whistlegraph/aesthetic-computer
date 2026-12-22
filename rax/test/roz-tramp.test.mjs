import test from 'node:test';
import assert from 'node:assert/strict';
import { createTextures, keyOf } from '../textures.mjs';
import { TRAMP_SOURCES, trampTexture } from '../videotramp.mjs';
import { ROZ_SOURCE } from '../roz-wallpaper.mjs';
import { program, tableDigest } from '../roz-kernel.mjs';

const flush = () => new Promise(resolve => setTimeout(resolve, 0));
function rig({ webgpu = true, setup } = {}) {
  const log = [], key = keyOf(trampTexture('roz'));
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
      async videotramp(h, code) {
        assert.equal(h, host);
        log.push(['setup', code]);
        return setup ? setup(gpu) : gpu;
      },
    },
  });
  const open = async (id = key) => { textures.resolve(id); await flush(); };
  return { textures, gpu, key, open, log };
}

test('only the pinned live mat sizes ask for their own GPU kernel', async () => {
  assert.equal(program, ROZ_SOURCE);
  assert.match(tableDigest, /^[0-9a-f]{64}$/);
  for (const code of Object.keys(TRAMP_SOURCES)) {
    const { open, textures, log } = rig();
    await open(keyOf(trampTexture(code)));
    textures.tick(1);
    assert.deepEqual(log, [['setup', code], ['gpu', 0]]);
    textures.destroy();
    const cpu = rig({ webgpu: false });
    await cpu.open(keyOf(trampTexture(code)));
    cpu.textures.tick(1);
    assert.deepEqual(cpu.log, [['cpu', 0]]);
  }
  for (const name of ['$roz', '$roz:64', '$bop:256', '$pie:128']) {
    const { open, textures, log } = rig();
    await open(keyOf(name));
    textures.tick(1);
    assert.deepEqual(log, [['cpu', 0]]);
  }
});

test('the reduced motion mat uploads only the final still, including after a change', async () => {
  for (const code of Object.keys(TRAMP_SOURCES)) {
    const { open, textures, log } = rig();
    const key = keyOf(trampTexture(code, true));
    await open(key);
    for (let i=0; i<60; i++) {
      textures.resolve(key);
      textures.tick(i*50);
    }
    assert.ok(textures.picture(key), code);
    assert.deepEqual(log, [['cpu', 0]], code);
    textures.destroy();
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
  await open(keyOf('$pie:128'));
  t.tick(54);
  t.resolve(key);
  t.tick(101);
  assert.deepEqual(log, [['setup', 'roz'], ['gpu', 0], ['gpu', 0], ['cpu', 0], ['gpu', 1]]);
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
  assert.deepEqual(log, [['setup', 'roz'], ['dispose']]);
});
