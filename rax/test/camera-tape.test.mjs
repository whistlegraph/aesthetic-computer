import test from 'node:test';
import assert from 'node:assert/strict';
import Zip from 'jszip';
import { cameraArchive, spliceCameraTapes } from '../camera-tape.mjs';

test('source tapes splice in director order and keep the exact stereo samples', async () => {
  async function clip(value) {
    const pcm = new Int16Array(3200).fill(value);
    return cameraArchive(Zip, [Uint8Array.of(value)], pcm, { director: 'jeffrey' });
  }
  const files = new Map([
    ['!a', await clip(9)],
    ['!b', await clip(12)],
  ]);
  const edit = await spliceCameraTapes(Zip, ['!b', '!a'], (c) => files.get(c), 'jeffrey');
  const zip = await Zip.loadAsync(edit.file);
  assert.equal(edit.seconds, 2 / 30);
  assert.deepEqual(Array.from(await zip.file('frame-00000.png').async('uint8array')), [12]);
  assert.deepEqual(Array.from(await zip.file('frame-00001.png').async('uint8array')), [9]);
  const wav = await zip.file('soundtrack.wav').async('arraybuffer');
  assert.equal(new DataView(wav).getInt16(44, true), 12);
  assert.equal(new DataView(wav).getInt16(6444, true), 9);
  const slate = JSON.parse(await zip.file('camera.json').async('string'));
  assert.deepEqual(slate.edits, [
    { code: '!b', startFrame: 0, frames: 1 },
    { code: '!a', startFrame: 1, frames: 1 },
  ]);
  assert.equal(slate.director, 'jeffrey');
  await assert.rejects(
    spliceCameraTapes(Zip, ['!a'], (c) => files.get(c), 'jeffrey'),
    /at least two/,
  );
});
