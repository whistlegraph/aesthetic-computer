import assert from 'node:assert/strict';
import test from 'node:test';
import { createPanel } from '../panel.mjs';
import * as dial from '../pieces/tower-dial.mjs';

const stations = [
  { id: 'ac', label: 'RAX RADIO' },
  { id: 'kpbj', label: 'KPBJ' },
  { id: 'r8dio', label: 'r8Dio' },
];
test('receiver scope displays signed min/max samples, silence and station changes', () => {
  let on = stations[0],
    samples = new Float32Array(192),
    status = 'RAX RADIO';
  const panel = createPanel({
    id: 'test-dial',
    piece: dial,
    cols: 64,
    rows: 78,
    host: {
      radio: {
        stations: () => stations,
        current: () => on,
        status: () => status,
        waveform: () => samples,
        tune: (id) => {
          on = stations.find((s) => s.id === id);
        },
      },
    },
  });
  const rgb = (x, y) =>
    Array.from(panel.pixels.subarray((y * 64 + x) * 4, (y * 64 + x) * 4 + 3));
  const pink = [255, 125, 194];
  panel.step();
  for (let x = 4; x < 60; x++) assert.deepEqual(rgb(x, 8), pink);
  assert.notDeepEqual(rgb(20, 4), pink);
  const idle = panel.frame;
  panel.step();
  assert.equal(
    panel.frame,
    idle,
    'steady signal does not invalidate the surface',
  );
  samples[2 * 20] = 1;
  samples[2 * 83 + 1] = -1;
  panel.step();
  assert.deepEqual(rgb(4 + 12, 3), pink, 'positive peak reaches top');
  assert.deepEqual(rgb(4 + 48, 13), pink, 'negative trough reaches bottom');
  assert.notDeepEqual(rgb(4 + 12, 13), pink);
  for (const [name, idx] of [
    ['kpbj', 1],
    ['r8dio', 2],
    ['off', 3],
  ]) {
    const { x, y } = dial.stepCursor(22.5, idx, stations.length);
    panel.act('touch', x, y);
    panel.act('lift', x, y);
    assert.equal(on?.id || 'off', name);
  }
  samples = null;
  status = 'off';
  panel.step();
  const off = panel.pixels.slice(0, 64 * 15 * 4);
  status = 'tuning';
  on = stations[1];
  panel.step();
  assert.notDeepEqual(
    panel.pixels.slice(0, off.length),
    off,
    'a receiver with no samples shows its tuning state',
  );
});
