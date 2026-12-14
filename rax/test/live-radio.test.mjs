import assert from 'node:assert/strict';
import test from 'node:test';
import { liveRadios } from '../episode-deck.mjs';
import { wristStations } from '../sfx.mjs';

const host = { alive: true, x: 0, y: 1.6, z: 0, yaw: 0, wrist: true, raxRadio: 80 };
const speaker = { x: 0, y: 2, z: 12 };
const [ac, kpbj] = wristStations;

function listen(players, channel, volume = 1, at = host) {
  const calls = {};
  liveRadios({
    roomRadio(id, origin, station, gain) {
      calls[id] = origin && station ? [station.id, gain] : null;
    },
  }, players, at, speaker, channel, volume);
  return calls;
}

test('LIVE preserves the pool volume and mixes a different public wrist station', () => {
  assert.deepEqual(listen([host], kpbj, .7), { tower: ['kpbj', .7], wrist: ['ac', .8] });
  assert.deepEqual(listen([host], null), { tower: null, wrist: ['ac', .8] });
  assert.deepEqual(listen([], ac), { tower: ['ac', 1], wrist: null });
});

test('one copy of Rax Radio follows the stronger speaker', () => {
  assert.deepEqual(listen([host], ac), { tower: null, wrist: ['ac', .8] });
  assert.deepEqual(listen([{ ...host, z: 9 }], ac), { tower: ['ac', 1], wrist: null });
});

test('no archived defaults, headphones, absent wrists or muted feeds on LIVE', () => {
  const off = { tower: null, wrist: null };
  for (const flags of [{ wrist: false }, { alive: false }, { phones: 1 }, { raxRadio: 0 },
    { episodeRole: 'skater', raxRadio: undefined }, { z: 50 }]) {
    assert.deepEqual(listen([{ ...host, ...flags }], null), off);
  }
  assert.deepEqual(listen([], ac, 0), off);
  assert.deepEqual(listen([host], ac, 1, null), off);
});
