// 👂 Sound sight (sound-sight.mjs): what is kept, which one the aim is on, and what that does to the mix.
import assert from 'node:assert/strict';
import { test } from 'node:test';
import { DUCK, LIFT, heard, heardBodies, pickSource, sightBus, sightDrop, sightFrame, sightHover, sightMarks, sightMix, sightOpen, sightSources } from '../sound-sight.mjs';

const flat = (x, y, z) => (z > 0 ? { x: x / 10, y: y / 10, depth: z } : null); // (a picture 20 across, looking down +z)
const close = () => sightFrame(false);

test('closed, nothing is kept and nothing is turned', () => {
  close();
  heard('board:0', 'board', { x: 0, y: 0, z: 5 }, 1, { can: true });
  heardBodies([{ alive: true, phones: 1, x: 0, y: 1, z: 1 }]);
  assert.equal(sightOpen(), false);
  assert.deepEqual(sightSources(), []);
  assert.equal(sightMix('board:0'), 1);
});

test('what lasts is said each frame; a one-shot stays a moment and two at one spot are one', () => {
  close();
  assert.equal(sightFrame(true, null, 1000), true);
  heard('board:0', 'board', { x: 1, y: 0, z: 5 }, .5, { owner: 0, can: true });
  heard(null, 'shot', { x: 3, y: 1, z: 5 }, 1, { now: 1000 });
  heard(null, 'sound', { x: 3.1, y: 1.1, z: 5.1 }, .6, { now: 1000 }); // (the round's own noise, through the same place)
  heard(null, 'sound', { x: NaN, y: 0, z: 0 }, 1);
  assert.deepEqual(sightSources().map(s => s.kind), ['board', 'shot']);
  sightFrame(true, null, 1400);
  assert.deepEqual(sightSources().map(s => s.kind), ['shot'], 'the board must say itself again');
  sightFrame(true, null, 1800);
  assert.deepEqual(sightSources(), []);
  close();
});

test('one id said twice in a frame is one source, as loud as the louder', () => {
  close(); sightFrame(true);
  heard('eye:7', 'drone', { x: 0, y: 2, z: 4 }, .3, { can: true });
  heard('eye:7', 'drone', { x: 0, y: 2, z: 4 }, .8);
  assert.equal(sightSources().length, 1);
  assert.equal(sightSources()[0].level, .8);
  assert.equal(sightSources()[0].can, true);
  close();
});

test('the nearest to the aim within reach is picked', () => {
  const marks = [{ id: 'a', x: 40, y: 0 }, { id: 'b', x: -10, y: 5 }, { id: 'c', x: 200, y: 200 }];
  assert.equal(pickSource(marks), 'b');
  assert.equal(pickSource(marks, { x: 190, y: 190 }), 'c');
  assert.equal(pickSource(marks, { x: 0, y: 0 }, 5), null);
  assert.equal(pickSource([]), null);
});

test('marks: on the screen, clear of the HUD, the aimed-at one named and lifted while the rest duck', () => {
  close();
  sightFrame(true, seat => ['@ada'][seat]);
  heardBodies([{ alive: true, phones: 2, loud: 100, x: 0, y: 1, z: 5 }, { alive: true, x: 2, y: 1, z: 5 }, { alive: false, phones: 1, x: 4, y: 1, z: 5 }], 3);
  heard('board:0', 'board', { x: 4, y: 0, z: 5 }, 1, { owner: 0, can: true });
  heard('eye:1', 'drone', { x: -4, y: 0, z: 5 }, .5, { can: true });
  heard('eye:2', 'drone', { x: 0, y: 0, z: -5 }, .5, { can: true }); // behind the eye
  heard('radio:tower', 'radio', { x: 9, y: 9, z: 5 }, 1, { can: true }); // under a HUD box
  const taken = [{ id: 'clock', x: 150, y: 0, w: 50, h: 20 }];
  let marks = sightMarks(flat, 200, 200, 1, { x: 0, y: 8 }, taken);
  assert.deepEqual(marks.map(m => m.id).sort(), ['board:0', 'eye:1', 'phones:0']);
  const hot = marks.find(m => m.hot);
  assert.equal(hot.id, 'phones:0');
  assert.equal(hot.name, '@ada: headphones');
  assert.ok(hot.r > marks.find(m => m.id === 'eye:1').r, 'louder is wider');
  // (Headphones have nothing in this page's mix: aimed at, nothing else is turned down.)
  assert.equal(sightMix('board:0'), 1);
  marks = sightMarks(flat, 200, 200, 1, { x: 42, y: 0 }, taken);
  assert.equal(marks.find(m => m.hot).name, '@ada: skateboard');
  assert.equal(sightHover(), 'board:0');
  assert.equal(sightMix('board:0'), LIFT);
  assert.equal(sightMix('eye:1'), DUCK);
  // A frame with no picture drawn: nothing is aimed at any more.
  sightFrame(true); sightFrame(true);
  assert.equal(sightHover(), null);
  assert.equal(sightMix('eye:1'), 1);
  close();
});

test('a voice\'s gain follows the aim, and goes back to itself when the sight closes', () => {
  close();
  const asks = [], param = { value: 1, setTargetAtTime: (v) => asks.push(v) };
  const audio = { createGain: () => ({ gain: param, context: { currentTime: 1 }, connect() {} }) };
  sightBus(audio, 'board:0', {});
  sightFrame(true);
  heard('board:0', 'board', { x: 0, y: 0, z: 5 }, 1, { can: true });
  heard('eye:1', 'drone', { x: 8, y: 0, z: 5 }, 1, { can: true });
  sightMarks(flat, 200, 200, 1);
  sightFrame(true);
  assert.deepEqual(asks, [LIFT]);
  heard('board:0', 'board', { x: 0, y: 0, z: 5 }, 1, { can: true });
  heard('eye:1', 'drone', { x: 8, y: 0, z: 5 }, 1, { can: true });
  sightMarks(flat, 200, 200, 1, { x: 80, y: 0 });
  sightFrame(true);
  assert.deepEqual(asks, [LIFT, DUCK]);
  sightFrame(true); // (the same again: nothing asked)
  close();
  assert.deepEqual(asks, [LIFT, DUCK, 1]);
  close();
  assert.equal(asks.length, 3, 'closed, the mixer is left alone');
  sightDrop('board:0');
});
