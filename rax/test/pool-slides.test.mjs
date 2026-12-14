import assert from 'node:assert/strict';
import test from 'node:test';
import { setImmediate } from 'node:timers/promises';
import { createPanel } from '../panel.mjs';
import { poolPiece, poolSlides } from '../pieces/pool-panel.mjs';

const path = 'https://aesthetic.computer/media/@dreamdealer/painting/';
const a = path + '2023.1.01.png', b = path + '2026.2.02.png';

test('UTC controls slide order, failed and foreign images are skipped, and frames are cached', async () => {
  const calls = [];
  const gallery = poolSlides(async () => [
    a, a, a+'?draft', 'http://untrusted.example/image.png', b.replace('@dreamdealer','@someone'), b, path+'3.png',
  ], async (url,w,h) => {
    calls.push(url);
    assert.deepEqual([w,h],[208,156]);
    if (url.endsWith('/3.png')) throw Error('unavailable');
    return url;
  });
  const show = utc => gallery(utc,208,156);
  assert.equal(show(8000),null);
  await setImmediate();
  assert.deepEqual(calls,[b,path+'3.png',a]);
  assert.equal(show(8000),b);
  assert.equal(show(16000),a);
  assert.equal(show(24000),a);
  assert.equal(show(32000),b);
  assert.equal(calls.length,3);
});

test('collection failure falls back to controls and retries once a minute', async () => {
  let count = 0;
  const gallery = poolSlides(async () => { if (++count === 1) throw Error('offline'); return [b]; }, async url=>url);
  const show = utc => gallery(utc,208,156);
  assert.equal(show(0),null);
  await setImmediate();
  assert.equal(show(59999),null);
  assert.equal(count,1);
  show(60000);
  await setImmediate();
  assert.equal(show(60001),b);
});

test('the idle wall shows art and aiming restores radio and ticket controls', () => {
  const slides = [24,65].map(c=>new Uint8ClampedArray(208*156*4).fill(c));
  let time=0, station;
  const piece = poolPiece({clock:()=>time,stations:()=>[{id:'ac',label:'ac'}],
    current:()=>null,tune:id=>station=id,status:()=>'off',signal:()=>({})},
    utc=>slides[utc/8000]);
  const panel = createPanel({piece,cols:208,rows:156});
  panel.step();
  assert.deepEqual(panel.pixels,slides[0]);
  panel.step();
  assert.equal(panel.frame,1);
  time=8000;
  panel.step();
  assert.deepEqual(panel.pixels,slides[1]);
  panel.act('move',50,75);
  panel.step();
  assert.notDeepEqual(panel.pixels,slides[1]);
  panel.act('touch',50,75);
  panel.act('lift',50,75);
  panel.step();
  assert.equal(station,'ac');
  piece.receive({waiting:0,tickets:[]},performance.now());
  panel.step();
  const tickets=panel.pixels.slice();
  panel.act('move',-1,-1);
  panel.step();
  assert.deepEqual(panel.pixels,slides[1]);
  panel.act('move',12,12);
  panel.step();
  assert.deepEqual(panel.pixels,tickets);
});
