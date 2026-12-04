import assert from 'node:assert/strict';
import { createHash } from 'node:crypto';
import test from 'node:test';
import { setImmediate as ready } from 'node:timers/promises';
import { createRozWallpaper, ROZ_SOURCE } from '../roz-wallpaper.mjs';

const screen = (width, height) => ({width, height, pixels:new Uint8ClampedArray(width * height * 4)});

test('the wallpaper uses the published $roz source', () => {
  assert.equal(createHash('sha256').update(ROZ_SOURCE).digest('hex'), '7f15157c6fd3351411aecd40801539d5af142e965dfced52618f06649d693709');
});

test('two faces share one six-fps program and keep their controls out of the cache', async () => {
  let loads = 0, steps = 0;
  const tile = new Uint8ClampedArray(32 * 24 * 4);
  const paint = createRozWallpaper(async () => {
    loads++;
    return { step() {
      steps++;
      for (let i=0;i<tile.length;i+=4) {
        tile[i] = (steps * 40 + i / 4) % 256;
        tile[i+1] = 90;
        tile[i+2] = 200;
      }
      return tile;
    } };
  });
  const radio = screen(64,48), wrist = screen(96,72);
  paint(radio,0);
  paint(wrist,0);
  await ready();
  paint(radio,10);
  paint(wrist,20);
  assert.equal(loads,1);
  assert.equal(steps,1);
  assert.deepEqual(radio.pixels.slice(0,4),wrist.pixels.slice(0,4));
  const back = radio.pixels.slice();
  radio.pixels.fill(255);
  paint(radio,100);
  assert.deepEqual(radio.pixels,back);
  assert(Math.max(...radio.pixels.filter((_,i)=>i%4!==3)) < 64);
  paint(radio,179);
  assert.equal(steps,2);
  assert.notDeepEqual(radio.pixels,back);
  paint(wrist,99999);
  assert.equal(steps,3,'a hidden tab never catches up missed ticks');
});

test('an unavailable runtime leaves a quiet opaque face', async () => {
  const face = screen(12,5);
  let loads = 0;
  const paint = createRozWallpaper(async () => { loads++; throw Error('offline'); });
  paint(face,0);
  await ready();
  paint(face,2000);
  assert.equal(loads,1);
  for(let i=0;i<face.pixels.length;i+=4) assert.deepEqual([...face.pixels.slice(i,i+4)],[16,20,30,255]);
});
