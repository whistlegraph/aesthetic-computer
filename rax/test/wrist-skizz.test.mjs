import test from 'node:test';
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { wristSkizz, wristPixels } from '../wrist.mjs';

// How many runs of one colour a face is, row by row: what the view makes it of (view.mjs gridModel).
const runs = (px, cols, rows) => {
  let n = 0;
  for (let j = 0; j < rows; j++) for (let i = 0; i < cols; i++) {
    const k = (j * cols + i) * 4;
    if (!i || px[k] !== px[k - 4] || px[k + 1] !== px[k - 3] || px[k + 2] !== px[k - 2]) n++;
  }
  return n;
};
const differing = (a, b) => { let n = 0; for (let k = 0; k < a.length; k += 4) if (a[k] !== b[k] || a[k + 1] !== b[k + 1] || a[k + 2] !== b[k + 2]) n++; return n; };

test('📺 a face losing its signal is other pixels, and the face it was is left alone', () => {
  const { cols, rows, pixels } = wristPixels(384, { kind: 'clock', h: 17, m: 43, s: 20 }), was = pixels.slice();
  const hard = wristSkizz(pixels, cols, rows, 1, 5000);
  assert.equal(differing(pixels, was), 0, 'the pixels given are not written on');
  assert.equal(hard.length, pixels.length);
  assert.ok(differing(hard, pixels) > cols * rows * 0.02, 'it is seen');
  assert.equal(differing(wristSkizz(pixels, cols, rows, 1, 4990), hard), 0, 'the same within a thirtieth of a second');
  assert.ok(differing(wristSkizz(pixels, cols, rows, 1, 5050), hard) > 0, 'and another after it');
  for (let k = 3; k < hard.length; k += 4) assert.equal(hard[k], 255);
});

test('📺 it is still a face of runs: the view can make it thirty times a second', () => {
  const { cols, rows, pixels } = wristPixels(384, { kind: 'clock', h: 17, m: 43, s: 20 });
  for (const now of [0, 333, 700, 1234, 5000]) assert.ok(runs(wristSkizz(pixels, cols, rows, 1, now), cols, rows) < runs(pixels, cols, rows) * 3 + 2500, `no face of specks at ${now}`);
});

test('📺 with motion reduced it is a thin static: nothing torn, rolled or dropped', () => {
  const { cols, rows, pixels } = wristPixels(384, { kind: 'clock', h: 17, m: 43, s: 20 });
  const mild = wristSkizz(pixels, cols, rows, 1, 5000, true), n = differing(mild, pixels);
  assert.ok(n > 0 && n < cols * rows * 0.03, 'a few dashes of it');
  assert.equal(differing(wristSkizz(pixels, cols, rows, 1, 5200, true), mild), 0, 'held a quarter of a second');
});

test('⌚ the wrist is kept with the look through an outage, and raised again for the body set down after', async () => {
  const client = await readFile(new URL('../client.mjs', import.meta.url), 'utf8');
  assert.match(client, /outageLook = \{ room, yaw, pitch, at: Date\.now\(\), wrist: wristOut && !replay\?\.held \? \{ tab: wristTab, page: wristPage, x: wristCursor\.x, y: wristCursor\.y, zoom: wristMagnification, wheel: wheelZoom \} : null \};/);
  assert.match(client, /if \(back\?\.wrist && own\.alive && !own\.bike\) raiseKeptWrist\(back\.wrist\);/);
  assert.match(client, /if \(locked\(\) && !\(snapshot && wristOut\)\) document\.exitPointerLock\(\);/, 'the mouse stays the wrist\'s pointer');
  assert.match(client, /const loss = lostOf\(now\);/);
  assert.match(client, /silence: roomDistortion\(loss, now,/);
  assert.match(client, /wristSkizz: \(skizzNow = skizzOf\(now, loss\)\)/, 'the face\'s signal goes by the same quiet as the picture\'s');
});
