// 🎙️ The trick calls on a live local client: a run of clean bounces is counted
// aloud a number at a time, and leaving the mat ends it with a ranked card.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, readFile, readdir, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { raxballVoice } from '../raxball-voice.mjs';
import { CFG, STAGE } from '../world.mjs';
import { BOWL_TRAMPOLINE } from '../trampoline.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-trick-calls-'));
// Any short recording stands in for the announcer: the page only needs sound to decode and sing.
const clips = new URL('../voice/clips/', import.meta.url);
const mp3 = (await readFile(new URL((await readdir(clips)).find(name => name.startsWith('1-')), clips))).toString('base64');
const rendered = [];
const ballVoice = raxballVoice(async text => { rendered.push(text); return { mp3, starts: text.split(' ').map((_, i) => i * .12) }; });
const app = createRaxServer({ stateDir: dir, guests: true, listHandles: async () => ['jumper'], ballVoice,
  verifyIdentity: async token => ({ handle: token, sub: 'test:' + token }) });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: process.env.RAX_CHROME_CHANNEL || undefined,
    args: ['--disable-webgl', '--autoplay-policy=no-user-gesture-required'] });
  const page = await browser.newPage({ viewport: { width: 800, height: 480 } });
  const errors = [], asked = [];
  page.on('pageerror', e => errors.push(e.message));
  page.on('response', r => { const key = r.url().split('/raxball-voice/')[1]; if (key) asked.push(key + ':' + r.status()); });
  await page.addInitScript(() => {
    window.acTOKEN = 'jumper';
    window.RTCPeerConnection = undefined;
    // Count the announcer's takes as they start: only a voice take is a 24 kHz buffer.
    window.takes = 0;
    const start = AudioBufferSourceNode.prototype.start;
    AudioBufferSourceNode.prototype.start = function (...args) {
      if (this.buffer?.sampleRate === 24000) window.takes++;
      return start.apply(this, args);
    };
  });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug&grain=0&lens=0');
  await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player);
  const seat = await page.evaluate(() => {
    document.querySelector('#game').setAttribute('data-inspect-hud', '');
    return raxDebug().seat;
  });
  const match = app.rooms.get(STAGE).match;
  match.lastWash = null;
  match.now = () => Date.UTC(2026, 11, 13, 0, 1, 30);
  const rider = () => match.seats[seat].player;
  // Every call the room makes, as its screens are told it.
  const called = [], emit = match.emit.bind(match);
  match.emit = (type, fields) => { if (type === 'trickcall') called.push(fields); return emit(type, fields); };
  const until = async (test, what) => {
    for (let i = 0; i < 400; i++) { const found = test(); if (found) return found; await new Promise(r => setTimeout(r, 25)); }
    assert.fail('timed out waiting for ' + what);
  };
  const region = (id, shown = true) => page.waitForFunction(([id, shown]) => {
    const { grid, hudRegions } = document.querySelector('#game').raxStats || {};
    if (!hudRegions) return;
    const marker = hudRegions.find(r => r.id === id);
    return shown ? marker && { grid, marker } : !marker;
  }, [id, shown], { timeout: 20000 }).then(r => r.jsonValue());
  const streak = count => page.waitForFunction(n => document.querySelector('#game').raxStats?.trampolineBeat?.streak === n, count, { timeout: 16000 });
  await region('trick-end', false);
  Object.assign(rider(), { x: 0, z: 0, y: CFG.eyeHeight, vx: 0, vy: 0, vz: 0,
    onGround: true, sitting: false, skyEntry: false, life: rider().life + 1 });
  await page.waitForFunction(() => Math.hypot(raxDebug().player.x, raxDebug().player.z) < .1);
  await page.mouse.click(400, 240); // (a gesture, so the page's sound may start)
  await page.keyboard.down('Space');
  await streak(1);
  await page.keyboard.up('Space');
  await streak(4);
  await until(() => called.some(c => c.kind === 'count' && c.count === 4), 'the fourth count'); // (the page runs ahead of the room)
  const counted = called.filter(c => c.kind === 'count').map(c => c.count);
  assert.deepEqual(counted, [1, 2, 3, 4], 'the room counted each bounce once');
  await page.waitForFunction(() => window.takes >= 2, null, { timeout: 8000 });
  await page.keyboard.down('KeyW');
  await page.waitForFunction(radius => Math.hypot(raxDebug().player.x, raxDebug().player.z) > radius, BOWL_TRAMPOLINE.half);
  await page.keyboard.up('KeyW');
  const { grid, marker } = await region('trick-end');
  assert.ok(marker.w > 0 && marker.h > 0);
  assert.ok(marker.x >= 0 && marker.y >= 0 && marker.x + marker.w <= grid.width && marker.y + marker.h <= grid.height, 'the card is on the screen');
  if (process.env.RAX_TRICK_CAPTURE) await page.screenshot({ path: join(process.env.RAX_TRICK_CAPTURE, 'trick-end.png') });
  const end = await until(() => called.find(c => c.kind === 'end'), 'the end of the run');
  assert.equal(end.game, 'bounce');
  assert.ok(end.count >= 4 && end.rank === 1 && end.record, 'the first run is the record');
  assert.deepEqual(end.top, [['@jumper', end.count]]);
  const takes = await page.evaluate(() => window.takes);
  await page.waitForFunction(n => window.takes > n, takes, { timeout: 8000 }); // (the total, then "new record")
  for (const key of ['n-1:200', 'n-2:200', 'n-3:200', 'e-bounce-' + end.count + ':200', 'record:200']) assert.ok(asked.includes(key), key + ' in ' + asked);
  assert.ok(rendered.includes('One!') && rendered.includes('NEW RECORD!!!'));
  await region('trick-end', false); // (the card goes away by itself)
  assert.deepEqual(errors, []);
  console.log('Trick calls count a run of bounces aloud (' + counted.join(', ') + '), end it with a ranked card and sing ' + (takes + 1) + '+ takes.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
