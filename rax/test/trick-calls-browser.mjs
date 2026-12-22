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
const app = createRaxServer({ stateDir: dir, guests: true, defaultBowlMode: 'open', listHandles: async () => ['jumper'], ballVoice,
  verifyIdentity: async token => ({ handle: token, sub: 'test:' + token }), resolveHandleColors: async () => null });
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
  });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug&grain=0&lens=0');
  await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player);
  const seat = await page.evaluate(async () => {
    const game = document.querySelector('#game');
    game.setAttribute('data-inspect-hud', '');
    // Match the actual audio buffer to the take the game requested. Other
    // effects also use 24 kHz, and a prefetched number may never play.
    const { loadCall } = await import('./ball-calls.mjs');
    const { bounceChoir } = await import('./trampoline-clock.mjs');
    // The rim speaker mixes a new buffer for each harmony. Compare the
    // samples with the choir for that number, including the decoded fallback.
    const harmonies = new WeakMap();
    function matches(take, key, source) {
      if (!take || !source) return false;
      if (take === source) return true;
      const n = key.startsWith('n-') && Number(key.slice(2));
      if (n < 2 || take.length !== source.length || take.sampleRate !== source.sampleRate) return false;
      if (!harmonies.has(source)) harmonies.set(source, bounceChoir(source.getChannelData(0), source.sampleRate, n));
      const pcm = take.getChannelData(0);
      return harmonies.get(source).every((v, i) => pcm[i] === v);
    }
    const clips = new Map(), request = window.fetch;
    window.fetch = (...args) => {
      const response = request(...args);
      const key = String(args[0]).split('/raxball-voice/')[1];
      if (key) response.then(() => clips.set(key, loadCall(key)));
      return response;
    };
    window.takes = [];
    const start = AudioBufferSourceNode.prototype.start;
    AudioBufferSourceNode.prototype.start = function (...args) {
      for (const [key, clip] of clips) {
        if (matches(this.buffer, key, clip.buffer) || matches(this.buffer, key, clip.decoded) || this.buffer === clip.brief) {
          const { trampolineBeat, hudRegions } = game.raxStats;
          const visible = hudRegions?.some(r => r.id === 'trampoline-combo');
          window.takes.push([key, visible ? trampolineBeat.rebounds : null]);
        }
      }
      return start.apply(this, args);
    };
    return raxDebug().seat;
  });
  const match = app.rooms.get(STAGE).match;
  match.lastWash = null;
  match.now = () => Date.UTC(2026, 11, 13, 0, 1, 30);
  const rider = () => match.seats[seat].player;
  // Hold each count until the next takeoff. The local number must still
  // sound on time, exactly once. Deliver the official result normally.
  const called = [], emit = match.emit.bind(match);
  let delayed;
  match.emit = (type, fields) => {
    if (type !== 'trickcall') return emit(type, fields);
    called.push(fields);
    if (delayed) emit(type, delayed);
    delayed = fields.kind === 'count' ? fields : null;
    if (!delayed) return emit(type, fields);
  };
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
  const rebound = count => page.waitForFunction(n => document.querySelector('#game').raxStats?.trampolineBeat?.rebounds === n, count, { timeout: 16000 });
  await region('trick-end', false);
  Object.assign(rider(), { x: 0, z: 0, y: CFG.eyeHeight, vx: 0, vy: 0, vz: 0,
    onGround: true, sitting: false, skyEntry: false, life: rider().life + 1 });
  await page.waitForFunction(() => Math.hypot(raxDebug().player.x, raxDebug().player.z) < .1);
  await page.mouse.click(400, 240); // (a gesture, so the page's sound may start)
  await page.keyboard.down('Space');
  await rebound(1);
  await page.keyboard.up('Space');
  await rebound(4);
  await until(() => called.some(c => c.kind === 'count' && c.count === 4), 'the fourth count'); // (the page runs ahead of the room)
  const counted = called.filter(c => c.kind === 'count').map(c => c.count);
  assert.deepEqual(counted, [1, 2, 3, 4], 'the room counted each bounce once');
  await page.waitForFunction(() => window.takes.some(([key]) => key === 'math-square-2'), null, { timeout: 6000 });
  const takes = await page.evaluate(() => window.takes);
  assert.deepEqual(takes.filter(([key]) => key.startsWith('n-')), counted.map(n => ['n-' + n, n]));
  assert.deepEqual(takes.filter(([key]) => key.startsWith('math-')), [['math-fact-2', 2], ['math-sigma-2', 3], ['math-square-2', 4]]);
  assert.ok(rendered.includes('Two squared means two times two.'));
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
  await page.waitForFunction(() => window.takes.some(([key]) => key === 'record'), null, { timeout: 8000 });
  assert.deepEqual(await page.evaluate(n => window.takes.slice(n), takes.length), [['e-bounce-' + end.count, null], ['record', null]]);
  for (const key of ['n-1:200', 'n-2:200', 'n-3:200', 'e-bounce-' + end.count + ':200', 'record:200']) assert.ok(asked.includes(key), key + ' in ' + asked);
  assert.ok(rendered.includes('One!') && rendered.includes('NEW RECORD!!!'));
  await region('trick-end', false); // (the card goes away by itself)
  assert.deepEqual(errors, []);
  console.log('Each number and math lesson matched the HUD with the room one bounce behind. The ranked total and record followed.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
