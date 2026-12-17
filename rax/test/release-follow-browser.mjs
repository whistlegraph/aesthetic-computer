// node rax/test/release-follow-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync, readFileSync } from 'node:fs';
import { chromium } from 'playwright';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-release-'));
const app = createRaxServer({ stateDir: dir, guests: false, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  const initial = await (await fetch(base + '/health')).json();
  assert.equal((await fetch(base + '/release-voice/uninstalled?text=ignore')).status, 404);
  const html = await (await fetch(base)).text();
  assert.ok(html.includes(`name="rax-build" content="${initial.pageBuild}"`), 'real document and health agree');
  browser = await chromium.launch(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {});
  const page = await browser.newPage({ viewport: { width: 480, height: 320 } });
  page.setDefaultTimeout(30000);
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.addInitScript(() => {
    // Leave the CPU free for the voice worker on machines without a GPU.
    Object.defineProperty(navigator, 'gpu', { value: undefined });
    const get = HTMLCanvasElement.prototype.getContext;
    HTMLCanvasElement.prototype.getContext = function (name, ...args) {
      return name === 'webgl2' ? null : get.call(this, name, ...args);
    };
    window.sung = [];
    window.notes = [];
    const words = [];
    const post = Worker.prototype.postMessage;
    Worker.prototype.postMessage = function (data, ...rest) {
      if (data?.pcm && data.key === String(data.id)) {
        window.notes.push([data.midi, data.milliseconds]);
        this.addEventListener('message', e => words.push(e.data.samples || data.pcm), { once:true });
      }
      return post.call(this, data, ...rest);
    };
    // Other 24 kHz sounds (including title audio) can play at the same time.
    const clips = new WeakSet();
    const decode = OfflineAudioContext.prototype.decodeAudioData;
    OfflineAudioContext.prototype.decodeAudioData = async function (...args) {
      const audio = await decode.apply(this, args);
      clips.add(audio);
      return audio;
    };
    const create = OfflineAudioContext.prototype.createBuffer;
    OfflineAudioContext.prototype.createBuffer = function (...args) {
      const audio = create.apply(this, args);
      clips.add(audio);
      return audio;
    };
    const start = AudioBufferSourceNode.prototype.start;
    AudioBufferSourceNode.prototype.start = function (...args) {
      if (clips.has(this.buffer) && this.buffer.sampleRate === 24000) {
        const samples = this.buffer.getChannelData(0);
        // Compare playback against the singer alone. A simultaneous dry take
        // changes the samples even if both voices share one audio source.
        window.sung.push({ samples:samples.slice(), words });
      }
      return start.apply(this, args);
    };
    window.SpeechSynthesisUtterance ??= class { constructor(text) { this.text = text; } };
    Object.defineProperty(window, 'speechSynthesis', { value: {
      speak(line) {
        sessionStorage.spoken = JSON.stringify([...JSON.parse(sessionStorage.spoken || '[]'), line.text]);
      },
    } });
  });
  const spoken = () => page.evaluate(() => JSON.parse(sessionStorage.spoken || '[]'));
  let scene = 'a', active = true, loads = 0, updateAt = 0, reloadAt = 0;
  page.on('request', request => { if (request.isNavigationRequest() && request.frame() === page.mainFrame()) loads++; });
  // Leave top-level navigation on the real local origin so Chromium grants its socket access.
  await page.route(/\/client\.mjs\?v=/, async route => {
    const response = await route.fetch();
    const body = (await response.text()).replace('const loadedPage =', `document.querySelector('meta[name="rax-build"]').content = ${JSON.stringify(scene)}; const loadedPage =`);
    await route.fulfill({ response, body });
  });
  await page.route('**/health', route => route.fulfill({ json: { ...initial, pageBuild: scene, phase: 4,
    commit: { message: 'Rax 123abc: ' + (scene === 'a' ? 'old news' : 'the banks now rise'),
      changes: scene === 'b' ? ['Rax: say “add a pad to splitscreen”', 'Rax: skaters lean on the rail'] : [] },
    lifecycle: { ...initial.lifecycle, build: scene, updateAt } } }));
  const requests = [];
  const mp3 = readFileSync(new URL('../voice/clips/back-in-a-moment-d0b656c6.mp3', import.meta.url)).toString('base64');
  await page.route('**/release-voice/*', route => {
    requests.push(scene);
    if (scene !== 'c') return route.fulfill({ status:503 });
    return route.fulfill({ json:{ text:'Now the banks rise.', mp3, starts:[0,.12,.5,.75] } });
  });
  await page.route('**/release-window', route => route.fulfill({ json: { active, reset: 0, reloadAt } }));
  await page.route(/\/view\.mjs\?v=/, async route => {
    const response = await route.fetch();
    await route.fulfill({ response, body: (await response.text()).replace('canvas.raxStats = {', 'window.releaseShown = {wire:wire?.text,goal:goal?.text}; canvas.raxStats = {') });
  });
  await page.goto(base + '/?console=ff1&debug', {waitUntil: 'domcontentloaded'});
  const joined = () => page.waitForFunction(() => window.raxDebug?.().tick > 4 && !!window.releaseShown);
  await joined();
  await page.keyboard.press('Shift');
  const room = [...app.rooms.values()].find(room => room.clients.size);
  const socket = [...room.clients.keys()][0];
  socket.send(JSON.stringify({ type: 'restart', seconds: 5 }));
  await page.waitForTimeout(300);
  assert.notEqual(await page.evaluate(()=>releaseShown.goal),'room restarting');
  socket.terminate();
  await page.waitForFunction(()=>window.rax?.state().connected && raxDebug().tick>4);
  await page.waitForFunction(()=>window.raxDebug().tick>8);
  assert.equal(loads, 1);
  scene = 'b';
  updateAt = Date.now() + 1600;
  await page.waitForFunction(() => rax.state().lifecycle.updateAt > 0);
  await page.waitForTimeout(2000);
  assert.doesNotMatch(await page.evaluate(()=>releaseShown.wire || ''),/update|online/);
  assert.deepEqual(await spoken(), []);
  assert.equal(loads, 1);
  active = false;
  reloadAt = Date.now() + 2200;
  await page.waitForFunction(() => document.querySelector('meta[name="rax-build"]').content === 'b');
  await joined();
  await page.waitForFunction(() => releaseShown.wire === 'New in Rax. say "add a pad to splitscreen".');
  await page.keyboard.press('Shift');
  await page.waitForFunction(() => window.raxDebug().audible);
  await page.waitForFunction(() => sessionStorage.spoken);
  const expected = ['Now you can say "add a pad to splitscreen" and skaters lean on the rail.'];
  assert.deepEqual(await spoken(), expected);
  assert.deepEqual(requests, ['b']);
  assert.equal(loads, 2);
  await page.reload();
  await joined();
  await page.evaluate(() => window.AC.startAudio());
  await page.waitForFunction(() => window.raxDebug().audible);
  assert.doesNotMatch(await page.evaluate(()=>releaseShown.wire || ''), /New in Rax/);
  assert.deepEqual(await spoken(), expected);
  assert.deepEqual(requests, ['b']);
  assert.equal(await page.evaluate(() => rax.state().lifecycle.updateAt), updateAt);
  // The restarted process has a new document. Reload directly from the outage.
  await page.evaluate(() => localStorage.setItem('ac-volume', '0'));
  scene='c';
  reloadAt=Date.now()+60000;
  const latest=[...app.rooms.values()].find(r=>r.clients.size);
  [...latest.clients.keys()][0].terminate();
  await page.waitForFunction(()=>document.querySelector('meta[name="rax-build"]').content==='c');
  await joined();
  await page.waitForFunction(() => releaseShown.wire === 'New in Rax. the banks now rise.');
  await page.keyboard.press('Shift');
  await page.waitForFunction(() => window.raxDebug().audible);
  await page.waitForTimeout(1400);
  assert.deepEqual(await page.evaluate(() => window.sung), []);
  await page.evaluate(() => window.postMessage({ type:'ac:volume', value:1 }, location.origin));
  await page.waitForFunction(() => window.sung.length);
  await page.waitForTimeout(1300);
  assert.deepEqual(await page.evaluate(async () => {
    const { joinSung } = await import('/drone-sfx.mjs');
    return window.sung.map(({samples, words}) => {
      const solo = joinSung(words, 24000);
      if (solo?.length !== samples.length) return false;
      const peak = samples.reduce((max, v) => Math.max(max, Math.abs(v)), 0);
      const rms = Math.sqrt(samples.reduce((sum, v) => sum + v*v, 0) / samples.length);
      return peak > .05 && rms <= .080001 && samples.every((v, i) => Math.abs(v - solo[i] * peak / .6) < 1e-6);
    });
  }), [true]);
  assert.deepEqual(await page.evaluate(() => window.notes.map(([pitch]) => pitch)), [55,59,62,55]);
  assert.equal(await page.evaluate(() => window.notes[0][1]), 250);
  assert.deepEqual(requests, ['b','c']);
  assert.equal(loads,4,'one additional navigation for the combined release');
  assert.deepEqual(await spoken(), expected);
  assert.deepEqual(errors, []);
  console.log('FF1 reconnect, release deadline, spoken changes, mute and ordinary reload passed');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
