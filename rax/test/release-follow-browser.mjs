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
  const address = html.match(/src="\.\/(client\.mjs\?v=[a-f0-9]+)"/)?.[1];
  assert.ok(address, 'the script URL carries its content hash');
  assert.match((await fetch(base + '/' + address)).headers.get('cache-control'), /immutable/);
  assert.equal((await fetch(base + '/' + address + '0')).headers.get('cache-control'), 'no-store');
  browser = await chromium.launch({
    ...(existsSync('/Applications/Google Chrome.app') ? { channel:'chrome' } : {}),
    args:['--autoplay-policy=no-user-gesture-required'],
  });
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
    window.dings = 0;
    // AudioParam.value can be the previous block's value at oscillator start.
    const frequencies = new WeakMap();
    const schedule = AudioParam.prototype.setValueAtTime;
    AudioParam.prototype.setValueAtTime = function (value, at) {
      frequencies.set(this, value);
      return schedule.call(this, value, at);
    };
    const startTone = OscillatorNode.prototype.start;
    OscillatorNode.prototype.start = function (...args) {
      if (frequencies.get(this.frequency) === 2222) window.dings++;
      return startTone.apply(this, args);
    };
    window.sung = [];
    window.lit = [];
    window.notes = [];
    const words = [];
    const post = Worker.prototype.postMessage;
    Worker.prototype.postMessage = function (data, ...rest) {
      if (data?.pcm && data.key === String(data.id)) {
        window.notes.push([data.midi, data.milliseconds]);
        this.addEventListener('message', e => words.push(e.data.samples), { once:true });
      }
      return post.call(this, data, ...rest);
    };
    // Other 24 kHz sounds (including title audio) can play at the same time.
    const clips = new WeakMap();
    const decode = OfflineAudioContext.prototype.decodeAudioData;
    OfflineAudioContext.prototype.decodeAudioData = async function (...args) {
      const audio = await decode.apply(this, args);
      clips.set(audio, audio.getChannelData(0).slice());
      return audio;
    };
    const start = AudioBufferSourceNode.prototype.start;
    AudioBufferSourceNode.prototype.start = function (...args) {
      if (clips.has(this.buffer) && this.buffer.sampleRate === 24000) {
        const samples = this.buffer.getChannelData(0);
        window.sung.push({ samples:samples.slice(), source:clips.get(this.buffer), words });
      }
      return start.apply(this, args);
    };
    window.SpeechSynthesisUtterance ??= class { constructor(text) { this.text = text; } };
    Object.defineProperty(window, 'speechSynthesis', { value: {
      speak(line) {
        sessionStorage.spoken = JSON.stringify([...JSON.parse(sessionStorage.spoken || '[]'), line.text]);
        line.onstart?.();
        line.onboundary?.({ name:'word', charIndex:line.text.indexOf('say') });
        window.finishLine = () => line.onend?.();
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
  const live = { ...initial.pageLive, modules: Object.fromEntries(
    Object.keys(initial.pageLive.modules).map(name => [name, 'f'.repeat(20)])) };
  for (const module of ['scheme-line','scheme-scroll','raxball-board','chat-label','release-notice'])
    assert.ok(live.modules[module+'.mjs']);
  // Prove that frames actually call the new code, beyond updating the meta tag.
  await page.route(/\/hud-strips\.mjs\?v=f{20}$/, async route => {
    const response = await route.fetch();
    const body = (await response.text()).replace('function clockSpans(date) {',
      'function clockSpans(date) { window.liveClock = true;');
    await route.fulfill({ response, body });
  });
  await page.route('**/health', route => route.fulfill({ json: { ...initial, pageBuild: scene, phase: 4,
    pageLive: scene === 'live' ? live : scene === 'a' ? initial.pageLive : null,
    commit: scene === 'live' ? null : { message: 'Rax 123abc: ' + (scene === 'a' ? 'old news' : 'the banks now rise'),
      changes: scene.startsWith('b') ? ['Rax: say “add a pad to splitscreen”', 'Rax: skaters lean on the rail'] : [] },
    lifecycle: { ...initial.lifecycle, build: scene, updateAt } } }));
  const requests = [];
  const starts = [0, .2, .4, .55];
  const mp3 = readFileSync(new URL('../voice/clips/back-in-a-moment-d0b656c6.mp3', import.meta.url)).toString('base64');
  await page.route('**/release-voice/*', route => {
    requests.push(scene);
    if (scene !== 'c') return route.fulfill({ status:503 });
    return route.fulfill({ json:{ text:'Now the banks rise.', mp3, starts } });
  });
  await page.route('**/release-window', route => route.fulfill({ json: { active, reset: 0, reloadAt } }));
  await page.route(/\/view\.mjs\?v=/, async route => {
    const response = await route.fetch();
    await route.fulfill({ response, body: (await response.text()).replace('canvas.raxStats = {', `{
      const caption = episodeHud?.release ? episodeHud : null;
      window.releaseShown = {wire:wire?.text,goal:goal?.text,caption};
      if (caption && window.lit.at(-1)?.said !== caption.said) window.lit.push(caption);
    } canvas.raxStats = {`) });
  });
  await page.goto(base + '/?console=ff1&debug', {waitUntil: 'domcontentloaded'});
  const joined = () => page.waitForFunction(() => window.rax?.state().connected && window.raxDebug?.().tick > 4 && !!window.releaseShown);
  await joined();
  await page.keyboard.press('Shift');
  const room = [...app.rooms.values()].find(room => room.clients.size);
  const socket = [...room.clients.keys()][0];
  socket.send(JSON.stringify({ type: 'restart', seconds: 5 }));
  await page.waitForTimeout(300);
  assert.notEqual(await page.evaluate(()=>releaseShown.goal),'room restarting');
  // Wait for a new server socket. A final frame from the old connection
  // can still report connected before Chrome receives the close event.
  const rejoined = once(app.server, 'upgrade', { signal: AbortSignal.timeout(15000) });
  socket.terminate();
  await rejoined;
  await page.waitForFunction(()=>window.rax?.state().connected && raxDebug().tick>4);
  await page.waitForFunction(()=>window.raxDebug().tick>8);
  assert.equal(loads, 1);
  // No reset, speech or navigation on a visual batch during active play.
  assert.equal(await page.evaluate(() => window.dings), 0);
  const before = await page.evaluate(() => raxDebug().tick);
  const connections = new Set([...app.rooms.values()].flatMap(r => [...r.clients.keys()]));
  scene = 'live';
  await page.waitForFunction(() => document.querySelector('meta[name="rax-build"]').content === 'live' && window.dings === 1);
  await page.waitForFunction(tick => window.liveClock && rax.state().connected && raxDebug().tick > tick, before);
  assert.equal(loads, 1);
  assert.ok([...app.rooms.values()].some(r => [...r.clients.keys()].some(ws => connections.has(ws))));
  assert.deepEqual(requests, []);
  scene = 'b';
  updateAt = Date.now() + 1600;
  await page.waitForFunction(() => rax.state().lifecycle.updateAt > 0);
  await page.waitForTimeout(2000);
  assert.match(await page.evaluate(()=>releaseShown.wire || ''),/Refresh waits for a break/);
  assert.deepEqual(await spoken(), []);
  assert.equal(loads, 1);
  active = false;
  reloadAt = Date.now() + 2200;
  await page.waitForFunction(() => document.querySelector('meta[name="rax-build"]').content === 'b');
  await joined();
  await page.waitForFunction(() => releaseShown.wire === 'New in Rax. say "add a pad to splitscreen".');
  await page.waitForFunction(() => window.raxDebug().audible);
  await page.waitForFunction(() => sessionStorage.spoken);
  const expected = ['Now you can say "add a pad to splitscreen" and skaters lean on the rail.'];
  assert.deepEqual(await spoken(), expected);
  await page.waitForFunction(() => releaseShown.caption?.said === 3);
  assert.equal(await page.evaluate(() => releaseShown.caption.text), expected[0]);
  await page.evaluate(() => window.finishLine());
  await page.waitForFunction(() => !releaseShown.caption);
  assert.deepEqual(requests, ['b']);
  assert.equal(await page.evaluate(() => window.dings), 1);
  assert.equal(loads, 2);
  await page.reload();
  await joined();
  await page.evaluate(() => window.AC.startAudio());
  await page.waitForFunction(() => window.raxDebug().audible);
  assert.doesNotMatch(await page.evaluate(()=>releaseShown.wire || ''), /New in Rax/);
  assert.deepEqual(await spoken(), expected);
  assert.deepEqual(requests, ['b']);
  await page.waitForFunction(() => window.dings === 1);
  assert.equal(await page.evaluate(() => rax.state().lifecycle.updateAt), updateAt);
  // A different build with the same release record must not speak again.
  scene = 'b2';
  await page.waitForFunction(() => document.querySelector('meta[name="rax-build"]').content === 'b2');
  await joined();
  await page.waitForFunction(() => rax.state().lifecycle.updateAt > 0);
  assert.deepEqual(requests, ['b']);
  assert.deepEqual(await spoken(), expected);
  assert.doesNotMatch(await page.evaluate(()=>releaseShown.wire || ''), /New in Rax/);
  assert.equal(loads, 4);
  // The restarted process has a new document. Reload directly from the outage.
  await page.evaluate(() => localStorage.setItem('ac-volume', '0'));
  scene='c';
  reloadAt=Date.now()+60000;
  // A prior document's socket can still be closing. Restart the whole room.
  for (const room of app.rooms.values()) for (const client of room.clients.keys()) client.terminate();
  await page.waitForFunction(()=>document.querySelector('meta[name="rax-build"]').content==='c');
  await joined();
  await page.waitForFunction(() => releaseShown.wire === 'New in Rax. the banks now rise.');
  await page.waitForFunction(() => window.raxDebug().audible);
  // FF1 comes back without any key, tap or pad event. Unmute only after
  // the notice is gone, when the old player had already dropped the line.
  await page.waitForFunction(() => !releaseShown.wire?.startsWith('New in Rax.'));
  await page.waitForTimeout(300);
  assert.deepEqual(await page.evaluate(() => window.sung), []);
  assert.deepEqual(await page.evaluate(() => window.lit), []);
  assert.equal(await page.evaluate(() => window.dings), 0);
  await page.evaluate(() => window.postMessage({ type:'ac:volume', value:1 }, location.origin));
  await page.waitForFunction(() => window.sung.length);
  await page.waitForFunction(() => window.lit.length && !releaseShown.caption);
  assert.deepEqual(await page.evaluate(() => window.lit), starts.map((_, said) =>
    ({ release:true, text:'Now the banks rise.', speaker:'@jeffrey', said })));
  assert.deepEqual(await page.evaluate(async starts => {
    const { vowelSpan } = await import('/release-voice.mjs');
    const rms = a => Math.sqrt(a.reduce((sum, v) => sum + v*v, 0) / a.length);
    return window.sung.map(({samples, source, words}) => {
      if (source.length !== samples.length || rms(samples) > .080001) return false;
      const matches = (a, b) => {
        const gain = rms(a) / rms(b);
        return gain > 0 && a.every((v, i) => Math.abs(v - gain * b[i]) < 1e-6);
      };
      return starts.every((time, i) => {
        const start = Math.round(time * 24000);
        const end = Math.round((starts[i+1] ?? source.length / 24000) * 24000);
        const [a, b] = vowelSpan(source.subarray(start, end));
        const note = words[i];
        const offset = Math.floor((note.length - (b - a)) / 2);
        // Preserve timing and consonants. Between the two 10 ms joins the
        // singer plays alone, even if a dry mix would use just one buffer.
        return matches(samples.subarray(start, start+a), source.subarray(start, start+a))
          && matches(samples.subarray(start+b, end), source.subarray(start+b, end))
          && matches(samples.subarray(start+a+240, start+b-240), note.subarray(offset+240, offset+b-a-240));
      });
    });
  }, starts), [true]);
  assert.deepEqual(await page.evaluate(() => window.notes.map(([pitch]) => pitch)), [55,59,62,55]);
  assert.equal(await page.evaluate(() => window.notes[0][1]), 250);
  assert.equal(await page.evaluate(() => window.dings), 1);
  assert.deepEqual(requests, ['b','c']);
  assert.equal(loads,5,'one additional navigation for the combined release');
  assert.deepEqual(await spoken(), expected);
  assert.deepEqual(errors, []);
  console.log('FF1 reconnect, in-place visuals, update dings, spoken changes, mute and reload passed');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
