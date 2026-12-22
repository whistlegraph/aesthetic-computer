// Real Rax account grants, audio graph and HUD. No device or speech service.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-mic-browser-'));
const app = createRaxServer({ guests: true, oneRoom: true, stateDir: dir, listHandles: async () => [],
  verifyIdentity: async token => ({ handle: token, sub: 'unit:' + token }) });
const shots = process.argv[2];
let browser;
const micPoint = () => {
  const game = document.querySelector('#game'), { hudRegions, grid } = game.raxStats;
  const r = hudRegions?.find(r => r.id === 'profile-mic'), box = game.getBoundingClientRect();
  return r && [box.x + (r.x + r.w / 2) * box.width / grid.width, box.y + (r.y + r.h / 2) * box.height / grid.height];
};
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  for (const scenario of ['desktop', 'phone', 'guest', 'tester', 'revoke', 'disconnect', 'denied', 'pending', 'busy']) {
    browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') && { channel:'chrome' }),
      args: ['--autoplay-policy=no-user-gesture-required'] });
    const phone = scenario === 'phone', handle = ['guest', 'tester'].includes(scenario) ? scenario : 'jeffrey';
    const page = await browser.newPage({ isMobile: phone, ...(phone && phoneInput), deviceScaleFactor: 2,
      viewport: phone ? { width: 390, height: 844 } : { width: 640, height: 400 } });
    page.setDefaultTimeout(10000);
    const errors = [], sent = [];
    page.on('pageerror', error => errors.push(error.message));
    page.on('websocket', socket => socket.on('framesent', ({ payload }) => {
      if (typeof payload === 'string' && payload.startsWith('{') && JSON.parse(payload).type === 'say') sent.push(payload);
    }));
    await page.addInitScript(({ phone, scenario }) => {
      localStorage.setItem('ac:fps-hud', '1');
      localStorage.setItem('rax:voice', 'on');
      localStorage.setItem('rax:voice-cloud', '1');
      Object.defineProperty(navigator, 'platform', { value: phone ? 'iPhone' : 'MacIntel' });
      window.recordings = [];
      window.calls = 0;
      Object.defineProperty(navigator.mediaDevices, 'getUserMedia', { value: async () => {
        window.calls++;
        if (scenario === 'denied' && window.calls === 1) throw new DOMException('Denied', 'NotAllowedError');
        if (scenario === 'pending') await new Promise(resolve => { window.grant = resolve; });
        const context = new AudioContext(), tone = context.createOscillator(), out = context.createMediaStreamDestination();
        tone.connect(out); tone.start();
        window.recordings.push(out.stream.getAudioTracks()[0]);
        return out.stream;
      } });
      class LocalSpeech {
        static available = async () => 'available';
        processLocally = false;
        start(track) { this.track = track; window.rec = this; this.onstart(); }
        abort() { window.rec = null; this.onend(); }
        hear(text) { this.onresult({ results: [Object.assign([{ transcript: text }], { isFinal: true })] }); }
      }
      window.SpeechRecognition = phone ? undefined : LocalSpeech;
      window.webkitSpeechRecognition = phone ? LocalSpeech : undefined;
      const Socket = window.WebSocket;
      window.WebSocket = class extends Socket {
        constructor(url, ...args) { super(url, ...args); if (new URL(url).pathname.endsWith('/play')) window.worldSocket = this; }
      };
    }, { phone, scenario });
    await page.route('**/health', route => route.fulfill({ json:{} }));
    await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
    await page.waitForFunction(() => window.rax?.state().connected && window.worldSocket?.readyState === 1);
    if (handle !== 'guest') {
      await page.evaluate(accessToken => worldSocket.send(JSON.stringify({ type:'account', accessToken })), handle);
      await page.waitForFunction(token => rax.state().you.handle === token, handle);
    }
    const off = async () => page.waitForFunction(() => recordings.every(track => track.readyState === 'ended')
      && !window.rec && !raxMicrophoneGrant() && !rax.state().voice);
    if (handle === 'jeffrey') await page.waitForFunction(micPoint);
    else {
      await page.keyboard.press('m');
      await page.evaluate(() => rax.say('/voice cloud'));
      assert.equal(await page.evaluate(micPoint), undefined);
    }
    if (!phone) {
      await page.keyboard.press('Alt+m');
      if (scenario === 'desktop') {
        await page.evaluate(() => document.body.appendChild(document.createElement('input')).focus());
        await page.keyboard.press('m');
        assert.equal(await page.evaluate(() => document.activeElement.value), 'm');
        await page.evaluate(() => document.activeElement.remove());
      }
      await page.evaluate(() => dispatchEvent(new KeyboardEvent('keydown', { code:'KeyM', key:'m' })));
      if (await page.evaluate(() => rax.state().you.seated)) {
        await page.keyboard.press('t'); await page.keyboard.press('m'); await page.keyboard.press('Backspace'); await page.keyboard.press('Enter');
      }
    }
    assert.equal(await page.evaluate(() => window.calls), 0, scenario);
    await off();
    if (handle === 'jeffrey') {
      const shot = async state => {
        if (shots && (phone || scenario === 'desktop' || state === 'error' || state === 'waiting')) await page.screenshot({ path:join(shots, scenario + '-' + state + '.png') });
      };
      await shot('off');
      const toggle = async () => {
        if (phone) await page.touchscreen.tap(...await page.evaluate(micPoint));
        else await page.keyboard.press('m');
      };
      if (scenario === 'busy') {
        await page.evaluate(() => new Promise(resolve => {
          navigator.locks.request('rax-mic', () => new Promise(release => { window.release = release; resolve(); }));
        }));
        await toggle(); await off();
        await page.evaluate(() => release());
        await page.evaluate(() => navigator.locks.request('rax-mic', () => {}));
        assert.equal(await page.evaluate(() => window.calls), 0, 'never queue behind another tab');
      }
      if (scenario === 'desktop') {
        await page.keyboard.down('m'); await page.keyboard.down('m'); await page.keyboard.up('m');
      } else await toggle();
      await page.waitForFunction(() => window.calls === 1);
      if (scenario === 'denied') {
        await off();
        assert.equal(await page.evaluate(() => recordings.length), 0);
        await shot('error');
        await toggle();
        await page.waitForFunction(() => window.calls === 2 && window.rec);
        await toggle(); await off();
      } else if (scenario === 'pending') {
        await shot('waiting');
        await toggle(); await off();
        await page.evaluate(() => grant());
        await page.waitForFunction(() => recordings.length === 1);
        await off();
      } else {
        await page.waitForFunction(() => window.rec?.processLocally && rec.track === recordings[0]);
        assert.equal(await page.evaluate(() => !!rax.state().voice), false);
        await page.evaluate(() => { window.old = rec; rec.hear('Aesel add rain'); });
        await page.waitForFunction(() => document.querySelector('#game + [aria-live]')?.textContent.endsWith('Aesel add rain'));
        await shot('on');
        if (phone || scenario === 'desktop') {
          await toggle(); await off();
          await page.evaluate(() => old.hear('late caption'));
          await page.waitForFunction(() => !document.querySelector('#game + [aria-live]')?.textContent);
          assert.equal(await page.evaluate(() => window.calls), 1);
          await toggle();
          await page.waitForFunction(() => window.rec?.track === recordings[1] && !!window.rec);
        }
        if (scenario === 'revoke') {
          const member = [...app.rooms.values()].flatMap(r => [...r.sessions.values()]).find(m => m.micGrant);
          member.micAccount = null;
          member.room.broadcast();
        } else if (scenario === 'disconnect') {
          await page.evaluate(() => worldSocket.close(4003, 'test disconnect'));
        } else if (phone) {
          await page.evaluate(() => { dispatchEvent(new PageTransitionEvent('pagehide')); dispatchEvent(new PageTransitionEvent('pageshow')); });
        } else {
          await page.evaluate(() => dispatchEvent(new StorageEvent('storage', {key:'session-aesthetic', oldValue:'test', newValue:null})));
        }
        await off();
        if (scenario === 'revoke') {
          assert.equal(await page.evaluate(() => rax.state().you.handle), 'jeffrey');
          await page.evaluate(() => rax.say('/voice on'));
          await page.keyboard.press('m');
          assert.equal(await page.evaluate(() => window.calls), 1);
        }
      }
    }
    assert.deepEqual(sent, [], 'private words must never enter chat or the ask queue');
    assert.deepEqual(errors, []);
    console.log(scenario, 'ok');
    await browser.close();
  }
} finally { await browser?.close(); await app.close(); await rm(dir, { recursive:true, force:true }); }
