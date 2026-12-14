// 🎙️ Hands-free Aesel on a real Rax page (voice-ask.mjs): `/voice`, then words heard with no key held
// become a ticket on the server's queue. The Mac app's captions and a browser recogniser are both faked.
// node rax/test/voice-ask-browser.mjs [screenshot folder]
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const shots = process.argv[2];
const dir = await mkdtemp(join(tmpdir(), 'rax-voice-browser-'));
const app = createRaxServer({ guests: true, oneRoom: true, stateDir: dir, listHandles: async () => [], verifyIdentity: async token => ({ handle: token, sub: 'unit:' + token }) });
let browser;
try {
  await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  const queue = async () => (await (await fetch(base + '/aesel/queue?status=all', { headers: { Authorization: 'Bearer jeffrey' } })).json()).tickets;
  for (const mode of ['mac app', 'browser']) {
    browser = await chromium.launch({ channel: 'chrome', args: ['--autoplay-policy=no-user-gesture-required'] }); // (one each: a second page in one Chrome has crashed on poorslice)
    const page = await browser.newPage({ viewport: { width: 640, height: 400 } });
    const errors = [];
    page.on('pageerror', e => errors.push(e.message));
    await page.addInitScript((mode) => {
      Object.defineProperty(navigator, 'platform', { value: 'MacIntel' });
      window.talk = [];
      Object.defineProperty(navigator.mediaDevices, 'getUserMedia', { value: async () => new AudioContext().createMediaStreamDestination().stream });
      if (mode === 'mac app') window.webkit = { messageHandlers: { acCaptions: { postMessage: m => window.talk.push(m.on) } } };
      else window.SpeechRecognition = class {
        static available = async () => 'available';
        processLocally = false;
        start() { window.recogniser = this; setTimeout(() => this.onstart?.(), 0); }
        abort() { window.recogniser = null; }
        hear(text) { this.onresult?.({ results: [Object.assign([{ transcript: text }], { isFinal: false })] }); }
      };
      const Socket = window.WebSocket;
      window.WebSocket = class extends Socket { constructor(url, ...args) { super(url, ...args); if (new URL(url).pathname.endsWith('/play')) window.worldSocket = this; } };
    }, mode);
    await page.route('**/health', route => route.fulfill({ json: {} }));
    await page.goto(base + '/?debug');
    await page.waitForFunction(() => window.rax?.state().connected && window.worldSocket?.readyState === 1);
    await page.evaluate(() => window.worldSocket.send(JSON.stringify({ type: 'account', accessToken: 'jeffrey' })));
    await page.waitForFunction(() => window.rax.state().you.handle?.replace(/^@/, '') === 'jeffrey');
    assert.equal(await page.evaluate(() => window.talk.length + (window.recogniser ? 1 : 0)), 0, 'nothing listens before /voice');
    const before = (await queue()).length;
    await page.evaluate(() => window.rax.say('/voice'));
    const task = mode === 'mac app' ? 'make the sky pink' : 'add rain over the plaza';
    if (mode === 'mac app') {
      await page.waitForFunction(() => window.talk.at(-1) === true);
      await page.evaluate(t => window.dispatchEvent(new CustomEvent('ac:caption', { detail: { text: 'okay aesel ' + t, final: false } })), task);
    } else {
      await page.waitForFunction(() => window.recogniser?.processLocally === true);
      await page.evaluate(t => window.recogniser.hear('okay easel ' + t), task);
    }
    if (shots) await page.screenshot({ path: join(shots, `voice-${mode.replace(' ', '-')}.png`) });
    let tickets = await queue();
    for (let i = 0; i < 100 && tickets.length === before; i++) { await page.waitForTimeout(50); tickets = await queue(); }
    const ticket = tickets.at(-1);
    assert.equal(ticket?.task, task, `${mode}: no ticket (page errors: ${errors.join(' | ') || 'none'}; said: ${JSON.stringify(await page.evaluate(() => window.rax.state().said))})`);
    assert.equal(ticket.source, 'voice');
    await page.waitForFunction(() => window.rax.state().said.some(s => /saved for Aesel/.test(s.text)));
    await page.evaluate(() => window.rax.say('/voice off'));
    if (mode === 'mac app') await page.waitForFunction(() => window.talk.at(-1) === false);
    else await page.waitForFunction(() => !window.recogniser);
    assert.deepEqual(errors, []);
    console.log(`${mode}: /voice listened with no key held; "${task}" became ticket ${ticket.id.slice(0, 6)} (voice); /voice off stopped it.`);
    await browser.close();
  }
} finally { await browser?.close(); await app.close(); await rm(dir, { recursive: true, force: true }); }
