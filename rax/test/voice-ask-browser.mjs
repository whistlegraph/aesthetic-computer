// Exercise the hands-free request and audio upload with a synthetic
// browser microphone, local recognition and a stand-in for Spaces.
// node rax/test/voice-ask-browser.mjs [screenshot folder]
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { fakeSpaces } from './fake-spaces.mjs';

const shots = process.argv[2];
const dir = await mkdtemp(join(tmpdir(), 'rax-voice-browser-'));
const spaces = await fakeSpaces();
const app = createRaxServer({ askAudio: spaces, guests: true, oneRoom: true, stateDir: dir, listHandles: async () => [], verifyIdentity: async token => ({ handle: token, sub: 'unit:' + token }) });
let browser;
try {
  await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  const queue = async () => (await (await fetch(base + '/aesel/queue?status=all', { headers: { Authorization: 'Bearer jeffrey' } })).json()).asks;
  for (const mode of ['local', 'cloud']) {
    browser = await chromium.launch({ channel: 'chrome', args: ['--autoplay-policy=no-user-gesture-required'] }); // (one each: a second page in one Chrome has crashed on poorslice)
    const page = await browser.newPage({ viewport: { width: 640, height: 400 }, deviceScaleFactor: 2 });
    const errors = [];
    page.on('pageerror', e => errors.push(e.message));
    await page.addInitScript(() => {
      window.inputs = [];
      // (A microphone hearing a tone as loud as window.loud(gain) says.)
      const gains = [];
      window.loud = g => { for (const gain of gains) gain.gain.value = g; };
      Object.defineProperty(navigator.mediaDevices, 'getUserMedia', { value: async () => {
        const context = new AudioContext(), tone = context.createOscillator(), gain = context.createGain(), out = context.createMediaStreamDestination();
        gain.gain.value = 0; gains.push(gain);
        tone.frequency.value = 220; tone.connect(gain).connect(out); tone.start();
        window.inputs.push(out.stream.getAudioTracks()[0]);
        return out.stream;
      } });
      window.SpeechRecognition = class {
        static available = async () => 'available';
        processLocally = false;
        start(track) { this.track = track; window.recogniser = this; setTimeout(() => this.onstart?.(), 0); }
        abort() { window.recogniser = null; }
        hear(text) { this.onresult?.({ results: [Object.assign([{ transcript: text }], { isFinal: false })] }); }
      };
      const Socket = window.WebSocket;
      window.WebSocket = class extends Socket { constructor(url, ...args) { super(url, ...args); if (new URL(url).pathname.endsWith('/play')) window.worldSocket = this; } };
    });
    await page.route('**/health', route => route.fulfill({ json: {} }));
    await page.goto(base + '/?debug');
    await page.waitForFunction(() => window.rax?.state().connected && window.worldSocket?.readyState === 1);
    await page.evaluate(() => window.worldSocket.send(JSON.stringify({ type: 'account', accessToken: 'jeffrey' })));
    await page.waitForFunction(() => window.rax.state().you.handle?.replace(/^@/, '') === 'jeffrey');
    assert.equal(await page.evaluate(() => window.inputs.length + (window.recogniser ? 1 : 0)), 0, 'nothing listens before /voice');
    const before = (await queue()).length;
    await page.evaluate(mode => window.rax.say('/voice ' + mode), mode);
    assert.equal(await page.evaluate(() => window.inputs.length), 0, 'chat cannot open a microphone');
    await page.keyboard.press('m');
    await page.waitForFunction(() => window.recogniser?.track === window.inputs[0] && !!window.recogniser);
    assert.equal(await page.evaluate(() => window.recogniser.processLocally), mode === 'local');
    // 🎚️ The hot mic on the HUD: the level moves with the voice, and the words heard show before "aesel".
    await page.waitForFunction(() => window.rax.state().voice?.level === 0);
    await page.evaluate(() => window.loud(0.5));
    await page.waitForFunction(() => window.rax.state().voice?.level >= 4, null, { timeout: 5000 });
    const hearing = 'so what about the weather';
    await page.evaluate(t => window.recogniser.hear(t), hearing);
    assert.equal(await page.evaluate(() => window.rax.state().voice.words), hearing);
    await page.waitForFunction(t => document.querySelector('#game + [aria-live]')?.textContent.endsWith(t), hearing,
      { timeout: 3000 });
    assert.equal(await page.evaluate(t => window.rax.state().said.some(s => s.text.includes(t)), hearing), false,
      'interim speech shares the subtitle renderer without entering chat');
    await page.waitForTimeout(200);
    if (shots) await page.screenshot({ path: join(shots, `voice-hot-${mode.replace(' ', '-')}.png`), clip: { x: 0, y: 300, width: 320, height: 100 } });
    const hot = await page.evaluate(() => window.rax.state().voice.level);
    await page.evaluate(() => window.loud(0));
    await page.waitForFunction(() => window.rax.state().voice.level <= 1, null, { timeout: 5000 });
    console.log(`${mode}: the meter read ${hot} of 8 at a loud tone and fell back in quiet; "${hearing}" showed while heard.`);
    const task = mode === 'local' ? 'make the sky pink' : 'add rain over the plaza';
    await page.evaluate(t => window.recogniser.hear('okay easel ' + t), task);
    if (shots) await page.screenshot({ path: join(shots, `voice-${mode.replace(' ', '-')}.png`) });
    let asks = await queue();
    for (let i = 0; i < 100 && (asks.length === before || !asks.at(-1).audio); i++) { await page.waitForTimeout(50); asks = await queue(); }
    const ask = asks.at(-1);
    assert.equal(ask?.task, task, `${mode}: no ask (page errors: ${errors.join(' | ') || 'none'}; said: ${JSON.stringify(await page.evaluate(() => window.rax.state().said))})`);
    assert.equal(ask.source, 'voice');
    assert.match(ask.audio?.key || '', /^unit_jeffrey\/rax\/asks\/[a-f0-9]{16}\.wav$/, `${mode}: no recording`);
    const heard = Buffer.from(await (await fetch(ask.audio.url)).arrayBuffer());
    assert.equal(heard.toString('ascii', 0, 4), 'RIFF');
    assert.equal(heard.length, ask.audio.bytes);
    assert(ask.audio.seconds >= 1, `${mode}: ${ask.audio.seconds} s recorded`);
    await page.waitForFunction(() => window.rax.state().said.some(s => /^Ask [a-f0-9]{6} saved for Aesel$/.test(s.text)));
    await page.evaluate(() => window.rax.say('/voice off'));
    await page.waitForFunction(() => !window.recogniser && window.inputs[0].readyState === 'ended');
    assert.equal(await page.evaluate(() => window.inputs.length), 1);
    assert.deepEqual(errors, []);
    console.log(`${mode}: M started the selected voice mode; "${task}" became ask ${ask.id.slice(0, 6)} (voice) with ${ask.audio.seconds} s of audio kept and read back signed; /voice off stopped it.`);
    await browser.close();
  }
} finally { await browser?.close(); await app.close(); await spaces.close(); await rm(dir, { recursive: true, force: true }); }
