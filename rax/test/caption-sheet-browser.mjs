// Exercise Rax inside the AC prompt without a native caption bridge.
// To exercise real recognition, pass a WAV containing "test of the microphone".
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const sample = process.argv[2];
const dir = await mkdtemp(join(tmpdir(), 'rax-caption-sheet-'));
const app = createRaxServer({ prefix:'/rax', guests: true, oneRoom: true, stateDir: dir, listHandles: async () => [],
  verifyIdentity: async handle => ({ handle, sub: 'test:' + handle }) });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  const args = ['--autoplay-policy=no-user-gesture-required', '--use-fake-device-for-media-stream', '--use-fake-ui-for-media-stream'];
  if (sample) args.push('--use-file-for-fake-audio-capture=' + resolve(sample));
  browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') && { channel:'chrome' }), args });
  const page = await browser.newPage({ viewport: { width: 480, height: 390 } });
  page.setDefaultTimeout(13000);
  await page.route(base + '/prompt', route => route.fulfill({ contentType:'text/html', body:`
    <script>
      window.acTOKEN = 'jeffrey';
      window.sheet = open => frames[0].postMessage({
        type:'rax:sheet', open, phase:open ? 'opened' : 'closed', blueprint:!open,
        grid:{pixel:1,left:0,top:0,width:480,height:390}
      }, location.origin);
      onmessage = ({data}) => { if (data.type === 'rax:sheet:hello') sheet(true); };
    </script>
    <iframe width="480" height="390" src="/rax/?debug&embed=prompt"></iframe>` }));
  await page.addInitScript(real => {
    window.calls = 0;
    const capture = navigator.mediaDevices.getUserMedia.bind(navigator.mediaDevices);
    navigator.mediaDevices.getUserMedia = async constraints => {
      window.calls++;
      const stream = await capture(constraints);
      window.track = stream.getAudioTracks()[0];
      return stream;
    };
    window.webkitSpeechRecognition = undefined;
    window.SpeechRecognition = real ? undefined : class {
      static available = async () => 'available';
      processLocally = false;
      start() { window.local = this; this.onstart(); }
      abort() { this.onend(); }
      say(text) { this.onresult({ results: [Object.assign([{ transcript: text }], { isFinal: true })] }); }
    };
  }, !!sample);
  const said = [], errors = [];
  page.on('pageerror', error => errors.push(error.message));
  page.on('websocket', socket => socket.on('framesent', ({ payload }) => {
    if (typeof payload === 'string' && payload.startsWith('{') && JSON.parse(payload).type === 'say') said.push(payload);
  }));
  await page.goto(base + '/prompt');
  const game = page.frames().find(f => f.url().includes('embed=prompt'));
  const ready = () => game.waitForSelector('#game[aria-keyshortcuts="M"]');
  await ready();
  assert.equal(await game.evaluate(() => window.calls), 0);
  await game.evaluate(() => document.querySelector('#game').focus());
  await page.keyboard.press('m');
  await game.waitForFunction(() => !!window.raxMicrophoneGrant?.() && !!window.track);
  if (!sample) {
    await game.waitForFunction(() => window.local?.processLocally);
    await game.evaluate(() => local.say('Aesel add rain'));
  }
  await game.waitForFunction(text => document.querySelector('#game + [aria-live]')?.textContent.includes(text),
    sample ? 'test of the microphone' : 'Aesel add rain', {timeout: sample ? 125000 : 3000});
  assert.equal(await game.evaluate(() => !!window.rax.state().voice), false);
  await page.evaluate(() => sheet(false));
  await game.waitForFunction(() => !window.raxMicrophoneGrant() && track.readyState === 'ended');
  await page.evaluate(() => sheet(true));
  await ready();
  if (!sample) await game.evaluate(() => local.say('late caption'));
  await game.waitForFunction(() => !document.querySelector('#game + [aria-live]')?.textContent);
  assert.equal(await game.evaluate(() => window.calls), 1);
  assert.deepEqual(said, []);
  assert.deepEqual(errors, []);
  console.log((sample ? 'Vosk' : 'Local') + ' captions passed in the prompt. Closing stops capture. Reopening stays off.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive:true, force:true });
}
