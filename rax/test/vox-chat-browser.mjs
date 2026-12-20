// Exercise the room, /api/say, the in-memory clip and the real Web Audio
// player with recorded voices. No provider calls or credits required.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync, readFileSync } from 'node:fs';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';
import say from '../../system/netlify/functions/say.js';

const fixtures = new Map();
for (const [file, text, starts, ends] of [
  ['8bb4239c2a1a', 'three. two. one!', [.12, 1, 1.8], [.56, 1.48, 2.32]],
  ['095efc93f55f', 'send it!', [.04, .5], [.44, .7]],
  ['4718e17b1d25', "i'm gonna do it.", [.04, .16, .48, .56], [.16, .48, .56, .76]],
]) {
  const characters = [...text];
  let i = 0;
  const indices = characters.map(ch => ch === ' ' ? i++ : i);
  fixtures.set(text, {
    audio_base64: readFileSync(new URL('../film/voices/' + file + '.mp3', import.meta.url)).toString('base64'),
    alignment: { characters, character_start_times_seconds: indices.map(i => starts[i]), character_end_times_seconds: indices.map(i => ends[i]) },
  });
}
const calls = [], errors = [], fetched = [];
const realFetch = globalThis.fetch;
globalThis.fetch = async (url, options) => {
  if (!String(url).startsWith('https://api.elevenlabs.io/')) throw new Error('offline');
  const { text } = JSON.parse(options.body);
  calls.push({ url, text });
  return Response.json(fixtures.get(text));
};

const app = createRaxServer({
  guests: true, prefix: '/rax', listHandles: async () => [], resolveHandleColors: async () => null,
  verifyIdentity: async handle => ({ handle, sub: 'test:' + handle }),
  sayFetch: async (_, { method, body }) => {
    const request = JSON.parse(body);
    if (request.provider === 'jeffrey') {
      const { audio_base64, alignment } = fixtures.get(request.from);
      return Response.json({ audio:audio_base64, alignment, url:'https://art.aesthetic.computer/tts-cache/jeffrey/test.mp3' });
    }
    const result = await say.handler({ httpMethod: method, headers: {}, body });
    return new Response(result.body, { status: result.statusCode, headers: result.headers });
  },
});
let browser;
const peers = [];
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}),
    args: process.env.RAX_GPU ? ['--enable-unsafe-webgpu'] : ['--disable-webgl'] });
  const viewport = { width: 480, height: 270 };
  const page = await browser.newPage({ viewport });
  page.on('pageerror', e => errors.push(e.message));
  page.on('response', res => { if (res.url().includes('/vox/')) fetched.push(res.status()); });
  await page.addInitScript(gpu => {
    if (!gpu) Object.defineProperty(navigator, 'gpu', { value: undefined });
    window.acTOKEN = 'nova';
  }, !!process.env.RAX_GPU);
  await page.route(/\/view\.mjs\?v=/, async route => {
    const response = await route.fetch();
    const body = (await response.text()).replace('canvas.raxStats = {', `
      window.chips = chatVoxBoxes.map(b => ({ x: (b.x0 + b.x1) / 2, y: (b.y0 + b.y1) / 2, text: b.line.text, handle:b.line.handle }));
      if (episodeHud && chat?.vox) (window.light ||= []).push([episodeHud.speaker, episodeHud.said]);
      canvas.raxStats = {`);
    await route.fulfill({ response, body });
  });
  await page.goto('http://' + host + '/rax/~studio?debug', { waitUntil: 'domcontentloaded' });
  await page.waitForFunction(() => window.rax?.state().you.handle === 'nova' && raxDebug().seat >= 0);
  await page.keyboard.press('Shift');
  await page.waitForFunction(() => raxDebug().audible);
  await page.evaluate(() => {
    window.played = [];
    const play = raxSfx.speech.bind(raxSfx);
    raxSfx.speech = (buffer, mouth, options) => {
      const voice = play(buffer, mouth, options);
      played.push({ at: voice.began, duration: buffer.duration, mouth, rate:buffer.sampleRate, stress:options.stress,
        live: !!voice, peak: buffer.getChannelData(0).reduce((n, x) => Math.max(n, Math.abs(x)), 0) });
      window.lastVoice = voice;
      return voice;
    };
  });
  async function join(handle) {
    const ws = new WebSocket('ws://' + host + '/rax/play?room=studio&protocol=' + PROTOCOL + '&account=1');
    peers.push(ws);
    await once(ws, 'open');
    ws.send(JSON.stringify({ type: 'account', accessToken: handle }));
    await page.waitForFunction(handle => rax.state().nearby.some(p => p.handle === handle), handle);
    return ws;
  }
  const second = await join('kip');
  await page.keyboard.press('KeyT');
  const line = 'three. two. one!';
  // On software WebGL the key events can stall snapshots long enough to
  // disconnect. Use the chat's paste path there and type on the canvas run.
  if (process.env.RAX_GPU) await page.evaluate(text => {
    const clipboardData = new DataTransfer();
    clipboardData.setData('text', text);
    document.getElementById('game').dispatchEvent(new ClipboardEvent('paste', { clipboardData }));
  }, line);
  else await page.keyboard.type(line);
  await page.keyboard.press('Enter');
  await page.waitForFunction(() => played.length === 1);
  second.send(JSON.stringify({ type: 'say', text: 'send it!' }));
  await page.waitForFunction(() => played.length === 2 && window.light?.some(([who]) => who === '@kip'));
  const played = await page.evaluate(() => window.played);
  assert.deepEqual(fetched, [200, 200]);
  assert.equal(calls.length, 2);
  assert.ok(calls.every(call => call.url.endsWith('/with-timestamps')));
  assert.notEqual(calls[0].url, calls[1].url);
  assert.ok(played.every(p => p.live && p.peak > .01 && Number.isFinite(p.mouth?.x)));
  assert.ok(played[1].at >= played[0].at + played[0].duration, 'one line finishes before another begins');
  const marks = await page.evaluate(() => light.filter(([who]) => who === '@nova').map(([, i]) => i));
  assert.ok(marks.includes(0) && marks.includes(2), 'captions advance with the audio: ' + JSON.stringify(marks));
  const chip = await page.evaluate(text => chips.find(c => c.text === text), line);
  await page.mouse.click(chip.x * viewport.width, chip.y * viewport.height);
  await page.waitForFunction(() => played.length === 3);
  assert.equal(await page.evaluate(() => played[2].duration), played[0].duration);
  await page.mouse.click(chip.x * viewport.width, chip.y * viewport.height);
  assert.equal(await page.evaluate(() => lastVoice.time()), -1, 'pressing the same speaker stops playback');
  assert.equal(fetched.length, 2, 'the chip replays decoded audio');

  // Nova and Cheese share Jessica and the exact same room MP3. Only Cheese
  // sings it. Jeffrey follows with his own voice through the same worker.
  const cheese = await join('cheese'), jeffrey = await join('jeffrey');
  cheese.send(JSON.stringify({ type:'say', text:line }));
  await page.waitForFunction(() => played.length === 4);
  jeffrey.send(JSON.stringify({ type:'say', text:"i'm gonna do it." }));
  await page.waitForFunction(() => light.some(([who, i]) => who === '@jeffrey' && i === 3));
  const [high, low] = await page.evaluate(() => played.slice(3));
  assert.equal(calls.length, 2, 'sung and spoken Jessica share one provider render');
  assert.deepEqual([high.stress, low.stress], [.12, .04]);
  assert.notEqual(high.duration, played[0].duration);
  assert.ok([high,low].every(p => p.rate === 24000 && p.peak > .01 && Number.isFinite(p.mouth?.x)));
  assert.ok(low.at >= high.at + high.duration);
  assert.ok(await page.evaluate(() => light.some(([who,i]) => who === '@cheese' && i === 2)));
  const sung = await page.evaluate(() => chips.find(c => c.handle === 'cheese'));
  const count = fetched.length;
  await page.mouse.click(sung.x * viewport.width, sung.y * viewport.height);
  await page.waitForFunction(() => played.length === 6);
  assert.equal(await page.evaluate(() => played[5].duration), high.duration);
  assert.equal(fetched.length, count);
  assert.deepEqual(errors, []);
  console.log('Spoken and sung chat, positioned playback, word timing, queue, replay and stop passed.');
} finally {
  for (const peer of peers) peer.terminate();
  await browser?.close();
  await app.close();
  globalThis.fetch = realFetch;
}
