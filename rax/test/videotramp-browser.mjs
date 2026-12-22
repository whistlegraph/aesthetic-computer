// The actual Origin client, a local guest and a keyboard. The cover can
// stay closed for half a minute, so allow one full pool countdown.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'videotramp-'));
const app = createRaxServer({ stateDir, oneRoom:true, guests:true, listHandles: async () => [] });
const gpu = process.env.RAX_TEST_GPU === '1', gl = process.env.RAX_TEST_GL === '1';
const vulkan = (gpu || gl) && process.platform === 'linux';
const errors = [], sent = [];
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({
    channel: process.env.RAX_CHROME_CHANNEL || (gpu || gl ? 'chrome' : undefined), headless: !vulkan,
    args: vulkan ? ['--enable-unsafe-webgpu', '--enable-gpu', '--ignore-gpu-blocklist', '--ozone-platform=x11',
      '--enable-features=Vulkan', '--use-vulkan=native', '--use-angle=vulkan'] : gpu || gl ? [] : ['--disable-webgl'],
  });
  const page = await browser.newPage({ viewport: { width: 840, height: 520 } });
  page.on('pageerror', e => errors.push(e.message));
  page.on('websocket', socket => socket.on('framesent', ({payload}) => {
    if (typeof payload === 'string' && payload.includes('/tramp')) sent.push(payload);
  }));
  await page.route('**/*', route => {
    const url = new URL(route.request().url());
    if (url.pathname.endsWith('/kidlisp-source') && ['berz','bop','roz'].includes(url.searchParams.get('code')))
      errors.push('Unexpected store request ' + url.pathname);
    return url.origin === base ? route.continue() : route.abort();
  });
  await page.addInitScript(() => { window.RTCPeerConnection = undefined; });
  await page.goto(base + '/?debug&grain=0&lens=0&fovea=0' + (gpu ? '' : '&gl=1'));
  await page.waitForFunction(() => window.raxDebug?.().player && raxDebug().seat >= 0);
  assert.equal(await page.locator('#game').getAttribute('data-engine'), gpu ? 'webgpu' : gl ? 'webgl2' : 'canvas2d');
  async function playing(code) {
    await page.waitForFunction(code => {
      const { tramp } = raxDebug();
      return tramp.code === code && tramp.layer >= 0 && tramp.frames > 2;
    }, code, {timeout:55000});
    const { room, tramp } = await page.evaluate(() => raxDebug());
    assert.equal(room, 'origin');
    assert.equal(tramp.name, '$' + code + ':128');
    assert.equal(tramp.backend === 'webgpu', gpu);
    return tramp;
  }
  const command = async text => {
    await page.keyboard.press('t');
    await page.keyboard.type(text);
    await page.keyboard.press('Enter');
  };
  const first = await playing('berz');
  await command('/tramp $bop');
  await playing('bop');
  await command('/tramp $pie');
  assert.equal(await page.evaluate(() => raxDebug().tramp.code), 'bop');
  await command('/tramp roz');
  await playing('roz');
  await command('/tramp berz');
  await page.waitForFunction(n => raxDebug().tramp.code === 'berz' && raxDebug().tramp.frames > n, first.frames, {timeout:55000});
  await page.emulateMedia({ reducedMotion:'reduce' });
  await page.waitForFunction(() => {
    const { tramp } = raxDebug();
    return tramp.name === '$berz:still:128' && tramp.layer >= 0;
  }, null, {timeout:55000});
  const still = await page.evaluate(() => raxDebug().tramp.frames);
  await page.waitForTimeout(600);
  assert.equal(await page.evaluate(() => raxDebug().tramp.frames), still);
  await page.emulateMedia({ reducedMotion:'no-preference' });
  await playing('berz');
  assert.deepEqual(sent, []);
  assert.deepEqual(errors, []);
  console.log('Opened $berz, switched to $bop and $roz, then resumed $berz. No chat or store requests.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, {recursive:true, force:true});
}
