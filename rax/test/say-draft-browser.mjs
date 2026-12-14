// node rax/test/say-draft-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-say-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => ['amy', 'bo'],
  verifyIdentity: async token => ({ handle: token, sub: 'account:' + token }) });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const browser = await chromium.launch({ args: ['--enable-unsafe-swiftshader', '--use-angle=swiftshader', '--mute-audio'] });
try {
  const page = await browser.newPage({ viewport: { width: 380, height: 260 } });
  const sent = [], errors = [];
  page.on('pageerror', error => errors.push(error.message));
  page.on('websocket', socket => socket.on('framesent', ({ payload }) => {
    if (typeof payload !== 'string' || !payload.startsWith('{')) return;
    const frame = JSON.parse(payload);
    if (frame.type === 'say') sent.push(frame.text);
  }));
  await page.addInitScript(() => { window.acTOKEN = sessionStorage.getItem('test-account') || 'amy'; });
  const ready = async (handle = 'amy') => {
    await page.waitForFunction(name => {
      const state = window.rax?.state();
      return state?.connected && state.you.seated && state.you.handle === name && state.you.x !== null;
    }, handle);
    await page.locator('#game').focus();
  };
  const draft = () => page.evaluate(() => JSON.parse(sessionStorage.getItem('rax-say-draft')));
  const press = key => page.keyboard.press(key);
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?gl');
  await ready();
  await press('KeyT');
  await page.keyboard.type('hello ');
  await page.locator('#game').evaluate(canvas => {
    const clipboardData = new DataTransfer();
    clipboardData.setData('text/plain', 'room');
    canvas.dispatchEvent(new ClipboardEvent('paste', { clipboardData }));
  });
  await press('ArrowLeft');
  assert.equal((await draft()).text, 'hello room');
  assert.equal((await draft()).cursor, 9);
  await page.reload();
  await ready();
  assert.deepEqual(sent, []);
  await page.keyboard.type('!');
  assert.equal((await draft()).text, 'hello roo!m');
  await press('Enter');
  assert.equal(await draft(), null);
  await page.waitForTimeout(100);
  assert.deepEqual(sent, ['hello roo!m']);

  await press('KeyT');
  await page.keyboard.type('private');
  assert.equal((await draft()).text, 'private');
  await page.evaluate(() => sessionStorage.setItem('test-account', 'bo'));
  await page.reload();
  await ready('bo');
  await press('KeyT');
  await page.keyboard.type('other');
  assert.equal((await draft()).text, 'other');
  await press('Escape');
  assert.equal(await draft(), null);
  assert.deepEqual(sent, ['hello roo!m']);
  assert.deepEqual(errors, []);
  console.log('Say draft restored with paste and cursor, sent once, cleared on Escape and isolated across accounts.');
} finally {
  await browser.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
