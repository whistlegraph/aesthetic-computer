// node rax/test/release-follow-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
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
  const html = await (await fetch(base)).text();
  assert.ok(html.includes(`name="rax-build" content="${initial.pageBuild}"`), 'real document and health agree');
  browser = await chromium.launch(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {});
  const page = await browser.newPage({ viewport: { width: 900, height: 600 } });
  page.setDefaultTimeout(12000);
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  let scene = 'a', active = true, loads = 0;
  page.on('request', request => { if (request.isNavigationRequest() && request.frame() === page.mainFrame()) loads++; });
  // Leave top-level navigation on the real local origin so Chromium grants its socket access.
  await page.route(/\/client\.mjs\?v=/, async route => {
    const response = await route.fetch();
    const body = (await response.text()).replace('const loadedPage =', `document.querySelector('meta[name="rax-build"]').content = ${JSON.stringify(scene)}; const loadedPage =`);
    await route.fulfill({ response, body });
  });
  await page.route('**/health', route => route.fulfill({ json: { ...initial, pageBuild: scene, phase: 4 } }));
  await page.route('**/release-window', route => route.fulfill({ json: { active, reset: active ? 0 : Date.now() } }));
  await page.route(/\/view\.mjs\?v=/, async route => {
    const response = await route.fetch();
    await route.fulfill({ response, body: (await response.text()).replace('canvas.raxStats = {', 'window.releaseShown = {wire:wire?.text,goal:goal?.text}; canvas.raxStats = {') });
  });
  await page.route(/\/sfx\.mjs\?v=/, async route => {
    const response = await route.fetch();
    await route.fulfill({ response, body: (await response.text()).replace('releaseCue(ready) {', "releaseCue(ready) { window.updateSounds ||= []; window.updateSounds.push(ready);") });
  });
  await page.goto(base + '/?console=ff1&debug', {waitUntil: 'domcontentloaded'});
  const joined = () => page.waitForFunction(() => window.raxDebug?.().tick > 4 && !!window.releaseShown);
  await joined();
  assert.deepEqual(await page.evaluate(() => window.updateSounds || []), []);
  const room = [...app.rooms.values()].find(room => room.clients.size);
  const socket = [...room.clients.keys()][0];
  socket.send(JSON.stringify({ type: 'restart', seconds: 5 }));
  await page.waitForFunction(() => releaseShown.goal === 'room restarting');
  socket.terminate();
  await page.waitForFunction(() => window.releaseShown.goal !== 'room restarting' && raxDebug().tick > 4);
  assert.equal(loads, 1);
  assert.deepEqual(await page.evaluate(() => window.updateSounds || []), []);
  scene = 'b';
  await page.waitForFunction(() => releaseShown.wire?.includes('update ready'));
  assert.equal(loads, 1);
  assert.deepEqual(await page.evaluate(() => window.updateSounds), [false]);
  active = false;
  await page.waitForFunction(() => document.querySelector('meta[name="rax-build"]').content === 'b');
  await joined();
  await page.waitForFunction(() => releaseShown.wire === 'rax updated');
  assert.equal(loads, 2);
  await page.reload();
  await joined();
  assert.equal(await page.evaluate(() => releaseShown.wire === 'rax updated'), false);
  assert.deepEqual(await page.evaluate(() => window.updateSounds || []), []);
  assert.deepEqual(errors, []);
  console.log('FF1 cold start, ordinary reconnection, delayed release, verified arrival and manual relaunch passed');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
