// node rax/test/release-follow-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({ listHandles: async () => [] });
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
  await page.route(/\/\?console=ff1&debug$/, async route => {
    loads++;
    await route.fulfill({ contentType: 'text/html', body: html.replace(`content="${initial.pageBuild}"`, `content="${scene}"`) });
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
  console.log('joined', loads);
  assert.deepEqual(await page.evaluate(() => window.updateSounds || []), []);
  const room = [...app.rooms.values()].find(room => room.clients.size);
  const socket = [...room.clients.keys()][0];
  socket.send(JSON.stringify({ type: 'restart', seconds: 5 }));
  await page.waitForFunction(() => releaseShown.goal === 'room restarting');
  console.log('restart notice seen');
  socket.terminate();
  await page.waitForFunction(() => window.releaseShown.goal !== 'room restarting' && raxDebug().tick > 4);
  assert.equal(loads, 1);
  assert.deepEqual(await page.evaluate(() => window.updateSounds || []), []);
  console.log('rejoined');
  scene = 'b';
  await page.waitForFunction(() => releaseShown.wire?.includes('update ready'));
  assert.equal(loads, 1);
  assert.deepEqual(await page.evaluate(() => window.updateSounds), [false]);
  active = false;
  await page.waitForFunction(() => document.querySelector('meta[name="rax-build"]').content === 'b');
  await joined();
  console.log('joined', loads);
  await page.waitForFunction(() => releaseShown.wire === 'rax updated');
  assert.equal(loads, 2);
  await page.reload();
  await joined();
  console.log('joined', loads);
  assert.equal(await page.evaluate(() => releaseShown.wire === 'rax updated'), false);
  assert.deepEqual(await page.evaluate(() => window.updateSounds || []), []);
  assert.deepEqual(errors, []);
  console.log('FF1 cold start, ordinary reconnection, delayed release, verified arrival and manual relaunch passed');
} finally {
  await browser?.close();
  await app.close();
}
