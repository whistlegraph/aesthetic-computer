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
  await page.addInitScript(() => {
    Object.defineProperty(window, 'speechSynthesis', { value: {
      speak(line) {
        sessionStorage.spoken = JSON.stringify([...JSON.parse(sessionStorage.spoken || '[]'), line.text]);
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
  await page.route('**/health', route => route.fulfill({ json: { ...initial, pageBuild: scene, phase: 4,
    commit: { message: 'Rax 123abc: ' + (scene === 'a' ? 'old news' : 'the banks now rise'),
      changes: scene === 'b' ? ['Rax: metallic spray with sparkling flakes', 'Rax: skaters lean on the rail'] : [] },
    lifecycle: { ...initial.lifecycle, build: scene, updateAt } } }));
  await page.route('**/release-window', route => route.fulfill({ json: { active, reset: 0, reloadAt } }));
  await page.route(/\/view\.mjs\?v=/, async route => {
    const response = await route.fetch();
    await route.fulfill({ response, body: (await response.text()).replace('canvas.raxStats = {', 'window.releaseShown = {wire:wire?.text,goal:goal?.text}; canvas.raxStats = {') });
  });
  await page.goto(base + '/?console=ff1&debug', {waitUntil: 'domcontentloaded'});
  const joined = () => page.waitForFunction(() => window.raxDebug?.().tick > 4 && !!window.releaseShown);
  await joined();
  await page.keyboard.press('Shift');
  const room = [...app.rooms.values()].find(room => room.clients.size);
  const socket = [...room.clients.keys()][0];
  socket.send(JSON.stringify({ type: 'restart', seconds: 5 }));
  await page.waitForTimeout(300);
  assert.notEqual(await page.evaluate(()=>releaseShown.goal),'room restarting');
  socket.terminate();
  await page.waitForFunction(()=>window.rax?.state().connected && raxDebug().tick>4);
  await page.waitForFunction(()=>window.raxDebug().tick>8);
  assert.equal(loads, 1);
  scene = 'b';
  updateAt = Date.now() + 1600;
  await page.waitForFunction(() => rax.state().lifecycle.updateAt > 0);
  await page.waitForTimeout(2000);
  assert.doesNotMatch(await page.evaluate(()=>releaseShown.wire || ''),/update|online/);
  assert.deepEqual(await spoken(), []);
  assert.equal(loads, 1);
  active = false;
  reloadAt = Date.now() + 2200;
  await page.waitForFunction(() => document.querySelector('meta[name="rax-build"]').content === 'b');
  await joined();
  await page.waitForFunction(() => releaseShown.wire === 'New in Rax. metallic spray with sparkling flakes.');
  await page.keyboard.press('Shift');
  await page.waitForTimeout(500);
  assert.deepEqual(await spoken(), []);
  assert.equal(loads, 2);
  await page.reload();
  await joined();
  await page.keyboard.press('Shift');
  await page.waitForFunction(() => window.raxDebug().audible);
  assert.doesNotMatch(await page.evaluate(()=>releaseShown.wire || ''), /New in Rax/);
  assert.deepEqual(await spoken(), []);
  assert.equal(await page.evaluate(() => rax.state().lifecycle.updateAt), updateAt);
  // The restarted process has a new document. Reload directly from the outage.
  scene='c';
  reloadAt=Date.now()+60000;
  const latest=[...app.rooms.values()].find(r=>r.clients.size);
  [...latest.clients.keys()][0].terminate();
  await page.waitForFunction(()=>document.querySelector('meta[name="rax-build"]').content==='c');
  await joined();
  await page.waitForFunction(() => releaseShown.wire === 'New in Rax. the banks now rise.');
  await page.waitForTimeout(1300);
  assert.equal(loads,4,'one additional navigation for the combined release');
  assert.deepEqual(await spoken(),[]);
  assert.deepEqual(errors, []);
  console.log('FF1 reconnect, shared release deadline, change notices and ordinary reload passed');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
