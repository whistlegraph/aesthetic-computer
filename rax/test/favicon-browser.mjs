// node rax/test/favicon-browser.mjs
// Exercise the page and its real import map without starting a room.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({ listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port + '/';
  browser = await chromium.launch({ channel: process.env.RAX_CHROME_CHANNEL || undefined });
  const page = await browser.newPage({ reducedMotion:'no-preference' });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.route('**/client.mjs*', route => route.fulfill({ contentType:'text/javascript', body:'' }));
  await page.clock.install();
  await page.goto(base);
  const still = page.locator('head link[rel=icon][href="./favicon.png"]');
  const animated = page.locator('head link[rel=icon][href^="data:image/png"]');
  await animated.waitFor({ state:'attached', timeout:5000 });
  const first = await animated.getAttribute('href');
  await page.clock.runFor(220);
  assert.notEqual(await animated.getAttribute('href'), first);
  assert.equal(await still.count(), 1);

  await page.emulateMedia({ reducedMotion:'reduce' });
  await animated.waitFor({ state:'detached' });
  await page.clock.runFor(5000);
  assert.equal(await animated.count(), 0);
  assert.equal(await still.count(), 1);
  await page.emulateMedia({ reducedMotion:'no-preference' });
  await animated.waitFor({ state:'attached', timeout:5000 });
  // Headless tabs can all be visible at once. Simulate a background tab.
  await page.evaluate(() => {
    Object.defineProperty(document, 'hidden', { configurable:true, value:true });
    document.dispatchEvent(new Event('visibilitychange'));
  });
  await page.clock.runFor(5000);
  assert.equal(await animated.count(), 0);
  await page.evaluate(() => {
    delete document.hidden;
    document.dispatchEvent(new Event('visibilitychange'));
  });
  await page.clock.runFor(1300);
  assert.equal(await animated.count(), 1);
  await page.evaluate(() => window.dispatchEvent(new Event('pagehide')));
  await page.clock.runFor(5000);
  assert.equal(await animated.count(), 0);
  assert.equal(await still.count(), 1);

  for (const suffix of ['?film','?console=ff1']) {
    await page.goto(base + suffix);
    await page.clock.runFor(5000);
    assert.equal(await animated.count(), 0, suffix);
    assert.equal(await still.count(), 1, suffix);
  }
  assert.deepEqual(errors, []);
  console.log('Rax tab animation, motion preference, background, film and console passed.');
} finally {
  await browser?.close();
  await app.close();
}
