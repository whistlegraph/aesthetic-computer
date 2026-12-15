// node rax/test/trackpad-cable-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

process.env.RAX_BOWL_WRIST = 'attached';
const stateDir = await mkdtemp(join(tmpdir(), 'rax-cable-'));
const app = createRaxServer({ guests: true, stateDir, listHandles: async () => ['pilot'],
  verifyIdentity: async () => ({ handle: 'pilot', sub: 'test:pilot' }) });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {});
  const page = await browser.newPage({ viewport: { width: 640, height: 400 } });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.addInitScript(() => { window.acTOKEN = 'pilot'; });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().alive && raxDebug().wristEquipped && raxDebug().seat >= 0);
  await page.mouse.click(320, 200);
  // Use a host hint to launch, then let the browser infer each gesture.
  await page.evaluate(() => { window.raxPointerKind = 'trackpad'; });
  await page.mouse.wheel(0, -720);
  await page.waitForFunction(() => raxDebug().third && raxDebug().deviceProgress === 1);
  await page.evaluate(() => { delete window.raxPointerKind; });
  const length = () => page.evaluate(() => raxDebug().boomLength);
  const start = await length();
  for (const sign of [-1, 1]) {
    const samples = await page.evaluate(sign => {
      const canvas = document.querySelector('#game');
      // A vertical swipe builds to mouse-sized deltas, then coasts.
      return [3, 14, 35, 62, 100, 64, 32, 13, 4].map(step => {
        canvas.dispatchEvent(new WheelEvent('wheel', { deltaY: sign * step, bubbles: true, cancelable: true }));
        return { kind: raxPointer(), length: raxDebug().boomLength };
      });
    }, sign);
    assert.ok(samples.every(s => s.kind === 'trackpad'), 'the fast part of the swipe stays on the trackpad');
    assert.ok(samples.slice(1).every((s, i) => sign * (s.length - samples[i].length) < 0),
      'each step moves the cable in the same direction');
    await page.waitForTimeout(450);
    assert.equal(await length(), samples.at(-1).length, 'the released cable stays put');
  }
  assert.ok(Math.abs(await length() - start) < 1e-6, 'equal swipes return to the same length');

  // A new gesture can come from a wheel. Wheel down pays out one notch.
  await page.mouse.wheel(0, 100);
  await page.waitForFunction(before => raxPointer() === 'mouse' && raxDebug().boomLength > before, start);
  await page.waitForTimeout(550);
  await page.mouse.wheel(0, -100);
  await page.waitForFunction(before => Math.abs(raxDebug().boomLength - before) < 1e-6, start);
  assert.deepEqual(errors, []);
  console.log('Two-finger cable travel, release and mouse-wheel reversal passed.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
