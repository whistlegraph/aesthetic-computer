// Module workers do not inherit the page's import map. A bare import in
// any dependency could silently return the whole wash to the main thread.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({ guests: true, prefix: '/rax' });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: process.env.RAX_CHROME_CHANNEL || undefined });
  const page = await browser.newPage();
  await page.route('**/worker-test', route => route.fulfill({
    contentType: 'text/html', body: '<!doctype html><title>Bowl worker</title>',
  }));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/rax/worker-test');
  const result = await page.evaluate(async () => {
    const { BowlSampler } = await import('./bowl-sampler.mjs');
    const { voyage } = await import('./bowl-ship.mjs');
    const { paintWash } = await import('./bowl-wash.mjs');
    const { model } = await import('./paint.mjs');
    const sampler = new BowlSampler();
    const tick = (Date.UTC(2026, 11, 13) / 1000 + 51) * 30;
    const sample = i => sampler.sample(tick + i, true, false, null, 42 + i / 30);
    const next = async i => {
      const deadline = AbortSignal.timeout(10000);
      while (sampler.busy && !sampler.failed) {
        deadline.throwIfAborted();
        await new Promise(resolve => setTimeout(resolve, 5));
      }
      if (sampler.failed) throw Error('Bowl worker failed to load or run');
      const frame = sample(i);
      if (frame?.tick !== tick + i) throw Error('Missing prepared frame ' + i);
      return frame;
    };
    try {
      sample(0);
      const first = await next(1);
      const pose = first.poses.turtle[0];
      const size = pose.length;
      await next(2);
      const recycled = pose.byteLength === 0 && first.water.byteLength === 0;
      const third = await next(3);
      // The mesh changes size as the bowl drains, even between these ticks.
      const course = voyage(third.tick / 30);
      const expected = model(mesh => paintWash(mesh, course, true, null, null));
      return {
        recycled, sea: third.buffers.sea.length > 0,
        wash: expected.length > 0 && third.water.length === expected.length &&
          expected.every((v, i) => v === third.water[i]),
        poses: size > 0 && third.poses.turtle.length === 2 &&
          third.poses.turtle.every(v => v.length === size && v.every(Number.isFinite)),
      };
    } finally {
      sampler.destroy();
    }
  });
  assert.deepEqual(result, { recycled: true, sea: true, wash: true, poses: true });
  console.log('Bowl worker served, sampled and recycled water and swimmer buffers.');
} finally {
  await browser?.close();
  await app.close();
}
