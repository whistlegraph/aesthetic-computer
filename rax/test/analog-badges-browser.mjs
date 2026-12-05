// node rax/test/analog-badges-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
const dir = await mkdtemp(join(tmpdir(), 'rax-analog-'));
const app = createRaxServer({
  stateDir: dir,
  guests: false,
  listHandles: async () => [],
});
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch(
    existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {},
  );
  const page = await browser.newPage({ viewport: { width: 960, height: 540 } });
  const errors = [];
  page.on('pageerror', (error) => errors.push(error.message));
  await page.addInitScript(() => {
    localStorage.setItem('rax-hands', 'pad');
    localStorage.setItem('ac:fps-hud', '1');
    const pad = {
      index: 0,
      id: 'Xbox Controller',
      mapping: 'standard',
      connected: true,
      axes: [0, 0, 0, 0],
      buttons: Array.from({ length: 17 }, () => ({ value: 0, pressed: false })),
    };
    Object.defineProperty(navigator, 'getGamepads', { value: () => [pad] });
    window.testPad = pad;
  });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(
    () =>
      window.raxDebug?.().tick > 5 &&
      document.querySelector('canvas').raxStats?.input === 'pad',
  );
  const render = (label, tiny, sample) =>
    page.evaluate(
      async ([label, tiny, sample]) => {
        const { drawSpans, hintSpans, setPadLayout } = await import(
          './highlight.mjs'
        );
        setPadLayout('standard', sample);
        const rects = [],
          labels = [];
        const pen = {
          rect: (...args) => rects.push(args),
          text: (...args) => labels.push(args),
          small: (...args) => labels.push(args),
        };
        drawSpans(pen, hintSpans(label), 50, 50, 1, { tiny, shadow: null });
        return { rects, labels };
      },
      [label, tiny, sample],
    );

  for (const tiny of [false, true]) {
    const rest = { LS: [0, 0], RS: [0, 0], LT: 0, RT: 0 };
    const moving = { LS: [1, 0], RS: [0, -1], LT: 0.25, RT: 0.75 };
    for (const [key, dx, dy] of [
      ['LS', 3, 0],
      ['RS', 0, 3],
    ]) {
      const idle = await render('[' + key + ']', tiny, rest),
        active = await render('[' + key + ']', tiny, moving);
      const dot = active.rects.at(-1),
        center = idle.rects.at(-1);
      assert.deepEqual([dot[0] - center[0], dot[1] - center[1]], [dx, dy]);
      assert(dot[0] < active.labels[0][1]);
      const part = await render('[' + key + ']', tiny, { ...rest, [key]: [.5, 0] });
      const lit = part.rects.slice(-2);
      assert.deepEqual(lit.map(r=>r[0]-center[0]),[1,2]);
      assert.equal(lit[0][5],lit[1][5]);
      assert.deepEqual(idle.labels, active.labels);
    }
    for (const key of ['LT', 'RT']) {
      const idle = await render('[' + key + ']', tiny, rest),
        active = await render('[' + key + ']', tiny, moving);
      assert.equal(idle.rects.length, 1);
      assert.equal(active.rects.length, 2);
      assert.equal(active.rects[1][3], active.rects[0][3] * moving[key]);
      assert.deepEqual(idle.labels, active.labels);
    }
    assert.deepEqual(
      await render('{w} [Y]', tiny, rest),
      await render('{w} [Y]', tiny, moving),
    );
  }

  const active = () => {
    testPad.axes = [0.72, -0.52, -0.54, 0.66];
    testPad.buttons[6].value = 0.28;
    testPad.buttons[7].value = 0.72;
  };
  await page.evaluate(active);
  const preview = process.env.RAX_BADGE_PREVIEW;
  if (preview) {
    await page.waitForTimeout(350);
    await page.screenshot({ path: join(preview, 'rax-pad-intro.png') });
    await page.waitForTimeout(14500);
    await page.screenshot({ path: join(preview, 'rax-pad-held.png') });
  }
  assert.deepEqual(errors, []);
  console.log(
    'Both badge fonts showed calibrated stick travel and proportional trigger fill; keycaps and face buttons retained their appearance.',
  );
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
