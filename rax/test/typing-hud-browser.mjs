// The prompt button and typed text stay put when the ask list changes.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({ guests: true, listHandles: async () => [] });
const probe = `
import { createView } from './view.mjs';
import { spawn } from './world.mjs';
const canvas = document.querySelector('#game'), view = await createView(canvas);
const me = spawn(0);
window.typingHud = async ({ chat, active, corner = false, input = 'keys' }) => {
  view.grid(corner ? { pixel: 2, width: innerWidth / 2, height: innerHeight / 2 } : null);
  const line = { text: 'hello', cursor: 5 };
  const state = {
    me, players: [me], seat: 0, stats: !corner, inspectHud: true, shadows: false, input,
    corner, worldPosition: { x: 1.9, y: 2.6, z: -9.9 },
    version: 'abc1234', connection: { label: '145 ms', bars: 3, measured: true, delay: .4, uneven: .2 }, served: 'ca',
    prompt: { ...line, open: !corner && !chat }, chat: { ...line, open: chat, lines: [] },
    missionBoard: { machine: 'desk', agent: 'codex', waiting: active ? 1 : 0,
      asks: active ? [
        { id: 'abcdef', status: 'working', summary: 'adjust the clock and fit a long request into the available space' },
        { id: '012345', status: 'queued', summary: 'add an ask badge' },
        { id: '321fed', status: 'failed', summary: 'change the radio station' },
      ] : [] },
  };
  for (let i = 0; i < 3; i++) { view.render(state); await new Promise(requestAnimationFrame); }
  const { hudRegions, grid } = canvas.raxStats;
  return { hudRegions, grid, hit: view.cornerHit(16, 16) };
};`;
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: 'chrome', args: ['--enable-unsafe-webgpu'] });
  const page = await browser.newPage({ deviceScaleFactor: 2 });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.route('**/client.mjs*', r => r.fulfill({ contentType: 'application/javascript', body: probe }));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?grain=0');
  await page.waitForFunction(() => window.typingHud, null, { timeout: 12000 });
  for (const [width, height, input] of [[614, 438, 'keys'], [390, 700, 'touch'], [340, 280, 'pad'], [1100, 650, 'keys'], [1100, 260, 'keys']]) {
    await page.setViewportSize({ width, height });
    let anchor;
    for (const active of [true, false, true]) {
      const { hudRegions, grid, hit } = await page.evaluate(s => typingHud(s), { corner: true, active, input });
      const button = hudRegions.find(r => r.id === 'prompt-button'), clock = hudRegions.find(r => r.id === 'clock');
      assert(button && hit, JSON.stringify({ grid, button, clock }));
      assert.deepEqual([button.x, button.y], [6, 6]);
      anchor ??= button;
      assert.deepEqual(button, anchor);
      assert(clock && clock.x >= button.x + button.w + 2 && clock.y === 6, JSON.stringify({ grid, button, clock }));
      if (width === 1100 && active) {
        assert.equal(clock.h, height === 650 ? 51 : 25);
        if (height === 650 && process.env.RAX_HUD_CAPTURE)
          await page.screenshot({ path: process.env.RAX_HUD_CAPTURE + '-queue.png', clip: { x: 0, y: 0, width, height: 130 } });
      }
      if (width === 614 && active) {
        assert(button.h <= 13, 'coordinates and key stay next to the caret');
        assert.equal(clock.h, 25, 'one status row and one ask');
        const capture = process.env.RAX_HUD_CAPTURE;
        const image = PNG.sync.read(await page.screenshot(capture ? { path: capture + '-prompt.png' } : {}));
        const scale = image.width / grid.width;
        for (let y = 6; y < 16; y++) for (let x = 6; x < 12; x++) {
          const i = 4 * (Math.floor((y + .5) * scale) * image.width + Math.floor((x + .5) * scale));
          assert(image.data[i] < 50 && image.data[i + 1] > 200 && image.data[i + 2] > 200, 'cyan caret at Prompt origin');
        }
      }
    }
  }
  for (const [width, height] of [[1040, 650], [390, 700]]) {
    await page.setViewportSize({ width, height });
    for (const chat of [true, false]) {
      let idleHeight, anchor;
      for (const active of [false, true, false]) {
        const { hudRegions, grid } = await page.evaluate(s => typingHud(s), { chat, active });
        const region = id => hudRegions.find(b => b.id === id);
        const clock = region('clock'), esc = region('cancel-hint'), panel = region('controls');
        assert(clock && esc && panel, JSON.stringify({ clock, esc, panel }));
        anchor ??= [panel.x, panel.y];
        assert.deepEqual([panel.x, panel.y], anchor);
        assert(esc.y >= clock.y + clock.h, JSON.stringify({ clock, esc }));
        assert(esc.y >= panel.y + panel.h || esc.x >= panel.x + panel.w);
        assert(esc.x >= 0 && esc.x + esc.w <= grid.width && esc.y + esc.h <= grid.height);
        idleHeight ??= clock.h;
        assert.equal(clock.h > idleHeight, active);
      }
    }
  }
  assert.deepEqual(errors, []);
  console.log('Prompt stays at the top left. Chat and build cancel hints clear the clock and asks.');
} finally {
  await browser?.close();
  await app.close();
}
