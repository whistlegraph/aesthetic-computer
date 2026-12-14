// Exercise the same prompt mesh as the ticket list changes while typing.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({ guests: true, listHandles: async () => [] });
const probe = `
import { createView } from './view.mjs';
import { spawn } from './world.mjs';
const canvas = document.querySelector('#game'), view = await createView(canvas);
const me = spawn(0);
window.typingHud = async ({ chat, active }) => {
  const line = { text: 'hello', cursor: 5 };
  const state = {
    me, players: [me], seat: 0, stats: true, shadows: false, input: 'keys',
    prompt: { ...line, open: !chat }, chat: { ...line, open: chat, lines: [] },
    missionBoard: { machine: 'desk', agent: 'codex', waiting: active ? 1 : 0,
      tickets: active ? [
        { id: 'abcdef', status: 'working', summary: 'adjust the clock' },
        { id: '012345', status: 'queued', summary: 'add a ticket badge' },
      ] : [] },
  };
  for (let i = 0; i < 3; i++) { view.render(state); await new Promise(requestAnimationFrame); }
  const { hudRegions, grid } = canvas.raxStats;
  return { hudRegions, grid };
};`;
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: 'chrome', args: ['--enable-unsafe-webgpu'] });
  const page = await browser.newPage();
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.route('**/client.mjs*', r => r.fulfill({ contentType: 'application/javascript', body: probe }));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?grain=0');
  await page.waitForFunction(() => window.typingHud, null, { timeout: 12000 });
  for (const [width, height] of [[1040, 650], [390, 700]]) {
    await page.setViewportSize({ width, height });
    for (const chat of [true, false]) {
      let idleHeight;
      for (const active of [false, true, false]) {
        const { hudRegions, grid } = await page.evaluate(s => typingHud(s), { chat, active });
        const region = id => hudRegions.find(b => b.id === id);
        const clock = region('clock'), esc = region('cancel-hint'), panel = region('controls');
        assert(clock && esc && panel, JSON.stringify({ clock, esc, panel }));
        assert(esc.y >= clock.y + clock.h, JSON.stringify({ clock, esc }));
        assert(esc.y >= panel.y + panel.h || esc.x >= panel.x + panel.w);
        assert(esc.x >= 0 && esc.x + esc.w <= grid.width && esc.y + esc.h <= grid.height);
        idleHeight ??= clock.h;
        assert.equal(clock.h > idleHeight, active);
      }
    }
  }
  assert.deepEqual(errors, []);
  console.log('Chat and build cancel hints clear the clock and tickets on wide and narrow screens.');
} finally {
  await browser?.close();
  await app.close();
}
