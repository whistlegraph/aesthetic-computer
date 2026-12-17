// A second screen takes the body while the first is playing a panel.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, PLAZA } from '../world.mjs';
import { kioskFront, kioskPlan } from '../kiosks-plan.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-dock-handoff-'));
const app = createRaxServer({
  stateDir, guests: false, listHandles: async () => ['pilot'],
  verifyIdentity: async token => token === 'pilot-test' && { handle: 'pilot', sub: 'test:pilot' },
});
let browser, other;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({ args: ['--disable-webgl'] });
  const page = await browser.newPage({ viewport: { width: 640, height: 400 } });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  // The frame guard catches exceptions before they reach pageerror.
  page.on('console', m => { if (m.text().startsWith('rax frame')) errors.push(m.text()); });
  const url = 'http://' + host + '/host';
  await page.route(url, route => route.fulfill({ contentType: 'text/html', body: `
    <style>html, body, iframe { margin: 0; border: 0; width: 100%; height: 100% }</style>
    <script>
      window.acTOKEN = 'pilot-test';
      window.show = open => frames[0].postMessage({
        type: 'rax:sheet', open, away: !open, phase: open ? 'opened' : 'closed',
        grid: { pixel: 2, left: 0, top: 0, width: 320, height: 200 },
      }, location.origin);
      onmessage = e => { if (e.data?.type === 'rax:sheet:hello') show(true); };
    </script>
    <iframe src="/~plaza?debug&embed=prompt"></iframe>` }));
  await page.goto(url);
  const game = page.frames().find(f => f.url().includes('embed=prompt'));
  await game.waitForFunction(() => window.raxDebug?.().player && raxDebug().panels.includes('yard-notepat'));
  const seat = await game.evaluate(() => raxDebug().seat);
  const board = kioskPlan(PLAZA).find(p => p.id === 'yard-notepat');
  async function enterPanel() {
    const player = app.rooms.get(PLAZA).match.seats[seat].player;
    Object.assign(player, kioskFront(board, 3), { life: player.life + 1 });
    await game.waitForFunction(x => Math.abs(raxDebug().player?.x - x) < .2, board.x);
    await game.evaluate(yaw => raxLook({ yaw, pitch: 0 }), board.yaw);
    await game.waitForFunction(() => raxDebug().focus === 'panel:yard-notepat');
    await game.locator('#game').press('f');
    await game.waitForFunction(() => raxDebug().dock?.t === 1);
  }
  await enterPanel();
  await page.keyboard.down('a');
  await game.waitForFunction(() => raxDebug().inside?.keys.includes('KeyA'));

  other = new WebSocket('ws://' + host + '/play?room=' + PLAZA + '&protocol=' + PROTOCOL,
    { headers: { authorization: 'Bearer pilot-test' } });
  await once(other, 'open');
  await game.waitForFunction(() => raxDebug().seat < 0);
  const after = await game.evaluate(async () => {
    const canvas = document.querySelector('#game'), before = canvas.raxStats;
    await new Promise(done => requestAnimationFrame(() => requestAnimationFrame(done)));
    const { dock, inside, watchOnly } = raxDebug();
    return { dock, inside, watchOnly, drew: canvas.raxStats !== before };
  });
  assert.deepEqual(errors, []);
  assert.deepEqual(after, { dock: null, inside: null, watchOnly: true, drew: true });
  await page.keyboard.up('a');
  await page.keyboard.press('q');
  await game.waitForFunction(seat => raxDebug().seat === seat && !!raxDebug().player, seat);
  assert.ok(await game.evaluate(() => !raxDebug().dock && !raxDebug().heldControls.includes('KeyA')));
  other.close();
  await once(other, 'close');

  // The host can also drop the seat while the return glide is still in progress.
  await enterPanel();
  await page.evaluate(() => show(false));
  await game.waitForFunction(() => raxDebug().seat < 0 && !raxDebug().sheetOpen);
  assert.equal(await game.evaluate(() => raxDebug().dock), null);
  await page.evaluate(() => show(true));
  await game.waitForFunction(() => raxDebug().player && raxDebug().sheetOpen && rax.state().connected);
  assert.deepEqual(errors, []);
  console.log('Screen focus released on takeover and exit. Rendering and controls recovered.');
} finally {
  other?.terminate();
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
