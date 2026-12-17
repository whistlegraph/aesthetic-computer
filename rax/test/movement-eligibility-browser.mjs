// node rax/test/movement-eligibility-browser.mjs
// Exercise sign-in on an already connected page. Keep the real ordered socket
// and force ICE failure only on the two FF1 pages.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({
  guests: false, movementRTC: true, listHandles: async () => ['tester'],
  verifyIdentity: async token => ({ handle: token, sub: 'test:' + token }),
});
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: 'chrome', args: process.platform === 'linux' ? ['--enable-gpu', '--use-angle=gl'] : [] });
  for (const mode of ['watch', 'drone', 'artwork', 'native']) {
    const ff1 = mode === 'artwork' || mode === 'native';
    const page = await browser.newPage({ viewport: { width: 540, height: 320 },
      ...(mode === 'native' && { userAgent: 'Mozilla/5.0 Chrome/145.0.0.0 RaxFF1/1' }) });
    const errors = [];
    page.on('pageerror', e => errors.push(e.message));
    await page.addInitScript(({mode, ff1}) => {
      window.WebSocket = class extends WebSocket {
        constructor(url, ...args) {
          const u = new URL(url, location.href);
          const game = u.pathname === '/play';
          if (game && mode === 'drone') u.searchParams.set('drone', '1');
          if (game && mode === 'watch') u.searchParams.set('watch', '1');
          super(u, ...args);
          if (game) window.gameSocket = this;
        }
      };
      if (ff1) window.RTCPeerConnection = class {
        async setRemoteDescription() {
          this.iceConnectionState = 'failed';
          this.oniceconnectionstatechange();
        }
        close() {}
      };
    }, {mode, ff1});
    const url = 'http://127.0.0.1:' + app.server.address().port + '/?debug&gl' + (ff1 ? '&console=ff1' : '');
    await page.goto(url, { waitUntil: 'domcontentloaded' });
    await page.waitForFunction(() => window.rax?.state().connected && window.raxMovement?.().rtcState);
    assert.equal(await page.evaluate(() => raxMovement().rtcAttempts), 0, mode);
    if (mode !== 'watch') {
      await page.evaluate(() => gameSocket.send(JSON.stringify({ type: 'account', accessToken: 'tester' })));
      const expected = { drone: 'open', artwork: 'fallback', native: 'retry' }[mode];
      await page.waitForFunction(state => raxMovement().rtcState === state, expected, {timeout: 15000});
      assert.equal(await page.evaluate(() => raxMovement().rtcAttempts), 1, mode);
      if (ff1) {
        const [room] = app.rooms.values();
        const [seat] = room.clients.values();
        await page.waitForFunction(() => window.raxDebug?.().player);
        const initial = room.match.seats[seat].ack;
        await page.evaluate(() => rax.move({ fwd: 1, seconds: 1.5 }));
        // Software rendering can take several frames to flush ordered inputs.
        const until = Date.now() + 10000;
        while (room.match.seats[seat].ack <= initial + 30 && Date.now() < until) await delay(50);
        assert.ok(room.match.seats[seat].ack > initial + 30, mode + ' advanced over WebSocket');
      } else {
        assert.equal(await page.evaluate(() => !!raxDebug().player), false);
      }
    }
    assert.deepEqual(errors, []);
    console.log(mode, await page.evaluate(() => raxMovement().rtcState));
    await page.close();
  }
} finally {
  await browser?.close();
  await app.close();
}
