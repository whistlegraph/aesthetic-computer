// Replay the Bowl's 2.55 s silence on a real page with UDP unavailable.
// Run with the same Chrome installation as movement-channel-browser.mjs.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

// With RAX_TEST_RTC_RECOVERY=1 let the first negotiation time out,
// then verify an actual RTC reconnect and a silent open channel.
const retry = process.env.RAX_TEST_RTC_RECOVERY === '1';
const browser = await chromium.launch({ channel: 'chrome', headless: true,
  args: ['--disable-gpu', '--disable-webgl', '--disable-background-timer-throttling'] });
const app = createRaxServer({ guests: true, movementRTC: true, listHandles: async () => [] });
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const page = await browser.newPage({ viewport: { width: 540, height: 320 } });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.addInitScript(retry => {
    if (!retry) window.RTCPeerConnection = undefined;
    else {
      const fast = RTCDataChannel.prototype.send;
      RTCDataChannel.prototype.send = function (data) {
        if (window.blackhole) return;
        fast.call(this, data);
      };
    }
    // Hold just the initial request so the same page is its own control.
    const send = WebSocket.prototype.send;
    WebSocket.prototype.send = function (data) {
      if (retry && typeof data === 'string' && data.startsWith('{"type":"movement-answer"') &&
          JSON.parse(data).attempt === 1) return;
      if (!window.enableBackup && typeof data === 'string' && data.startsWith('{"type":"movement-backup"')) {
        window.enableBackup = () => send.call(this, data);
        return;
      }
      send.call(this, data);
    };
  }, retry);
  await page.goto(`http://127.0.0.1:${app.server.address().port}/?debug`, { waitUntil: 'domcontentloaded' });
  await page.waitForFunction(() => window.enableBackup && window.raxDebug?.().player);
  const room = [...app.rooms.values()][0], [primary, seat] = [...room.clients][0];
  const original = primary.send.bind(primary);
  const walk = async () => {
    const before = room.match.seats[seat].ack;
    const held = [];
    primary.pause();
    primary.send = (data, ...args) => {
      if (typeof data === 'string' && data.startsWith('{"type":"snapshot"')) held.push([data, ...args]);
      else original(data, ...args);
    };
    try {
      const stats = await page.evaluate(async () => {
        const samples = [], start = performance.now();
        const timer = setInterval(() => samples.push(raxDebug().pending), 16);
        try { await rax.move({ fwd: 1, seconds: 2.551 }); }
        finally { clearInterval(timer); }
        samples.sort((a, b) => a - b);
        return { ms: Math.round(performance.now() - start), median: samples[samples.length >> 1],
          peak: samples.at(-1), ...raxMovement() };
      });
      assert.ok(held.length > 100, 'the game socket should be stalled for the whole walk');
      return { ...stats, applied: room.match.seats[seat].ack - before };
    } finally {
      primary.send = original;
      primary.resume();
      for (const args of held) original(...args);
      await page.waitForFunction(() => raxDebug().pending < 6);
    }
  };
  const ordered = await walk();
  await page.evaluate(() => enableBackup());
  await page.waitForFunction(() => raxMovement().backup);
  const backup = await walk();
  console.log(JSON.stringify({ ordered, backup }));
  assert.equal(room.clients.size, 1);
  assert.ok(ordered.peak > 100 && ordered.applied < 15);
  assert.ok(backup.backupReceived > 15 && backup.applied > 100 && backup.peak < 30);
  assert.ok(!backup.open && !backup.received && !backup.sent);
  if (retry) {
    await page.waitForFunction(() => raxMovement().open && raxMovement().rtcAttempts >= 2 &&
      !raxMovement().backup, null, {timeout: 30000});
    const recovered = await page.evaluate(() => raxMovement());
    assert.equal(recovered.rtcReason, 'timeout');
    assert.equal(recovered.rtcOpens, 1);
    await page.evaluate(() => { window.blackhole = true; });
    await page.waitForFunction(() => raxMovement().rtcReason === 'no-feedback' && raxMovement().backup,
      null, {timeout: 12000});
    const silent = await page.evaluate(() => raxMovement());
    assert.ok(!silent.open && silent.backup);
    await page.evaluate(() => { window.blackhole = false; });
    await page.waitForFunction(() => raxMovement().open && raxMovement().rtcOpens >= 2 &&
      !raxMovement().backup, null, {timeout: 20000});
    const reopened = await page.evaluate(() => raxMovement());
    console.log(JSON.stringify({recovered, silent, reopened}));
    assert.equal(reopened.rtcAttempts, 3);
    assert.equal(room.clients.size, 1);
  }
  assert.deepEqual(errors, []);
  await page.close();
} finally {
  await browser.close();
  await app.close();
}
