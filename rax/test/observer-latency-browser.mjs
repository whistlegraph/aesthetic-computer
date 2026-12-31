// Run with node rax/test/observer-latency-browser.mjs. Two Chrome pages on
// the same host share a monotonic clock. Measure when each draws the player
// crossing the same point, including the spectator's interpolation delay.
// RAX_TEST_ADAPTIVE=1 trials a lower buffer on steady links in the observer tab.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

function crossings(rows, axis, midpoint) {
  const result = [];
  for (let i = 1; i < rows.length; i++) {
    const a = rows[i - 1], b = rows[i];
    if ((a[axis] < midpoint) === (b[axis] < midpoint)) continue;
    const fraction = (midpoint - a[axis]) / (b[axis] - a[axis]);
    result.push({ time: a[0] + fraction * (b[0] - a[0]), direction: Math.sign(b[axis] - a[axis]) });
  }
  return result;
}

const app = createRaxServer({ guests: true, movementRTC: true, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({
    ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}),
    args: ['--enable-unsafe-webgpu', '--mute-audio', '--disable-renderer-backgrounding', '--disable-background-timer-throttling', '--disable-backgrounding-occluded-windows'],
  });
  const viewport = { width: 640, height: 400 };
  const actor = await browser.newPage({ viewport }), observer = await browser.newPage({ viewport });
  const base = 'http://127.0.0.1:' + app.server.address().port + '/~observer-test?debug';
  await actor.goto(base);
  await actor.waitForFunction(() => window.raxDebug?.().player && window.raxMovement?.().open);
  await observer.goto(base + '&film');
  await observer.waitForFunction(() => window.rax?.state().connected && window.raxDebug?.().seat === -1);
  // Sample the pose returned to the renderer, after extrapolation and easing.
  const adaptive = process.env.RAX_TEST_ADAPTIVE === '1';
  await observer.evaluate(async ({seat, adaptive}) => {
    const { RemoteEase, SnapshotClock } = await import('./presentation.mjs');
    if (adaptive) {
      const { INTERP_TICKS } = await import('./world.mjs');
      const { get: normalDelay } = Object.getOwnPropertyDescriptor(SnapshotClock.prototype, 'delay');
      Object.defineProperty(SnapshotClock.prototype, 'delay', { configurable: true, get() {
        const normal = normalDelay.call(this);
        if (!this.own) return normal;
        const lateTicks = normal - INTERP_TICKS;
        return lateTicks + 3 + Math.min(3, Math.max(0, lateTicks - 1));
      } });
    }
    const sample = RemoteEase.prototype.sample;
    window.observerTrack = [];
    RemoteEase.prototype.sample = function (i, ...args) {
      const pose = sample.call(this, i, ...args);
      if (pose && i === seat) window.observerTrack.push([performance.timeOrigin + performance.now(), pose.x, pose.z]);
      return pose;
    };
  }, { seat: await actor.evaluate(() => raxDebug().seat), adaptive });
  const local = await actor.evaluate(async () => {
    const track = [];
    let timer;
    function frame() {
      const p = window.raxShown;
      if (p) track.push([performance.timeOrigin + performance.now(), p[0], p[2]]);
      timer = requestAnimationFrame(frame);
    }
    frame();
    try {
      rax.look({ yaw: 0, pitch: 0 });
      for (let i = 0; i < 8; i++) await rax.move({ right: i % 2 ? -0.55 : 0.55, seconds: 0.8 });
      await new Promise(resolve => setTimeout(resolve, 800));
    } finally { cancelAnimationFrame(timer); }
    return track;
  });
  const remote = await observer.evaluate(() => window.observerTrack);
  const span = axis => Math.max(...local.map(p => p[axis])) - Math.min(...local.map(p => p[axis]));
  const axis = span(1) > span(2) ? 1 : 2;
  assert.ok(span(axis) > 1, 'strafe covered at least one metre');
  const midpoint = Math.min(...local.map(p => p[axis])) + span(axis) / 2;
  const mine = crossings(local, axis, midpoint), theirs = crossings(remote, axis, midpoint);
  assert.equal(mine.length, 8, 'actor crossed once per strafe');
  assert.deepEqual(theirs.map(x => x.direction), mine.map(x => x.direction), 'observer displayed every crossing once, in order');
  const lag = theirs.map((x, i) => Math.round(x.time - mine[i].time));
  console.log(JSON.stringify({ adaptive, actorFrames: local.length, observerFrames: remote.length, crossingDelayMs: lag }));
  assert.ok(lag.every(ms => ms >= -17 && ms < 500), 'observer crossed within half a second on loopback');
} finally {
  await browser?.close();
  await app.close();
}
