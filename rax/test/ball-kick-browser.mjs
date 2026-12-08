// node rax/test/ball-kick-browser.mjs — one real player and one ordered watcher.
// Hold back their ordered ball feed equally and sample the poses given to the renderer.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { BALL } from '../ball.mjs';

const app = createRaxServer({ guests: true, oneRoom: false, movementRTC: true, listHandles: async () => [] });
const dropKick = process.env.RAX_TEST_DROP_KICK === '1';
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({
    ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}),
    args: ['--mute-audio', '--disable-renderer-backgrounding', '--disable-background-timer-throttling', '--disable-backgrounding-occluded-windows'],
  });
  const base = 'http://127.0.0.1:' + app.server.address().port + '/~lobby?debug';
  async function connect(watch) {
    const page = await browser.newPage({ viewport: { width: 480, height: 320 } });
    await page.route('**/view.mjs*', async route => {
      const original = new URL(route.request().url());
      if (original.searchParams.has('ball-test-original')) return route.continue();
      original.searchParams.set('ball-test-original','1');
      const url = JSON.stringify(original.href);
      await route.fulfill({ contentType: 'text/javascript', body: `
        export * from ${url};
        import {createView as original} from ${url};
        export async function createView(...args) {
          const view = await original(...args), render = view.render.bind(view);
          view.render = props => {
            const b = props.balls?.find(b => b.id === 0);
            if (b) {
              window.drawnBall = [b.x, b.z];
              if (window.measureKick && Math.hypot(b.vx,b.vz) > 1 && !window.firstKick)
                window.firstKick = performance.timeOrigin + performance.now();
            }
            return render(props);
          };
          return view;
        }` });
    });
    await page.goto(base + (watch ? '&film' : ''));
    await page.waitForFunction(watch
      ? () => window.rax?.state().connected && window.raxDebug?.().seat === -1
      : () => window.raxDebug?.().player && window.raxMovement?.().open);
    return page;
  }
  const actor = await connect(false), watcher = await connect(true);
  const room = app.rooms.get('lobby'), body = room.match.seats.find(Boolean).player;
  Object.assign(body, { x: -3, z: -3, vx: 0, vz: 0 });
  Object.assign(app.ball.ball, { room: 'lobby', x: -3, y: BALL.r, z: -1.6, vx: 0, vy: 0, vz: 0 });
  const pages = [actor,watcher];
  for (const page of pages) {
    await page.waitForFunction(() => window.drawnBall?.[0] === -3 && window.drawnBall[1] === -1.6);
    await page.evaluate(() => { window.measureKick = true; });
  }
  const delayMs = 200;
  let confirmedAt, earlyCopies = 0;
  const wallNow = () => performance.timeOrigin + performance.now();
  for (const socket of room.clients.keys()) {
    const peer = socket.movementPeer;
    if (peer) {
      const sendDatagram = peer.send.bind(peer);
      peer.send = text => {
        if (JSON.parse(text).ball) {
          earlyCopies++;
          assert.ok(Buffer.byteLength(text) <= 1200);
          if (dropKick) return;
        }
        return sendDatagram(text);
      };
    }
    const send = socket.send.bind(socket);
    socket.send = function(text,...args) {
      if (!text.startsWith('{"type":"ball",')) return send(text,...args);
      const ball = JSON.parse(text);
      if (confirmedAt === undefined && Math.hypot(ball.vx,ball.vz) > 1) confirmedAt = wallNow();
      setTimeout(() => { if (socket.readyState === 1) send(text,...args); },delayMs);
    };
  }
  const walk = actor.evaluate(async () => {
    const began = performance.timeOrigin + performance.now();
    rax.look({yaw:0,pitch:0});
    await rax.move({fwd:1,seconds:0.5});
    return began;
  });
  await Promise.all(pages.map(page => page.waitForFunction(() => window.firstKick, null, {timeout:10000})));
  const began = await walk;
  const [fast, ordered] = await Promise.all(pages.map(page => page.evaluate(() => window.firstKick)));
  const earlierMs = Math.round(ordered-fast);
  assert.ok(earlyCopies && confirmedAt !== undefined);
  console.log(JSON.stringify({dropKick, orderedBallDelayMs:delayMs, firstKickDrawnEarlierMs:earlierMs,
    moveStartToActorDrawMs: Math.round(fast-began), confirmedToActorDrawMs: Math.round(fast-confirmedAt),
    confirmedToWatcherDrawMs: Math.round(ordered-confirmedAt)}));
  if (dropKick) assert.ok(fast-confirmedAt >= delayMs-2, 'a lost datagram falls back to ordered delivery');
  else assert.ok(earlierMs > delayMs / 2, 'the player saw the same confirmed kick ahead of the ordered watcher');
} finally {
  await browser?.close();
  await app.close();
}
