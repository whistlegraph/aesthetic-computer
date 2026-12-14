// node rax/test/live-reflection-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const probe = `
import { createView } from './view.mjs';
import { Projector } from './project.mjs';
import { model } from './paint.mjs';
import { drawGuestEye } from './spectator-models.mjs';
import { STAGE, STAGE_HALF } from './world.mjs';
const canvas = document.querySelector('#game'), view = await createView(canvas);
const eyes = [12, 20, 32].map(n => model(pen => drawGuestEye(pen, n)));
const draw = Projector.prototype.draw;
let calls;
Projector.prototype.draw = function (mesh, x, y, z, yaw, pitch, ...rest) {
  if (eyes.some(eye => eye.length === mesh.length && eye.every((v,i) => v === mesh[i])))
    calls.push({ x, y, z, yaw, pitch, viewerZ: this.eye.z });
  return draw.call(this, mesh, x, y, z, yaw, pitch, ...rest);
};
window.sample = async (live, guests, yaw = 0, pitch = 0) => {
  globalThis.liveQR = live ? {} : null;
  const camera = { x: .4, y: 1.7, z: 9, yaw, pitch };
  const members = Array.from({ length: guests }, () => ({ seat: -1, guestView: { mode: 'orbit', subject: 0 } }));
  for (let i = 0; i < 3; i++) {
    calls = [];
    view.render({ camera, roomKey: STAGE, half: STAGE_HALF, roof: true, players: [], members,
      watchOnly: true, seat: -1, episodeCamera: true, bare: true, shadows: false, windSeconds: 0, sunAt: .34 });
    await new Promise(requestAnimationFrame);
  }
  return calls;
};`;

const app = createRaxServer({ guests: true });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: 'chrome', args: ['--enable-unsafe-swiftshader'] });
  const page = await browser.newPage({ viewport: { width: 360, height: 640 } });
  page.on('pageerror', error => console.error(error.message));
  await page.route('**/reflection-test*', route => route.fulfill({
    contentType: 'text/html',
    body: '<style>*{margin:0}canvas{width:100vw;height:100vh}</style><canvas id="game"></canvas><script type="module">' + probe + '</script>',
  }));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/reflection-test?gl=1&grain=0');
  await page.waitForFunction(() => window.sample);
  assert.deepEqual(await page.evaluate(() => sample(false, 2)), [], 'ordinary episode cameras stay clean');
  const live = await page.evaluate(() => sample(true, 0));
  assert.equal(live.length, 1);
  assert.ok(live[0].viewerZ > 13.65, 'the reflected camera sees the eye');
  assert.deepEqual([live[0].x, live[0].y, live[0].z], [.4, 1.7, 9]);
  const shared = await page.evaluate(() => sample(true, 2, 5, -3));
  assert.equal(shared.length, 2, 'one LIVE eye and one shared guest shot');
  assert.ok(shared.every(call => call.viewerZ > 13.65), 'no eyes in the direct shot');
  assert.ok(Math.abs(shared[0].yaw - 5 * Math.PI / 180) < .001);
  assert.ok(Math.abs(shared[0].pitch - 3 * Math.PI / 180) < .001);
  assert.deepEqual(await page.evaluate(() => {
    globalThis.raxGlass = false;
    return sample(true, 2);
  }), [], 'no extra eyes when reflections are off');
} finally {
  await browser?.close();
  await app.close();
}
