// node rax/test/trail-cam-browser.mjs
// A page that only looks on (a guest: the title and attract cameras, a stream) is in the bowl; a body goes onto the jungle's trail and the camera goes after it and flies behind it; the body gone, the camera is home again.
// ART_CAPTURE=<dir> keeps a picture of each step.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
import { JUNGLE_ROOM } from '../jungle.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-trail-cam-'));
const app = createRaxServer({ stateDir, listHandles: async () => ['jeffrey'], verifyIdentity: async (handle) => ({ handle, sub: 'test:' + handle }) });
const errors = [], capture = process.env.ART_CAPTURE;
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({ channel: process.env.RAX_CHROME_CHANNEL || undefined, args: process.env.RAX_GL ? [] : ['--disable-webgl'] });
  if (capture) await mkdir(capture, { recursive: true });
  const until = async (what, test, ms = 20000) => {
    for (const end = Date.now() + ms; Date.now() < end;) { if (await test()) return; await delay(100); }
    assert.fail('never: ' + what);
  };
  const watchers = (room) => [...(app.rooms.get(room)?.sessions.values() || [])].filter((m) => m.seat < 0).length;
  const bodies = (room) => app.rooms.get(room)?.match.seats.filter((s) => s?.player.alive).length || 0;

  const camera = await browser.newPage({ viewport: { width: 960, height: 540 } }); // (not signed in: it looks on)
  camera.on('pageerror', (e) => errors.push(e.message));
  camera.on('console', (m) => { if (/is not defined|stopped drawing|TypeError|ReferenceError/.test(m.text())) errors.push(m.text().slice(0, 300)); });
  await camera.goto(base + '/?console=1'); // (a TV: the title and attract cameras)
  await until('a camera in the bowl', () => watchers(STAGE) === 1);
  await delay(3500);
  if (capture) await camera.screenshot({ path: join(capture, 'cam-bowl.png') });

  const player = await (await browser.newContext({ viewport: { width: 640, height: 360 } })).newPage();
  player.on('pageerror', (e) => errors.push(e.message));
  await player.addInitScript(() => { window.acTOKEN = 'jeffrey'; });
  await player.goto(base + '/~jungle');
  await until('a body on the trail', () => bodies(JUNGLE_ROOM) === 1);
  await until('the camera goes after it', () => watchers(JUNGLE_ROOM) === 1 && watchers(STAGE) === 0);
  assert.equal(bodies(JUNGLE_ROOM), 1, 'and takes no body there');
  await delay(2500);
  if (capture) await camera.screenshot({ path: join(capture, 'cam-trail.png') });
  // It keeps behind the body as it goes up the trail.
  const b = app.rooms.get(JUNGLE_ROOM).match.seats.find(Boolean).player;
  // Stay outside the first tiger’s range while the camera catches up.
  b.z += 9;
  await delay(2000);
  if (capture) await camera.screenshot({ path: join(capture, 'cam-trail-on.png') });
  assert.equal(bodies(JUNGLE_ROOM), 1);
  assert.equal(watchers(JUNGLE_ROOM), 1);

  await player.close();
  await until('the trail empty, the camera is home', () => watchers(STAGE) === 1 && watchers(JUNGLE_ROOM) === 0, 30000);
  await delay(1500);
  if (capture) await camera.screenshot({ path: join(capture, 'cam-home.png') });
  assert.deepEqual(errors, []);
  console.log('ok: bowl camera → trail → home');
} finally {
  await browser?.close();
  await app.close?.();
  app.server.close();
  await rm(stateDir, { recursive: true, force: true });
}
