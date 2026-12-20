// node rax/test/jungle-browser.mjs
// Walk through the arch on the pool's court into the jungle, take a gun up, meet the first wave, and walk home through the arch there.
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
import { JUNGLE_ROOM, POOL_DOOR, JUNGLE_DOOR, JUNGLE_GUNS } from '../jungle.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-jungle-'));
const app = createRaxServer({ stateDir, guests: true, listHandles: async () => ['jeffrey'], verifyIdentity: async (handle) => ({ handle, sub: 'test:' + handle }) });
const errors = [], capture = process.env.ART_CAPTURE;
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({ channel: process.env.RAX_CHROME_CHANNEL || undefined, args: process.env.RAX_GL ? [] : ['--disable-webgl'] });
  if (capture) await mkdir(capture, { recursive: true });
  const page = await browser.newPage({ viewport: { width: 960, height: 540 } });
  page.on('pageerror', (e) => errors.push(e.message));
  await page.addInitScript(() => { window.acTOKEN = 'jeffrey'; }); // (signed in: only a handle has a body)
  const snap = async (name) => { if (capture) await page.screenshot({ path: join(capture, 'jungle-' + name + '.png') }); };
  const until = async (what, test, ms = 10000) => {
    for (const end = Date.now() + ms; Date.now() < end;) { if (await test()) return; await delay(50); }
    assert.fail('never: ' + what);
  };
  const body = (room) => app.rooms.get(room)?.match.seats.find(Boolean)?.player;
  // Stand the body somewhere, as the server has it, and let the page hear of it.
  const stand = async (room, at) => { Object.assign(body(room), { vx: 0, vz: 0, pitch: 0, ...at }); await delay(700); };

  await page.goto(base + '/');
  await until('a body in the pool', () => !!body(STAGE));
  await until('down out of the sky, on the court or in the water', () => { const b = body(STAGE); return !b.skyEntry && (b.onGround || b.swimming); }, 30000);
  const look = (yaw) => page.evaluate((yaw) => window.rax.look({ yaw, pitch: 0 }), yaw);
  const walk = (x, z) => page.evaluate((to) => { window.rax.walkTo(to); }, { x, z });
  await stand(STAGE, { x: POOL_DOOR.x, z: POOL_DOOR.z - 4.5 });
  await look(0);
  await delay(500);
  await snap('pool-door');
  await stand(STAGE, { x: POOL_DOOR.x, z: POOL_DOOR.z - 0.9 });
  await page.keyboard.down('KeyW'); // (on its own feet, or swimming, north through the arch)
  // (The pool fills and drains, and its water carries a swimmer: set the body before the arch again if it has not gone through in a few seconds.)
  for (let tries = 0; tries < 4 && !body(JUNGLE_ROOM); tries++) {
    for (let k = 0; k < 40 && !body(JUNGLE_ROOM); k++) await delay(100);
    if (!body(JUNGLE_ROOM) && body(STAGE)) { await stand(STAGE, { x: POOL_DOOR.x, z: POOL_DOOR.z - 0.9 }); await look(0); }
  }
  await until('through the arch, in the jungle', () => !!body(JUNGLE_ROOM));
  await page.keyboard.up('KeyW');
  assert.match(new URL(page.url()).pathname, /jungle/);
  const match = app.rooms.get(JUNGLE_ROOM).match;
  assert.equal(match.mission.name, 'jungle');
  await delay(1200);
  await snap('arrived');
  await stand(JUNGLE_ROOM, { x: 0, z: -8.5 });
  await look(180);
  await delay(500);
  await snap('arch-home');
  await look(0);
  await stand(JUNGLE_ROOM, { x: JUNGLE_GUNS[1].x, z: JUNGLE_GUNS[1].z, yaw: 0 });
  await until('a gun in hand', () => match.held(body(JUNGLE_ROOM).seat) != null);
  await until('the first wave', () => match.wave === 1 && match.heads.length > 0, 15000);
  await delay(800);
  await snap('first-wave');
  Object.assign(match, { heads: [], headsOwed: 0, headQueue: [], bossOwed: null, headAt: Infinity }); // (the way home is open at any time; empty the sky and hold the wave so nothing bites on the way)
  await stand(JUNGLE_ROOM, { x: JUNGLE_DOOR.x, z: JUNGLE_DOOR.z + 2 });
  await look(180);
  await page.keyboard.down('KeyW'); // (south through the arch home)
  await until('home through the arch', () => !!body(STAGE));
  await page.keyboard.up('KeyW');
  await delay(800);
  await snap('home');
  const there = body(STAGE);
  assert.ok(Math.hypot(there.x - POOL_DOOR.x, there.z - POOL_DOOR.z) > 2, 'and not stood in the arch again');
  assert.deepEqual(errors, []);
  console.log('ok: pool → jungle → first wave → pool');
} finally {
  await browser?.close();
  await app.close?.();
  app.server.close();
  await rm(stateDir, { recursive: true, force: true });
}
