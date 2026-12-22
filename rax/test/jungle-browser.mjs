// node rax/test/jungle-browser.mjs
// Push the palm stone in the bowl's wall, walk in while the stones stand apart, take a gun up, pass the first gate and meet what lives there; then, the mission cleared, go down the hole at the trail's end and come out of the wall again.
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
import { JUNGLE, JUNGLE_ROOM, JUNGLE_HOLE, JUNGLE_GUNS } from '../jungle.mjs';
import { JUNGLE_STONE, popOut, doorOpen, inWallDoor } from '../jungle-door.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-jungle-'));
const app = createRaxServer({ stateDir, guests: true, listHandles: async () => ['jeffrey'], verifyIdentity: async (handle) => ({ handle, sub: 'test:' + handle }) });
const errors = [], capture = process.env.ART_CAPTURE;
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  const gl = !!process.env.RAX_GL;
  const args = !gl ? ['--disable-webgl'] : process.platform === 'linux'
    ? ['--enable-gpu','--use-angle=gl','--ignore-gpu-blocklist'] : [];
  browser = await chromium.launch({ channel: process.env.RAX_CHROME_CHANNEL || undefined, args });
  if (capture) await mkdir(capture, { recursive: true });
  const page = await browser.newPage({ viewport: { width: 960, height: 540 } });
  page.on('pageerror', (e) => errors.push(e.message));
  page.on('console', (m) => { if (/is not defined|stopped drawing|TypeError|ReferenceError/.test(m.text())) errors.push(m.text().slice(0, 300)); });
  await page.addInitScript(() => { window.acTOKEN = 'jeffrey'; }); // (signed in: only a handle has a body)
  const snap = async (name) => { if (capture) await page.screenshot({ path: join(capture, 'jungle-' + name + '.png') }); };
  const until = async (what, test, ms = 10000) => {
    for (const end = Date.now() + ms; Date.now() < end;) { if (await test()) return; await delay(50); }
    assert.fail('never: ' + what);
  };
  const body = (room) => app.rooms.get(room)?.match.seats.find(Boolean)?.player;
  // Stand the body somewhere, as the server has it, and let the page hear of it.
  const stand = async (room, at) => { Object.assign(body(room), { vx: 0, vz: 0, pitch: 0, ...at }); await delay(700); };

  await page.goto(base + '/~jungle-door?debug' + (gl ? '&gl=1&fovea=0' : ''));
  if (gl) await page.waitForFunction(() => document.querySelector('#game').raxStats?.backend==='webgl2');
  await until('a body in the pool', () => !!body(STAGE));
  await page.evaluate(() => document.querySelector('#game').setAttribute('data-inspect-hud', ''));
  const palmHint = () => page.evaluate(() => document.querySelector('#game').raxStats?.hudRegions?.some(r => r.id === 'jungle-hint'));
  await until('down out of the sky, on the court or in the water', () => { const b = body(STAGE); return !b.skyEntry && (b.onGround || b.swimming); }, 30000);
  const look = (yaw) => page.evaluate((yaw) => window.rax.look({ yaw, pitch: 0 }), yaw);
  const walk = (x, z) => page.evaluate((to) => { window.rax.walkTo(to); }, { x, z });
  const out = popOut(), pool = { get jungleDoor() { return app.rooms.get(STAGE).match.jungleDoor; }, get tick() { return app.rooms.get(STAGE).match.tick; } }; // (the room is made again when a body comes back to it)
  const toStone = Math.atan2(JUNGLE_STONE.x, JUNGLE_STONE.z) * 180 / Math.PI;
  const before = async () => { await stand(STAGE, { x: out.x, z: out.z }); await look(toStone); await delay(400); };
  await until('the palm offers to open the door', palmHint, 18000);
  await page.waitForFunction(() => !raxDebug().walkingToPoint);
  await snap('stone');
  // Walked into shut, the wall is a wall.
  assert.ok(!doorOpen(pool.jungleDoor, pool.tick));
  await page.keyboard.press('KeyF');
  await until('the stones part', () => doorOpen(pool.jungleDoor, pool.tick));
  await page.waitForFunction(() => /^(Walk|Swim) into the Jungle \([1-8]s\)/.test(rax.state().notice));
  await delay(900);
  assert.ok(await palmHint(), 'the walk-in countdown stays by the open door');
  await snap('open');
  await page.keyboard.down('KeyW'); // (on its own feet, or swimming, into the wall)
  // (The pool fills and drains, and its water carries a swimmer: set the body before the door again, and push again if it has shut, until it is through.)
  for (let tries = 0; tries < 5 && !body(JUNGLE_ROOM); tries++) {
    for (let k = 0; k < 40 && !body(JUNGLE_ROOM); k++) await delay(100);
    if (!body(JUNGLE_ROOM) && body(STAGE)) {
      await page.keyboard.up('KeyW'); await before();
      if (!doorOpen(pool.jungleDoor, pool.tick)) { await page.keyboard.press('KeyF'); await delay(300); }
      await page.keyboard.down('KeyW');
    }
  }
  await until('through the wall, in the jungle', () => !!body(JUNGLE_ROOM));
  await page.keyboard.up('KeyW');
  assert.match(new URL(page.url()).pathname, /jungle/);
  const match = app.rooms.get(JUNGLE_ROOM).match;
  assert.equal(match.mission.name, 'jungle');
  await delay(1200);
  await look(0);
  await delay(400);
  await snap('arrived');
  assert.equal(await palmHint(), false, 'the bank prompt stays in Origin');
  await stand(JUNGLE_ROOM, { x: JUNGLE_GUNS[1].x, z: JUNGLE_GUNS[1].z, yaw: 0 });
  await until('a gun in hand', () => match.held(body(JUNGLE_ROOM).seat) != null);
  await delay(6000);
  assert.equal(match.wave, 0, 'nothing comes short of the first gate');
  await stand(JUNGLE_ROOM, { x: 0, z: JUNGLE.mission.gates[0] + 1 });
  await until('the first stretch wakes', () => match.wave === 1 && match.heads.length > 0, 15000);
  await delay(1500);
  await snap('first-wave');
  // The rest of it as a marksman would have it: every stretch cleared and the idol fallen.
  Object.assign(match, { heads: [], zombies: [], headsOwed: 0, headQueue: [], bossOwed: null, wave: JUNGLE.mission.waves });
  await until('cleared', () => match.missionDone !== null);
  await stand(JUNGLE_ROOM, { x: JUNGLE_HOLE.x, z: JUNGLE_HOLE.z - 4 });
  await look(0);
  await delay(600);
  await snap('hole');
  await page.keyboard.down('KeyW'); // (north, down the hole)
  await until('home', () => !!body(STAGE), 15000);
  await page.keyboard.up('KeyW');
  await until('out of the wall, before the door', () => { const b = body(STAGE); return b && !b.skyEntry && Math.hypot(b.x - out.x, b.z - out.z) < 2.5; }, 15000);
  assert.ok(doorOpen(pool.jungleDoor, pool.tick), 'and the stones stand apart behind');
  await delay(700);
  await look(toStone);
  await delay(300);
  await snap('popped');
  await until('the stones shut', () => !doorOpen(pool.jungleDoor, pool.tick), 8000);
  await delay(800);
  assert.ok(body(STAGE) && !body(JUNGLE_ROOM), 'home, and not gone back in');
  assert.ok(!inWallDoor(body(STAGE)));
  await snap('shut');
  assert.deepEqual(errors, []);
  console.log('ok: stone → door → jungle → first gate → cleared → hole → out of the wall');
} finally {
  await browser?.close();
  await app.close?.();
  app.server.close();
  await rm(stateDir, { recursive: true, force: true });
}
