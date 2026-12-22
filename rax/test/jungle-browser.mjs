// node rax/test/jungle-browser.mjs
// Open the palm door, lose a run to a bite, then follow the gold all the way home.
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
import { JUNGLE_ROOM, JUNGLE_HOLE, JUNGLE_COINS, JUNGLE_DENS } from '../jungle.mjs';
import { JUNGLE_STONE, popOut, doorOpen, inWallDoor } from '../jungle-door.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-jungle-'));
const app = createRaxServer({ stateDir, defaultBowlMode:'open', guests: true, listHandles: async () => ['jeffrey'], verifyIdentity: async (handle) => ({ handle, sub: 'test:' + handle }) });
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
  const noCabin = async () => assert.ok(await page.evaluate(
    () => !window.rax.state().nearby.some(t => t.code === 'te7' || String(t.id).startsWith('bike-'))
  ), 'the retired cabin bike is absent');
  await until('down out of the sky, on the court or in the water', () => { const b = body(STAGE); return !b.skyEntry && (b.onGround || b.swimming); }, 30000);
  const look = (yaw) => page.evaluate((yaw) => window.rax.look({ yaw, pitch: 0 }), yaw);
  const out = popOut(), pool = { get jungleDoor() { return app.rooms.get(STAGE).match.jungleDoor; }, get tick() { return app.rooms.get(STAGE).match.tick; } }; // (the room is made again when a body comes back to it)
  const toStone = Math.atan2(JUNGLE_STONE.x, JUNGLE_STONE.z) * 180 / Math.PI;
  const before = async () => { await stand(STAGE, { x: out.x, z: out.z }); await look(toStone); await delay(400); };
  await until('the palm offers to open the door', palmHint, 18000);
  await page.waitForFunction(() => !raxDebug().walkingToPoint);
  await snap('stone');
  assert.ok(!app.rooms.get(STAGE).match.bikes.some(b => b.id.startsWith('bike-')));
  await noCabin();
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
  await until('browser follows the crossing',()=>page.evaluate(room=>window.rax.state().room===room,JUNGLE_ROOM));
  assert.match(new URL(page.url()).pathname, /jungle/);
  const match = app.rooms.get(JUNGLE_ROOM).match;
  const runner = match.seats.find(Boolean);
  assert.deepEqual(match.bikes, []);
  assert.equal(match.held(runner.player.seat)?.scatter,true);
  await until('the trail is visible',()=>page.evaluate(()=>window.rax.state().jungle?.gold===0));
  await noCabin();
  await look(0);
  await delay(600);
  await snap('arrived');
  assert.equal(await palmHint(), false, 'the bank prompt stays in Origin');
  // No shots. One tiger bite ends the run and the server moves the socket.
  await page.keyboard.down('KeyW');
  await until('first gold',()=>runner.run.gold>0);
  await until('one fatal bite',()=>!!runner.run.bitten);
  await page.keyboard.up('KeyW');
  assert.equal(runner.run.bitten,'tiger');
  assert.equal(runner.player.health,0);
  assert.equal(runner.run.opened,0);
  await until('returned alive to the bowl',()=>body(STAGE)?.alive && !body(JUNGLE_ROOM));
  await until('browser follows the forced return',()=>page.evaluate(room=>window.rax.state().room===room,STAGE));
  await delay(400);
  await snap('bite');
  await noCabin();
  assert.ok(!app.rooms.get(STAGE).match.seats.find(Boolean).medallion);

  // Play the second attempt solely through the same look, move and fire
  // controls as a player. Choose each turn from the coins the eye reports.
  await page.goto(base+'/~jungle'+(gl ? '?gl=1&fovea=0' : ''));
  await until('a fresh run',()=>body(JUNGLE_ROOM)?.alive && !body(STAGE));
  const next = app.rooms.get(JUNGLE_ROOM).match.seats.find(Boolean);
  await page.waitForFunction(()=>window.rax?.state()?.jungle?.gold===0);
  await delay(700);
  await page.evaluate(()=>{
    const api=window.rax, shot=new Set();
    function play() {
      const {you:p,nearby,jungle}=api.state();
      if (!jungle || jungle.bitten || jungle.opened) {
        api.stop();
        api.look({yaw:0,pitch:-1});
        return;
      }
      const cat=nearby.find(t=>t.kind==='cat' && t.z>p.z && t.distance<17);
      const path=nearby.find(t=>t.kind==='coin' && t.z>p.z+1.35) || nearby.find(t=>t.kind==='chest');
      const yaw=cat ? Math.atan2(cat.x-p.x,cat.z-p.z) : 0;
      const pitch=cat ? Math.atan2(cat.y-p.y,cat.distance)*180/Math.PI : -5;
      const steer=Math.atan2(path.x-p.x,path.z-p.z);
      api.look({yaw:yaw*180/Math.PI,pitch});
      const pace=p.z>57 ? .33 : .75;
      api.move({fwd:Math.cos(steer-yaw)*pace,right:-Math.sin(steer-yaw)*pace,seconds:.35});
      if (cat && cat.distance<12 && !shot.has(cat.id)) {
        shot.add(cat.id);
        api.use();
      }
      requestAnimationFrame(play);
    }
    requestAnimationFrame(play);
  });
  const finished = () => next.run.bitten || next.run.opened;
  await until('the hunt',()=>next.run.gold>=5 || finished());
  await snap('tiger');
  await until('the second bend',()=>next.run.gold>=14 || finished());
  await snap('panther');
  await until('the ruin',()=>next.run.gold>=59 || finished(),40000);
  await snap('chest');
  await until('the last stretch',finished);
  assert.ok(!next.run.bitten,'caught by a '+next.run.bitten);
  assert.equal(next.run.gold,JUNGLE_COINS.length);
  assert.equal(next.kills,JUNGLE_DENS.length);
  assert.equal(next.medallion,true);
  await until('the medallion is worn',()=>page.evaluate(()=>window.rax.state().you.medallion));
  await delay(1300);
  await snap('treasure');
  // Step round the chest to the exit. All the way home on foot.
  const go = (x,z) => page.evaluate(to=>window.rax.walkTo(to,{within:.6,seconds:4}),{x,z});
  assert.ok((await go(2,61.6)).ok);
  assert.ok((await go(2,66)).ok);
  await look(0);
  await snap('hole');
  await page.evaluate(to=>{ window.rax.walkTo(to,{within:.55}); },JUNGLE_HOLE);
  await until('home', () => !!body(STAGE), 15000);
  await until('out of the wall, before the door', () => { const b = body(STAGE); return b && !b.skyEntry && Math.hypot(b.x - out.x, b.z - out.z) < 2.5; }, 15000);
  assert.ok(doorOpen(pool.jungleDoor, pool.tick), 'and the stones stand apart behind');
  await page.waitForFunction(room=>{ const s=window.rax?.state(); return s?.room===room && s.you.medallion; },STAGE);
  assert.ok(!app.rooms.get(STAGE).match.held(body(STAGE).seat));
  await delay(700);
  await look(toStone);
  await delay(300);
  await snap('popped');
  await noCabin();
  await until('the stones shut', () => !doorOpen(pool.jungleDoor, pool.tick), 8000);
  await delay(800);
  assert.ok(body(STAGE) && !body(JUNGLE_ROOM), 'home, and not gone back in');
  assert.ok(!inWallDoor(body(STAGE)));
  await snap('shut');
  await page.reload();
  await page.waitForFunction(()=>window.rax?.state()?.you?.medallion);
  assert.deepEqual(errors, []);
  console.log('ok: palm stone → jungle → bite → bowl → 60 coins → chest → medallion → bowl → reconnect');
} finally {
  await browser?.close();
  await app.close?.();
  app.server.close();
  await rm(stateDir, { recursive: true, force: true });
}
