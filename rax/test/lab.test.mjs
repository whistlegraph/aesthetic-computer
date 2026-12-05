import test from 'node:test';
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { ObjectStore } from '../object-store.mjs';
import { LAB, LAB_BAYS, STAGE } from '../world.mjs';

// The production round roof is selected outside Node’s test context.
const run = (code) => {
  const env = { ...process.env };
  delete env.NODE_TEST_CONTEXT; delete env.RAX_FULL_ROOF; delete env.RAX_ORIGIN_BUILD;
  return JSON.parse(execFileSync(process.execPath, ['--input-type=module', '-e', code], { env, encoding: 'utf8', timeout: 60000 }).trim().split('\n').at(-1));
};
const here = (file) => JSON.stringify(new URL(`../${file}`, import.meta.url).href);

test('the solid tower blocks the former south entrance and has no hangar stairs or apron', () => {
  const out = run(`
    const w = await import(${here('world.mjs')});
    const fixed = w.roofBoxes(w.STAGE_HALF, w.STAGE);
    let p = { ...w.spawn(0), x: 0, y: w.LAB.floor + w.CFG.eyeHeight, z: -w.LAB.radius - 0.9,
      vx: 0, vy: 0, vz: 8, onGround: false };
    let closest = Infinity;
    for (let i = 0; i < 30; i++) {
      p = w.move(p, { yaw: 0, pitch: 0, fwd: 1, right: 0, buttons: 0 }, [], i, fixed);
      closest = Math.min(closest, Math.hypot(p.x, p.z));
    }
    console.log(JSON.stringify({ plain: w.PLAIN_ROOF, labParts: fixed.filter(b => b.lab),
      radius: w.LAB.radius, clearance: w.CFG.playerRadius, closest }));
  `);
  assert.equal(out.plain, true);
  assert.deepEqual(out.labParts, []);
  assert.ok(Math.abs(out.closest - out.radius - out.clearance) < 1e-6,
    'the player reaches the south facade and stops outside it');
});

test('the sealed origin refuses bay building to former builders and visitors and parks only the practice boards', () => {
  const out = run(`
    const { once } = await import('node:events');
    const { mkdtemp, rm } = await import('node:fs/promises');
    const { tmpdir } = await import('node:os');
    const { join } = await import('node:path');
    const { setTimeout: delay } = await import('node:timers/promises');
    const { default: WebSocket } = await import('ws');
    const { createRaxServer } = await import(${here('server.mjs')});
    const w = await import(${here('world.mjs')});
    const stage = async (handle) => {
      const stateDir = await mkdtemp(join(tmpdir(), 'rax-lab-'));
      const app = createRaxServer({ oneRoom: true, openBuild: false, stateDir, verifyIdentity: async () => ({ handle, sub: 'acct-' + handle }), listHandles: async () => [handle] });
      await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
      const ws = new WebSocket('ws://127.0.0.1:' + app.server.address().port + '/play?room=' + w.HOME_ROOM + '&protocol=' + w.PROTOCOL + '&account=1&stay=1');
      ws.got = []; ws.on('message', (raw) => { const d = JSON.parse(raw); if (d.type !== 'snapshot') ws.got.push(d); });
      await once(ws, 'open');
      ws.send(JSON.stringify({ type: 'identity' })); ws.send(JSON.stringify({ type: 'account', accessToken: 'valid-test-token' }));
      for (let i = 0; i < 300 && !ws.got.some((d) => d.type === 'whereabouts' || d.type === 'home'); i++) await delay(10);
      return { app, ws, stateDir };
    };
    const ask = async ({ app, ws }, inLab) => {
      const room = app.rooms.get(w.HOME_ROOM);
      for (let i = 0; i < 300 && !room.match.seats.find(Boolean); i++) await delay(10);
      Object.assign(room.match.seats.find(Boolean).player, inLab ? { x: 2.5, y: w.LAB.floor + w.CFG.eyeHeight, z: 0, onGround: true } : { x: 0, y: w.CFG.eyeHeight, z: 0, onGround: true });
      ws.got.length = 0;
      ws.send(JSON.stringify({ type: 'prompt', prompt: 'a small mecha', bay: 2 }));
      for (let i = 0; i < 300 && !ws.got.some((d) => d.type === 'build-result'); i++) await delay(10);
      return ws.got.find((d) => d.type === 'build-result')?.error || null;
    };
    const dd = await stage('dreamdealer'), ada = await stage('ada');
    const result = { builderInLab: await ask(dd, true), builderOnRoof: await ask(dd, false), visitorInLab: await ask(ada, true) };
    const m = dd.app.rooms.get(w.HOME_ROOM).match;
    m.parkBikes();
    result.bikes = m.bikes.map(b => b.id);
    for (const s of [dd, ada]) { s.ws.close(); await s.app.close(); await rm(s.stateDir, { recursive: true, force: true }); }
    console.log(JSON.stringify(result));
    process.exit(0);`);
  for (const reason of [out.builderInLab, out.builderOnRoof, out.visitorInLab])
    assert.match(reason || '', /building is off in the origin/);
  assert.deepEqual(out.bikes, ['monowheel-1', 'monowheel-2', 'skateboard-1']);
});

test('persisted bay builds survive reload but stay out of the active origin', async (t) => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-sealed-bays-'));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const build = (id, bay, y) => ({ id, owner: 'builder', x: bay.x, z: bay.z,
    ...(y !== undefined ? { y } : {}), versions: [{ version: 1, prompt: 'a bench', geometry: { name: 'Bench' } }] });
  const retired = LAB_BAYS.map(bay => build('bay-' + bay.k, bay, LAB.floor));
  const rooftop = [build('roof-explicit', LAB_BAYS[0], 0), build('roof-legacy', LAB_BAYS[1])];
  const away = build('other-room', LAB_BAYS[2], LAB.floor);
  const store = new ObjectStore(dir);
  await store.load();
  await store.transact(data => {
    data.rooms[STAGE] = [...retired, ...rooftop];
    data.rooms.studio = [away];
  });
  const reloaded = new ObjectStore(dir);
  await reloaded.load();
  const ids = objects => objects.map(o => o.id);
  for (const original of retired) {
    const record = reloaded.data.rooms[STAGE].find(o => o.id === original.id);
    assert.equal(record.y, original.y);
    assert.deepEqual(record.versions, original.versions);
  }
  assert.deepEqual(ids(reloaded.stored(STAGE)), ids([...retired, ...rooftop]));
  assert.deepEqual(ids(reloaded.objects(STAGE).filter(o => o.owner === 'builder')), ids(rooftop));
  assert.deepEqual(ids(reloaded.objects('studio')), [away.id]);
});
