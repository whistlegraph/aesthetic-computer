// 🤖 The lab (world.mjs LAB, BOTS.md): the penthouse under the round roof. Its builders (LAB_BUILDERS) build on its bays while the rest of
// the origin stays shut to building; anyone else is told so. Its owned bikes are only for their owners. The lab is under the plain roof the
// server runs, so these run in a child without NODE_TEST_CONTEXT, as map.test.mjs does for the plain roof.
import test from 'node:test';
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';

const run = (code) => {
  const env = { ...process.env };
  delete env.NODE_TEST_CONTEXT; delete env.RAX_FULL_ROOF; delete env.RAX_ORIGIN_BUILD;
  return JSON.parse(execFileSync(process.execPath, ['--input-type=module', '-e', code], { env, encoding: 'utf8', timeout: 60000 }).trim().split('\n').at(-1));
};
const here = (file) => JSON.stringify(new URL(`../${file}`, import.meta.url).href);

test('the lab is solid under the plain roof: walked in through the mouth, stopped by its wall, climbed out by its stair', () => {
  const out = run(`
    const w = await import(${here('world.mjs')});
    const fixed = w.roofBoxes(w.STAGE_HALF), F = w.LAB.floor, eye = w.CFG.eyeHeight;
    const go = (p, cmd, n) => { for (let i = 0; i < n; i++) p = w.move(p, { pitch: 0, right: 0, buttons: 0, ...cmd }, [], 0, fixed); return p; };
    const start = (x, z) => ({ ...w.spawn(0), x, y: F + eye, z, vx: 0, vy: 0, vz: 0, onGround: true, yaw: 0 });
    const inside = go(start(0, -15), { yaw: 0, fwd: 1 }, 60), wall = go(inside, { yaw: 0, fwd: 1 }, 400);
    let p = start(Math.sin(w.LAB.stairFrom + 0.05) * 14.95, Math.cos(w.LAB.stairFrom + 0.05) * 14.95);
    const last = w.labStair().at(-1).a1, mid = (w.LAB.stairIn + w.LAB.stairOut) / 2;
    for (let i = 0; i < 600 && Math.atan2(p.x, p.z) > last + 0.02; i++) { const a = Math.atan2(p.x, p.z); p = go(p, { yaw: Math.atan2(-Math.cos(a), Math.sin(a)) * 180 / Math.PI + (mid - Math.hypot(p.x, p.z)) * 20, fwd: 0.6 }, 1); }
    console.log(JSON.stringify({ plain: w.PLAIN_ROOF, inside: [inside.y, inside.z, w.inLab(inside)], wall: Math.hypot(wall.x, wall.z), top: p.y }));`);
  assert.equal(out.plain, true);
  assert.ok(Math.abs(out.inside[0] - (-8.4 + 1.7)) < 0.01 && out.inside[2], 'on the lab floor, in the lab');
  assert.ok(out.wall > 11.5 && out.wall < 12.6, `stopped by the wall (${out.wall})`);
  assert.ok(Math.abs(out.top - 1.7) < 0.05, `the stair comes out level with the roof (${out.top})`);
});

test('a lab builder in the lab gets past the shut origin to a bay; anyone else is refused; owned bikes are for their owners', () => {
  const out = run(`
    const { once } = await import('node:events');
    const { mkdtemp } = await import('node:fs/promises');
    const { tmpdir } = await import('node:os');
    const { join } = await import('node:path');
    const { setTimeout: delay } = await import('node:timers/promises');
    const { default: WebSocket } = await import('ws');
    const { createRaxServer } = await import(${here('server.mjs')});
    const w = await import(${here('world.mjs')});
    const stage = async (handle) => {
      const app = createRaxServer({ oneRoom: true, openBuild: false, stateDir: await mkdtemp(join(tmpdir(), 'rax-lab-')), verifyIdentity: async () => ({ handle, sub: 'acct-' + handle }), listHandles: async () => [handle] });
      await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
      const ws = new WebSocket('ws://127.0.0.1:' + app.server.address().port + '/play?room=' + w.HOME_ROOM + '&protocol=' + w.PROTOCOL + '&account=1&stay=1');
      ws.got = []; ws.on('message', (raw) => { const d = JSON.parse(raw); if (d.type !== 'snapshot') ws.got.push(d); });
      await once(ws, 'open');
      ws.send(JSON.stringify({ type: 'identity' })); ws.send(JSON.stringify({ type: 'account', accessToken: 'valid-test-token' }));
      for (let i = 0; i < 300 && !ws.got.some((d) => d.type === 'whereabouts' || d.type === 'home'); i++) await delay(10);
      return { app, ws };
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
    result.bikes = m.bikes.filter((b) => b.owner).map((b) => [b.id, b.owner, Math.round(b.y * 10) / 10]);
    const seat = m.seats.findIndex(Boolean);
    result.mayBoard = [m.mayBoard(seat, 'dreamdealer'), m.mayBoard(seat, 'jeffrey')];
    for (const s of [dd, ada]) { s.ws.close(); await s.app.close(); }
    console.log(JSON.stringify(result));
    process.exit(0);`);
  assert.match(out.builderInLab || '', /Aesel is offline/, 'the builder, in the lab, is let through (to Aesel, which no test runs)');
  assert.match(out.builderOnRoof || '', /building is off/, 'on the roof the origin is still shut, to the builder too');
  assert.match(out.visitorInLab || '', /building is off/, 'someone else in the lab is refused');
  assert.deepEqual(out.bikes, [['bike-@jeffrey', 'jeffrey', -5.7], ['bike-@dreamdealer', 'dreamdealer', -5.7], ['bike-@oskie', 'oskie', -5.7]]);
  assert.deepEqual(out.mayBoard, [true, false], "only @dreamdealer gets in to @dreamdealer's bike");
});

test('boarding preserves the parked bike pose beneath the roof across authority, prediction and flight', () => {
  const out = run(`
    const { Match } = await import(${here('match.mjs')});
    const w = await import(${here('world.mjs')});
    const { reconcile } = await import(${here('net.mjs')});
    const { boardable } = await import(${here('bike.mjs')});
    const m = new Match();
    m.half = w.STAGE_HALF;
    m.open = ['south'];
    m.setWalls(w.roofBoxes(m.half));
    const seat = m.join();
    m.mayBoard = (_, owner) => owner === 'jeffrey';
    m.parkBikes();
    const b = m.bikes.find(b => b.owner === 'jeffrey');
    const pose = p => [p.x, p.y, p.z, p.yaw];
    const parked = pose(b);
    const p = m.seats[seat].player;
    Object.assign(p, { x: b.x + 1, y: w.LAB.floor + w.CFG.eyeHeight, z: b.z, vx: 4, vy: 2, vz: 3 });
    let seq = 0;
    const cmd = more => ({ seq: ++seq, yaw: 180, pitch: 0, fwd: 0, right: 0, buttons: 0, ...more });
    const step = c => { m.input(seat, [c]); m.step(); return m.seats[seat].player; };
    const c = cmd({ bike: true, yaw: 45, buttons: 1, fwd: 1 });
    const bikes = m.snapshot().bikes;
    const predicted = reconcile(p, [c], 0, [], m.tick, m.walls, false, m.open, m.half, p => boardable(bikes, p)).player;
    step(c);
    const mounted = pose(b);
    for (let i = 0; i < 90; i++) step(cmd({}));
    const idle = pose(b);
    for (let i = 0; i < 120; i++) step(cmd({ buttons: 1 }));
    const ceiling = b.y;
    for (let i = 0; i < 120; i++) step(cmd({ duck: true }));
    const low = b.y;
    for (let i = 0; i < 125; i++) step(cmd({ fwd: 1 }));
    const exit = pose(b);
    for (let i = 0; i < 150; i++) step(cmd({ buttons: 1 }));
    console.log(JSON.stringify({ parked, mounted, predicted: pose(predicted), idle, ceiling, low, exit, sky: b.y, rider: b.rider, seat }));
  `);
  assert.deepEqual(out.mounted, out.parked);
  assert.deepEqual(out.predicted, out.parked);
  assert.deepEqual(out.idle, out.parked);
  assert.ok(Math.abs(out.ceiling + 0.7) < 1e-6, 'the slab stops the cabin from below');
  assert.equal(out.low, out.parked[1]);
  assert.ok(out.exit[2] < -15 && out.exit[1] < 0, `the hangar mouth allows level flight: ${out.exit}`);
  assert.ok(out.sky > 1, 'clear of the rim, the bike can rise above the roof');
  assert.equal(out.rider, out.seat);
});
