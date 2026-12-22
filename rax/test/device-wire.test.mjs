// 🛸 The device on the wire (net.mjs devicePose, server.mjs tellDevices; 2026-12-06, @jeffrey: "going into third
// person releases the drone" / "if you shoot another players drone / destroy it can it knock you back to 1st person"):
// a seated body's device is told to the others where the room keeps it, a round from another body breaks it, and it
// is not out again until it has rebuilt.
import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, surfaceHit } from '../world.mjs';
import { outsideView, deviceTarget } from '../device.mjs';
import { devicePose, deviceStop, deviceBox, DEVICE_LEASH, DEVICE_REBUILD_MS, DEVICE_GAP } from '../net.mjs';

test('a place told is held to the leash from the head, and a number that is not one is refused', () => {
  const head = { x: 1, y: 1.6, z: 2 };
  assert.deepEqual(devicePose({ x: 1, y: 3.6, z: -4, yaw: 370, pitch: -120 }, head), { x: 1, y: 3.6, z: -4, yaw: 10, pitch: -90 });
  const far = devicePose({ x: 1, y: 1.6, z: 502, yaw: 0, pitch: 0 }, head);
  assert.ok(Math.abs(Math.hypot(far.x - head.x, far.y - head.y, far.z - head.z) - DEVICE_LEASH) < 0.01, 'brought in along its line');
  assert.equal(far.x, 1);
  for (const bad of [{ x: NaN, y: 1, z: 1, yaw: 0, pitch: 0 }, { x: 1, y: Infinity, z: 1, yaw: 0, pitch: 0 }, { x: 1, y: 1, z: 1, yaw: 'a', pitch: 0 }, null])
    assert.equal(devicePose(bad, head), null);
  assert.equal(devicePose({ x: 1, y: 1, z: 1, yaw: 0, pitch: 0 }, null), null, 'no body, no device');
});

test('it stops short of the first solid between its body\'s head and the place told', () => {
  const wall = { xMin: -5, xMax: 5, yMin: 0, yMax: 6, zMin: -3.2, zMax: -3 };
  const meet = (from, dir, max) => surfaceHit(from, dir, max, [], 0, 100, null, null, [wall])?.t ?? Infinity;
  const head = { x: 0, y: 1.6, z: 0 };
  const open = deviceStop(head, { x: 0, y: 2.4, z: 2.5, yaw: 0, pitch: 0 }, meet);
  assert.deepEqual([open.x, open.y, open.z, open.stopped], [0, 2.4, 2.5, undefined], 'nothing between: where it was told');
  const behind = deviceStop(head, { x: 0, y: 1.6, z: -6, yaw: 0, pitch: 0 }, meet);
  assert.ok(Math.abs(behind.z - (-3 + DEVICE_GAP)) < 0.011 && behind.stopped, `on the near side of the wall (${behind.z})`);
  const box = deviceBox(behind);
  assert.ok(box.zMin > wall.zMax, 'and what a round meets is clear of it');
  const close = deviceStop({ x: 0, y: 1.6, z: -2.8 }, { x: 0, y: 1.6, z: -6, yaw: 0, pitch: 0 }, meet);
  assert.ok(close.z < -2.8 && close.z > -3, 'against the wall it is between the head and the wall, in neither');
  const floor = deviceStop(head, { x: 0, y: -3, z: 2, yaw: 0, pitch: 0 }, meet);
  assert.ok(floor.y > 0, 'nor under the ground');
});

const serve = async (t) => {
  const app = createRaxServer({ guests: true });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  t.after(() => app.close());
  const join = async () => {
    const ws = new WebSocket(`ws://127.0.0.1:${app.server.address().port}/play?room=test&protocol=${PROTOCOL}`);
    const c = { ws, seat: -1, lists: [], downed: [], say: (m) => ws.send(JSON.stringify(m)) };
    ws.on('message', (raw) => {
      let m; try { m = JSON.parse(raw); } catch { return; }
      if (m.type === 'welcome' || m.type === 'role') c.seat = m.seat;
      if (m.type === 'devices') c.lists.push(m.list);
      for (const e of m.events || []) if (e.type === 'downed' && Number.isInteger(e.device) && !c.downed.some((o) => o.id === e.id)) c.downed.push(e);
    });
    ws.on('error', () => {});
    t.after(() => ws.terminate());
    await wait(() => c.seat >= 0);
    return c;
  };
  return { app, join, room: () => app.rooms.get('test') };
};
const wait = async (test, ms = 3000) => {
  for (const end = Date.now() + ms; Date.now() < end; await delay(15)) if (test()) return;
  assert.fail('waited too long');
};

test('a seated body\'s device is told to the others and not to itself, and is no drone', async (t) => {
  const { join, room } = await serve(t);
  const a = await join(), b = await join();
  const body = () => room().match.seats[a.seat].player, member = () => [...room().sessions.values()].find((m) => m.seat === a.seat);
  await wait(() => body()?.alive);
  const at = () => ({ x: body().x, y: body().y + 0.8, z: body().z - 2.5 });
  a.say({ type: 'device', ...at(), yaw: 12, pitch: -10 });
  await wait(() => b.lists.at(-1)?.length === 1);
  const [who, x, y, z, yaw, pitch] = b.lists.at(-1)[0];
  assert.equal(who, a.seat);
  assert.ok(Math.hypot(x - at().x, y - at().y, z - at().z) < 0.5, 'where it was said, or just short of a wall');
  assert.deepEqual([yaw, pitch], [12, -10]);
  await delay(200);
  assert.ok(a.lists.every((l) => !l.some((d) => d[0] === a.seat)), 'its own page is never told of it');
  assert.deepEqual(room().match.watchers, [], 'it is not among the drones');
  assert.deepEqual(room().match.devices.map((d) => d.seat), [a.seat]);
  // Someone looking on may not say it; only a body.
  const kept = { ...member().device };
  await delay(80);
  a.say({ type: 'device', x: NaN, y: 2, z: 0, yaw: 0, pitch: 0 });
  a.say({ type: 'device', x: null, y: 2, z: 0, yaw: 0, pitch: 0 });
  await delay(120);
  assert.deepEqual({ ...member().device, at: 0 }, { ...kept, at: 0 }, 'a number that is not one changes nothing');
  a.say({ type: 'device', x: body().x + 900, y: body().y, z: body().z, yaw: 0, pitch: 0 });
  await wait(() => member().device.at !== kept.at);
  assert.ok(Math.hypot(member().device.x - body().x, member().device.y - body().y, member().device.z - body().z) <= DEVICE_LEASH + 0.01, 'out of its leash it is brought in');
  // Faster than it may be said, the second is not heard.
  await delay(80);
  a.say({ type: 'device', ...at(), yaw: 1, pitch: 0 }); a.say({ type: 'device', ...at(), yaw: 99, pitch: 0 });
  await wait(() => member().device.yaw === 1);
  await delay(30);
  assert.equal(member().device.yaw, 1);
  // Docked, it is gone from the room; and gone with its page.
  a.say({ type: 'device', out: false });
  await wait(() => b.lists.at(-1)?.length === 0);
  assert.deepEqual(room().match.devices, []);
  await delay(80);
  a.say({ type: 'device', ...at(), yaw: 0, pitch: 0 });
  await wait(() => b.lists.at(-1)?.length === 1);
  a.ws.terminate();
  await wait(() => b.lists.at(-1)?.length === 0);
});

test('a guest POVkite is visible to others and a shot passes right through it', async t => {
  const { join, room } = await serve(t);
  const a = await join(), b = await join();
  const { match, sessions } = room();
  const owner = [...sessions.values()].find(m => m.seat === a.seat);
  const seat = match.seats[a.seat];
  await wait(() => seat.player?.alive);
  seat.trial = true;
  const { x, y, z } = seat.player;
  const pose = { type:'device', x, y:y+3, z, yaw:12, pitch:-15 };
  const kite = { ...pose, kite:true };
  const seen = () => b.lists.at(-1)?.find(row => row[0] === a.seat);
  const shoot = d => match.railShot({ x:d.x-4, y:d.y, z:d.z }, { x:1, y:0, z:0 }, b.seat, null);
  a.say(kite);
  await wait(() => seen()?.[6] === 1);
  const d = owner.device;
  assert.deepEqual(seen(), [a.seat, d.x, d.y, d.z, 12, -15, 1]);
  assert.ok(a.lists.every(list => list.length === 0));
  assert.deepEqual(match.watchers, []);
  assert.deepEqual(match.devices, []);
  assert.ok(shoot(d).x > d.x + .3);
  await delay(100);
  assert.equal(owner.device, d);
  assert.ok(!owner.deviceDownUntil);
  assert.deepEqual(a.downed, []);
  assert.deepEqual(b.downed, []);
  a.say({ type:'device', out:false });
  await wait(() => !seen());
  assert.equal(owner.device, null);

  // A wrist pickup cancels an outstanding kite report. The new wrist
  // remains shootable even if its owner sends the kite flag.
  a.say(kite);
  await wait(() => seen()?.[6] === 1);
  seat.trial = false;
  await wait(() => !seen());
  assert.deepEqual(match.devices, []);
  a.say(pose);
  await wait(() => seen()?.length === 6 && match.devices.length === 1);
  await delay(90);
  a.say({ ...kite, yaw:67 });
  await delay(100);
  assert.equal(seen()[4], 12);
  assert.equal(match.devices.length, 1);
  shoot(owner.device);
  await wait(() => b.downed.length === 1);
  assert.ok(owner.deviceDownUntil > Date.now());
  match.wristMode = 'off';
  a.say(kite);
  await wait(() => seen()?.[6] === 1);
  assert.deepEqual(match.devices, []);
  owner.device.at -= 2000;
  await wait(() => !seen());
});

test('another body\'s round breaks it: its body is told, and it is not out again until it has rebuilt', async (t) => {
  const { join, room } = await serve(t);
  const a = await join(), b = await join();
  const match = () => room().match, body = () => match().seats[a.seat].player, member = () => [...room().sessions.values()].find((m) => m.seat === a.seat);
  await wait(() => body()?.alive);
  const up = () => ({ x: body().x, y: body().y + 3, z: body().z }); // (over its head: a round along it meets no body)
  const fire = (owner) => { const d = match().devices[0] || member().device || up(); return match().railShot({ x: d.x - 4, y: d.y, z: d.z }, { x: 1, y: 0, z: 0 }, owner, null); };
  // Docked, there is nothing to hit.
  fire(b.seat);
  await delay(150);
  assert.deepEqual(b.downed, []);
  a.say({ type: 'device', ...up(), yaw: 0, pitch: 0 });
  await wait(() => match().devices.length === 1);
  // Its own body's round goes through it.
  fire(a.seat);
  await delay(150);
  assert.equal(match().devices.length, 1, 'nobody shoots their own camera down');
  assert.deepEqual(a.downed, []);
  // Another's does not.
  fire(b.seat);
  await wait(() => a.downed.length === 1 && b.downed.length === 1);
  assert.equal(a.downed[0].device, a.seat, 'its body is told whose it was');
  assert.equal(a.downed[0].attacker, b.seat);
  assert.deepEqual(match().devices, []);
  assert.equal(member().device, null);
  assert.ok(member().deviceDownUntil - Date.now() > DEVICE_REBUILD_MS - 1000);
  assert.deepEqual(match().seats.filter(Boolean).map((s) => [s.kills || 0, s.deaths || 0]), [[0, 0], [0, 0]], 'no score is kept of it');
  // It cannot be let out again before it has rebuilt.
  a.say({ type: 'device', ...up(), yaw: 0, pitch: 0 });
  await delay(200);
  assert.equal(member().device, null);
  assert.deepEqual(match().devices, []);
  assert.equal(b.lists.at(-1)?.length, 0);
  member().deviceDownUntil = Date.now() - 1; // (six seconds on)
  a.say({ type: 'device', ...up(), yaw: 0, pitch: 0 });
  await wait(() => match().devices.length === 1);
});

test('the view is from outside only while the device is out: on foot and on a board alike', () => {
  // (Mounted is not asked: a board forces nothing. `chosen` is the device let out.)
  assert.equal(outsideView({ chosen: false }), false, 'mounted or on foot, docked: the body\'s own eye');
  assert.equal(outsideView({ chosen: true }), true, 'out: from behind');
  assert.equal(outsideView({ chosen: true, down: true }), false, 'shot down: its own eye, whatever was asked');
  assert.equal(deviceTarget({ third: outsideView({ chosen: true, down: true }) }), 0, 'and it cannot be let out while it rebuilds');
  for (const kept of ['dead', 'sit', 'fixed']) assert.equal(outsideView({ down: true, [kept]: true }), true, `${kept} stays outside with no device`);
});
test('getting on a board no longer puts the camera behind it', async () => {
  const { readFile } = await import('node:fs/promises');
  const client = await readFile(new URL('../client.mjs', import.meta.url), 'utf8');
  assert.ok(!/third: !xr && \(third \|\| player\?\.monowheel/.test(client), 'a board is not a reason for the outside view');
  assert.match(client, /const outside = !xr && outsideView\(\{ chosen: third, down:/); // (named, so the foot spin can ask it too: spin.mjs)
  assert.match(client, /\n    third: outside,/);
  assert.ok(!/if \(player\.monowheel && !before\.monowheel\) \{\s*third = true/.test(client), 'mounting does not choose it either');
});
