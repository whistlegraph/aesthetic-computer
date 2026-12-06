import assert from 'node:assert/strict';
import test from 'node:test';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { ObjectStore } from '../object-store.mjs';
import { cityBoxes, droneSolidHit, slabOf, WORLD } from '../world.mjs';
import { createFrameChart } from '../../system/public/aesthetic.computer/lib/frame-chart.mjs';
import { peerWarpPose, PeerWarpHint } from '../freecam.mjs';
import { Match } from '../match.mjs';

test('remembered TV survives a server restart, is device-bound, and can be forgotten', async () => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-remember-'));
  try {
    const first = new ObjectStore(dir);
    const tv = await first.identity();
    const account = { sub: 'fixture-only', handle: 'tester' };
    const token = await first.rememberTV(tv.owner, account);
    const again = new ObjectStore(dir);
    await again.load();
    assert.deepEqual(again.rememberedTV(tv.owner, token), account);
    assert.equal(again.rememberedTV('another-screen', token), null);
    assert.equal(again.rememberedTV(tv.owner, tv.token), null);
    const replacement = await again.rememberTV(tv.owner, account);
    assert.equal(again.rememberedTV(tv.owner, token), null);
    const g = again.data.tvGrants[tv.owner]; g.until = 0;
    assert.equal(again.rememberedTV(tv.owner, replacement), null);
    await again.forgetTV(tv.owner, replacement);
    assert.equal(again.data.tvGrants[tv.owner], undefined);
  } finally { await rm(dir, { recursive: true }); }
});

test('an airborne drone meets the building facade below the roof', () => {
  const buildings = cityBoxes(WORLD), wall = buildings[0], y = (wall.yMin + wall.yMax)/2;
  const hit = droneSolidHit({ x: wall.xMin-2,y,z:0 }, { x:wall.xMin+1,y,z:0 }, buildings);
  assert.ok(hit && Math.abs(hit.x-(wall.xMin-0.4)) < 1e-6);
  const cylinder = { ...slabOf(3), round:3, yMin:-2, yMax:0 };
  assert.equal(droneSolidHit({x:3,y:2,z:3},{x:3,y:-3,z:3},[cylinder]), null);
  assert.ok(droneSolidHit({x:0,y:2,z:0},{x:0,y:-3,z:0},[cylinder]));
});

test('mini frame chart uses render intervals and retains a missed frame', () => {
  const chart = createFrameChart(), cols = [];
  for (let i=0;i<=60;i++) chart.sample(i*1000/60);
  assert.equal(chart.fps,60);
  chart.sample(1050); chart.spark(14, (x,ms) => cols.push(ms));
  assert.equal(cols.length,14);
  assert.equal(cols.at(-1),50);
  chart.reset(); assert.equal(chart.fps,0);
});

test('a nearby locked head keeps muzzle convergence through a turn, while a distant lock needs facing', () => {
  const match = new Match(), p={x:0,y:1.7,z:0}, f={x:0,y:0,z:1}, m={x:0.3,y:1.1,z:0.6};
  match.heads.push({ id:10,x:0.75,y:2,z:4 });
  const ray=match.lockAim('head:10',p,f,m);
  assert.ok(ray.x>0 && ray.y>0);
  assert.deepEqual(match.lockAim('head:10',p,{...f,z:-1},m),ray);
  match.heads[0].z = 20;
  assert.equal(match.lockAim('head:10',p,{...f,z:-1},m),null);
  assert.ok(match.lockAim('head:10',p,f,m)?.z > 0);
  assert.equal(match.lockAim('head:999',p,f,m),null);
  assert.deepEqual(match.aimFrom(p,f,m),f);
});

test('peer warp shares the pilot’s heading and chooses clear air behind or beside it', () => {
  const peer = Object.freeze({ x: 0, y: 5, z: 2, yaw: 90, pitch: 18 });
  const behind = peerWarpPose(peer, []);
  assert.ok(Math.abs(behind.x + 1.6) < 1e-6);
  assert.equal(behind.y, peer.y);
  assert.equal(behind.yaw, peer.yaw);
  assert.equal(behind.pitch, peer.pitch);
  const wall = { xMin: -2, xMax: -1, yMin: 3, yMax: 7, zMin: 0.5, zMax: 3.5 };
  const beside = peerWarpPose(peer, [wall]);
  assert.ok(beside.x > wall.xMax + .35);
  assert.ok(Math.hypot(beside.x, beside.z - peer.z) >= 1.59);
  assert.equal(peerWarpPose(peer, [{ xMin: -2, xMax: 2, yMin: 3, yMax: 7, zMin: 0, zMax: 4 }]), null);
});

test('a peer warp hint settles, rides out aim jitter and releases a stale peer immediately', () => {
  const hint = new PeerWarpHint();
  const tick = (ms, aimed = 'eye:a', eligible = true) => hint.update(aimed, eligible, ms);
  tick(0); tick(65); tick(70, null);
  assert.equal(hint.id, null, 'a passing glance leaves no hint');
  tick(100); tick(190); tick(265);
  assert.equal(hint.amount, .5);
  tick(340); tick(500, null); tick(510); tick(740, null);
  assert.equal(hint.amount, 1, 'brief misses keep the same peer and brightness');
  tick(850, null);
  assert.equal(hint.amount, .5);
  tick(950, null);
  assert.equal(hint.id, null);
  tick(1050); tick(1300); tick(1310, null, false);
  assert.equal(hint.id, null, 'leaving the room or warp range clears the offer');
  tick(1400); tick(1650); tick(1660, 'eye:b');
  assert.equal(hint.amount, 0, 'a different peer gets its own acquisition');
});
