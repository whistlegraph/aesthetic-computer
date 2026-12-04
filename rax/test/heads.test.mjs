import test from 'node:test';
import assert from 'node:assert/strict';
import { Match, HEAD } from '../match.mjs';
import { HZ } from '../world.mjs';
import { rackFor } from '../armory.mjs';

// Reconstruct the retired wave scheme's revolving center slot.
function waveRack() {
  const guns = rackFor('origin');
  return guns.map(gun => ({ ...gun, x: 0, z: 0, shelf: 0, twin: guns.filter(other => other !== gun).map(other => other.id) }));
}

const stage = () => {
  const m = new Match(), seat = m.join();
  m.waves = true; m.random = () => 0.25;
  m.setObjects(waveRack());
  Object.assign(m.seats[seat].player, { x: 0, z: 0 }); // (on the gun)
  return { m, seat };
};

function firstHead(match) {
  for (let k = 0; k < 4 * HZ && !match.heads.length; k++) match.step();
  assert.ok(match.heads.length, 'a head has arrived');
}

test('the retired wave slot is one of four weapons, one at a time, dealt again each time it comes back', () => {
  const guns = waveRack(), kind = (it) => (it.rail ? 'railgun' : it.scatter ? 'shotgun' : it.auto ? 'smg' : 'pistol');
  assert.deepEqual(guns.map((g) => [g.x, g.z, g.item, kind(g)]), [[0, 0, 'shoot', 'pistol'], [0, 0, 'shoot', 'smg'], [0, 0, 'shoot', 'shotgun'], [0, 0, 'shoot', 'railgun']]);
  const out = (m) => [...m.items.values()].filter((it) => !it.awayUntil);
  for (const [roll, first, next, then] of [[0.1, 'pistol', 0.35, 'smg'], [0.35, 'smg', 0.6, 'shotgun'], [0.6, 'shotgun', 0.9, 'railgun'], [0.9, 'railgun', 0.1, 'pistol']]) {
    const m = new Match(), seat = m.join();
    m.random = () => roll; m.setObjects(guns);
    assert.deepEqual(out(m).map(kind), [first], 'one lies there');
    Object.assign(m.seats[seat].player, { x: 0, z: 0 });
    for (let k = 0; k < HZ; k++) m.step();
    assert.equal(kind(m.held(seat)), first, 'and it is the one taken up');
    // Emptied and dropped, it breaks, and another may come back in its place.
    const it = m.held(seat);
    m.random = () => next;
    Object.assign(it, { holder: -1, spent: true, x: 6, y: 0, z: 6 });
    Object.assign(m.seats[seat].player, { x: 8, z: 8 });
    for (let k = 0; k < HZ * 5; k++) m.step();
    assert.deepEqual(out(m).map((i) => [kind(i), i.x, i.y, i.z]), [[then, 0, 0, 0]], 'another, back on the slot');
  }
});

test('a shotgun throws a spread of shot at one pull, has six shells and is slow to be ready again', async () => {
  const { SCATTER, SCATTER_CLIP, SCATTER_SECONDS } = await import('../match.mjs');
  const m = new Match(), seat = m.join();
  m.random = () => 0.9; m.setObjects([{ ...waveRack()[0], scatter: true }]);
  Object.assign(m.seats[seat].player, { x: 0, z: 0 });
  for (let k = 0; k < HZ; k++) m.step();
  const it = m.held(seat);
  assert.ok(it.scatter); assert.equal(it.ammo, SCATTER_CLIP);
  m.nearOpponent = true;
  let n = 0; m.random = () => ((n++ * 0.37) % 1);
  const s = m.seats[seat], pull = () => m.useItem(s, { use: true });
  pull();
  assert.equal(m.bullets.length, SCATTER); assert.equal(it.ammo, SCATTER_CLIP - 1);
  const ways = m.bullets.map((b) => Math.atan2(b.vx, b.vz));
  assert.ok(Math.max(...ways) - Math.min(...ways) > 0.02 && Math.max(...ways) - Math.min(...ways) < 0.16, 'spread, and not wide');
  for (const b of m.bullets) assert.ok(Math.abs(Math.hypot(b.vx, b.vy, b.vz) - 32) < 1e-6);
  pull(); assert.equal(m.bullets.length, SCATTER, 'not ready at once');
  m.tick += Math.round(HZ * SCATTER_SECONDS); pull();
  assert.equal(m.bullets.length, SCATTER * 2);
});

test('no head comes until someone takes the gun up', () => {
  const { m, seat } = stage();
  Object.assign(m.seats[seat].player, { x: 5, z: 5 });
  for (let k = 0; k < HZ * 3; k++) m.step();
  assert.equal(m.heads.length, 0); assert.equal(m.wave, 0);
  Object.assign(m.seats[seat].player, { x: 0, z: 0 });
  while (!m.held(seat) && m.tick < 4 * HZ) m.step();
  assert.ok(m.held(seat), 'the gun is in hand');
  for (let count = 3; count > 0; count--) {
    assert.equal(m.snapshot().waveCount, count);
    assert.equal(m.heads.length, 0);
    for (let k = 0; k < HZ; k++) m.step();
  }
  assert.equal(m.snapshot().waveCount, 0);
  assert.equal(m.wave, 1); assert.ok(m.heads.length >= 1);
  assert.ok(Math.hypot(m.heads[0].x, m.heads[0].z) > m.half, 'it comes from outside the room');
  assert.ok(m.snapshot().heads.length >= 1 && m.snapshot().wave === 1);
  const wave = m.events.find(e => e.type === 'wave');
  assert.deepEqual(wave.lineup, [m.heads[0].kind || 'head', ...m.headQueue]);
  assert.equal(wave.gapTicks, Math.round(HZ * HEAD.gap));
});

test('a head makes for the body, a round ends it, and the next wave is one more', () => {
  const { m, seat } = stage();
  firstHead(m);
  const first = Math.hypot(m.heads[0].x, m.heads[0].z);
  for (let k = 0; k < HZ; k++) m.step();
  assert.ok(Math.hypot(m.heads[0].x, m.heads[0].z) < first, 'nearer');
  const wave = m.wave, owed = HEAD.first + wave;
  let killed = 0;
  for (let k = 0; k < HZ * 60 && m.wave === wave; k++) {
    // (A round put right on each head, as a good shot is.)
    for (const h of m.heads) if (!m.bullets.some((b) => b.at === h.id)) { m.bullets.push({ at: h.id, x: h.x, y: h.y, z: h.z - 0.6, vx: 0, vy: 0, vz: 32, owner: seat, born: m.tick, safeUntil: m.tick + HZ, bounces: 0, id: 5000 + k }); killed++; }
    m.step();
  }
  assert.ok(m.seats[seat].player.alive, 'kept alive by shooting');
  assert.equal(m.wave, wave + 1);
  assert.ok(killed >= owed);
  assert.ok(m.events.some((e) => e.type === 'wave'));
  // (A head shot bursts as a head: never the body's coming apart.)
  const { m: n, seat: who } = stage();
  firstHead(n);
  const h = n.heads[0];
  n.bullets.push({ x: h.x, y: h.y, z: h.z - 0.6, vx: 0, vy: 0, vz: 32, owner: who, born: n.tick, safeUntil: n.tick + HZ, bounces: 0, id: 9001 });
  n.step();
  assert.ok(n.events.some((e) => e.type === 'headpop') && !n.events.some((e) => e.type === 'gib'));
});

test('heads do not pass through one another: two that meet are put apart and pushed off', () => {
  const { m } = stage();
  firstHead(m);
  const a = m.heads[0];
  m.heads = [a, { ...a, id: 'head-x', x: a.x + 0.1, vx: a.vx - 6 }];
  m.headsOwed = 0;
  m.step();
  const [p, q] = m.heads;
  assert.ok(Math.hypot(q.x - p.x, q.y - p.y, q.z - p.z) >= HEAD.r * 2 - 0.2, 'apart');
  assert.ok(m.events.some((e) => e.type === 'headbump'));
});

test('a head that reaches a body ends it: the body comes apart, the wave is over, and it stands again a few seconds on', () => {
  const { m, seat } = stage();
  for (let k = 0; k < HZ; k++) m.step();
  let gibbed = false;
  for (let k = 0; k < HZ * 40 && m.seats[seat].player.alive; k++) { m.step(); gibbed ||= m.events.some((e) => e.type === 'gib' && e.seat === seat && e.kind === 'head'); }
  assert.equal(m.seats[seat].player.alive, false);
  assert.ok(gibbed);
  assert.deepEqual(m.deaths.at(-1), { seat, attacker: -1 });
  assert.equal(m.heads.length, 0); assert.equal(m.wave, 0);
  const { life, respawnAt } = m.seats[seat].player;
  while (m.tick < respawnAt - 1) m.step();
  assert.equal(m.seats[seat].player.alive, false);
  m.step();
  assert.equal(m.seats[seat].player.alive, true);
  assert.equal(m.seats[seat].player.life, life + 1);
});

test('a head that meets a wall hard comes back off it and is the worse for it, and three such knocks burst it', () => {
  const { m } = stage();
  m.setWalls([{ xMin: 4, xMax: 5, yMin: 0, yMax: 6, zMin: -6, zMax: 6 }]);
  firstHead(m);
  const h = m.heads[0]; m.heads = [h]; m.headsOwed = 0;
  let bumps = 0, popped = false;
  for (let n = 0; n < HEAD.hp && !popped; n++) {
    Object.assign(h, { x: 3.55, y: 3, z: 0, vx: 9, vy: 0, vz: 0, sore: 0, round: null });
    m.step();
    bumps = m.events.filter((e) => e.type === 'headbump' && e.hard).length;
    popped = m.events.some((e) => e.type === 'headpop' && e.attacker === -1);
    if (!popped) assert.ok(h.vx < -2, 'thrown back');
  }
  assert.equal(bumps, HEAD.hp); assert.ok(popped); assert.equal(m.heads.length, 0);
  // (Met softly it only slides: no knock.)
  const { m: n } = stage();
  n.setWalls([{ xMin: 4, xMax: 5, yMin: 0, yMax: 6, zMin: -6, zMax: 6 }]);
  firstHead(n);
  const g = n.heads[0]; n.heads = [g]; n.headsOwed = 0;
  Object.assign(g, { x: 3.5, y: 3, z: 0, vx: 1.5, vy: 0, vz: 0 });
  n.step();
  assert.ok(!n.events.some((e) => e.type === 'headbump')); assert.equal(g.hp, undefined);
});

// 🧱 A head is solid to the place: the roof's own boxes and the city's buildings (world.mjs cityBoxes).
const roofStage = async (place, seconds) => {
  const { roofBoxes, cityBoxes, WORLD } = await import('../world.mjs');
  const m = new Match(), seat = m.join();
  let r = 1; m.random = () => (r = (r * 16807) % 2147483647) / 2147483647;
  m.waves = true; m.setWalls(roofBoxes(WORLD)); m.setObjects(waveRack());
  Object.assign(m.seats[seat].player, { x: 0, z: 0 });
  for (let k = 0; k < HZ; k++) m.step(); // (the gun is taken up)
  const solids = [...roofBoxes(WORLD), ...cityBoxes(WORLD)];
  let inside = 0, flown = 0, bitten = false;
  for (let k = 0; k < HZ * seconds && !bitten; k++) {
    const p = m.seats[seat].player;
    if (p.alive) Object.assign(p, place, { vx: 0, vy: 0, vz: 0 });
    m.step();
    for (const h of m.heads) {
      flown++;
      for (const s of solids) if (Math.min(h.x - s.xMin, s.xMax - h.x, h.y - s.yMin, s.yMax - h.y, h.z - s.zMin, s.zMax - h.z) > 0.02) inside++;
    }
    bitten = !m.seats[seat].player.alive;
  }
  return { inside, flown, bitten };
};

test('a head comes down from the clock to a body on the roof without flying through the tower or the roof', async () => {
  const { inside, flown, bitten } = await roofStage({ x: 0, y: 1.7, z: 0 }, 60);
  assert.ok(flown > 100, 'heads flew');
  assert.equal(inside, 0, 'no head was ever inside a solid');
  assert.ok(bitten, 'and it still got there');
});

test('a body in the office under the roof is reached through the door, not through the roof or a wall', async () => {
  const { ESCAPE_DROP } = await import('../world.mjs');
  const { inside, bitten } = await roofStage({ x: 6.5, y: -ESCAPE_DROP + 1.7, z: 6.5 }, 180);
  assert.equal(inside, 0, 'no head was ever inside a solid');
  assert.ok(bitten, 'and it found the way in');
});

test('a round off the roof leaves a pock and a walk leaves prints, a square each, and blood outlasts them', async () => {
  const { STAINS } = await import('../match.mjs');
  const { WORLD, roofBoxes } = await import('../world.mjs');
  const m = new Match(), seat = m.join();
  m.setWalls(roofBoxes(WORLD));
  const p = m.seats[seat];
  Object.assign(p.player, { x: 0, z: 0 });
  for (let k = 0; k < HZ; k++) m.step();
  m.stains = []; m.events = [];
  for (let k = 0; k < HZ * 2; k++) { p.queue.push({ seq: 1000 + k, yaw: 0, pitch: 0, fwd: 1, right: 0, buttons: 0 }); m.step(); }
  const prints = m.stains.filter((r) => r[3] === 4);
  assert.ok(prints.length >= 3, 'a print each pace'); assert.ok(m.events.some((e) => e.type === 'stain' && e.stain[3] === 4));
  m.bullets.push({ x: 3, y: 1, z: 3, vx: 0, vy: -32, vz: 4, owner: -1, born: m.tick, safeUntil: 0, bounces: 0, id: 77 });
  for (let k = 0; k < 6; k++) m.step();
  assert.ok(m.stains.some((r) => r[3] === 3 && Math.abs(r[0] - 3) < 0.3), 'a pock where it struck');
  m.stain(1, 1, 1); const blood = m.stains.filter((r) => r[3] < 3).length;
  for (let k = 0; k < STAINS * 2; k++) m.mark((k % 20) - 10, 2, 4);
  assert.equal(m.stains.length, STAINS); assert.equal(m.stains.filter((r) => r[3] < 3).length, blood, 'the blood is all still there');
});

test('one shot that ends more than one is a run: a round goes on through a head to the one behind it, and separate shots are not', () => {
  const { m, seat } = stage();
  firstHead(m);
  const h = m.heads[0], said = () => m.events.filter((e) => e.type === 'streak').map((e) => [e.seat, e.n]);
  const row = (n) => Array.from({ length: n }, (_, i) => ({ ...h, id: `head-r${i}`, x: 3, y: 3, z: 4 + i * 1.2, vx: 0, vy: 0, vz: 0 }));
  m.heads = row(3); m.headsOwed = 0; m.events = [];
  m.bullets = [{ x: 3, y: 3, z: 2, vx: 0, vy: 0, vz: 32, owner: seat, born: m.tick, safeUntil: m.tick + HZ, bounces: 0, id: 501, tally: { n: 0 } }];
  for (let k = 0; k < 12; k++) m.step();
  assert.equal(m.events.filter((e) => e.type === 'headpop').length, 3, 'all three, by the one round');
  assert.deepEqual(said(), [[seat, 2], [seat, 3]]);
  // (Two heads, two shots: nothing is said.)
  m.heads = row(2); m.events = [];
  for (const [n, z] of [[0, 4], [1, 5.2]]) m.bullets.push({ x: 3, y: 3, z: z - 0.7, vx: 0, vy: 32, vz: 0.01, owner: seat, born: m.tick, safeUntil: m.tick + HZ, bounces: 0, id: 600 + n, tally: { n: 0 } });
  for (let k = 0; k < 4; k++) m.step();
  assert.deepEqual(said(), []);
});

test('a plain roof is its block and nothing round it, and the city is its shaft and the street', async () => {
  const { spawnSync } = await import('node:child_process');
  const code = `const w = await import('./rax/world.mjs'); const r = w.roofBoxes(w.WORLD), c = w.cityBoxes(w.WORLD);
    console.log(JSON.stringify({ plain: w.PLAIN_ROOF, roof: r.length, slab: !!r[0].slab, city: c.filter(b => !b.rim).length, rim: c.filter(b => b.rim).length, office: w.inOffice({ x: 0, y: -1, z: 0 }) }));`;
  const run = spawnSync(process.execPath, ['--input-type=module', '-e', code], { env: { ...process.env, NODE_TEST_CONTEXT: '' }, encoding: 'utf8' });
  assert.deepEqual(JSON.parse(run.stdout), { plain: true, roof: 1, slab: true, city: 2, rim: 0, office: false });
  const { PLAIN_ROOF, roofBoxes, WORLD } = await import('../world.mjs');
  assert.equal(PLAIN_ROOF, false, 'the tests keep the full roof'); assert.ok(roofBoxes(WORLD).length > 20);
});

test('the board: a seat\'s kills and deaths are told with its body, and a fall to the street says it fell', async () => {
  const { FALL_Y, WORLD, roofBoxes } = await import('../world.mjs');
  const { m, seat } = stage();
  m.setWalls(roofBoxes(WORLD));
  firstHead(m);
  const h = m.heads[0];
  m.heads = [{ ...h, x: 3, y: 3, z: 4, vx: 0, vy: 0, vz: 0 }]; m.headsOwed = 0;
  m.bullets = [{ x: 3, y: 3, z: 2, vx: 0, vy: 0, vz: 32, owner: seat, born: m.tick, safeUntil: m.tick + HZ, bounces: 0, id: 701, tally: { n: 0 } }];
  for (let k = 0; k < 6; k++) m.step();
  assert.deepEqual([m.snapshot().players[seat].kills, m.snapshot().players[seat].deaths], [1, 0]);
  m.heads = []; m.events = [];
  Object.assign(m.seats[seat].player, { x: 0, y: FALL_Y - 1, z: -70, alive: true, onGround: false });
  m.seats[seat].queue.push({ seq: 9000, yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0 });
  m.step();
  assert.ok(m.events.some((e) => e.type === 'gib' && e.fell));
  assert.deepEqual([m.snapshot().players[seat].kills, m.snapshot().players[seat].deaths], [1, 1]);
});

test('every third wave ends with a boss: it comes when the heads are down, takes its rounds stage by stage, and is ended with the last', async () => {
  const { ENEMIES, BOSS_EVERY, STAGE_GUARD, bossFor } = await import('../enemies.mjs');
  assert.deepEqual([1, 2, 3, 4, 6].map(bossFor), [null, null, 'brass-molar', null, 'brass-molar']);
  const { m, seat } = stage();
  for (let k = 0; k < HZ; k++) m.step();
  // (To the wave before the boss's, with nothing in the air.)
  const clear = () => { m.heads = m.heads.filter((h) => h.boss); m.headsOwed = 0; m.headAt = 0; };
  m.wave = BOSS_EVERY - 1; clear(); m.events = [];
  const far = () => Object.assign(m.seats[seat].player, { x: -9, z: -9, alive: true, health: 100 }); // (out of its way: this is about the rounds)
  for (let k = 0; k < HZ * 2 && m.wave < BOSS_EVERY; k++) { far(); m.step(); }
  assert.equal(m.wave, BOSS_EVERY); assert.ok(m.events.some((e) => e.type === 'wave' && e.boss === 'brass-molar'));
  assert.ok(m.snapshot().bossNext, 'said to be coming'); assert.ok(!m.heads.some((h) => h.boss), 'not while a head is up');
  clear();
  for (let k = 0; k < HZ && !m.heads.some((h) => h.boss); k++) { far(); m.step(); }
  const boss = m.heads.find((h) => h.boss), record = ENEMIES['brass-molar'];
  assert.ok(boss && m.events.some((e) => e.type === 'boss')); assert.equal(m.heads.length, 1);
  assert.deepEqual([m.snapshot().boss.kind, m.snapshot().boss.stage, m.snapshot().boss.max], ['brass-molar', 0, record.stages[0].hp]);
  assert.deepEqual(m.snapshot().heads[0].slice(5), ['brass-molar', 0, 0, null, record.stages[0].hp, record.stages[0].hp]); // (🩹 just made, and whole)
  assert.ok(boss.y >= 8 && Math.hypot(boss.x, boss.z) > m.half, 'materializes in the sky beyond the roof');
  const hit = () => { m.bullets.push({ x: boss.x, y: boss.y, z: boss.z - boss.r - 0.3, vx: 0, vy: 0, vz: 32, owner: seat, born: m.tick, safeUntil: m.tick + HZ, bounces: 0, id: 8000 + m.tick, tally: { n: 0 } }); far(); m.step(); };
  hit(); assert.equal(boss.hp, record.stages[0].hp, 'nothing hurts it as it comes out');
  for (let k = 0; k < HZ * STAGE_GUARD; k++) { far(); m.step(); }
  let stages = 0;
  for (let n = 0; n < 400 && m.heads.includes(boss); n++) {
    const was = boss.stage;
    hit();
    if (boss.stage !== was) { stages++; assert.equal(boss.hp, record.stages[boss.stage].hp); for (let k = 0; k < HZ * STAGE_GUARD; k++) { far(); m.step(); } }
  }
  assert.equal(stages, record.stages.length - 1); assert.ok(!m.heads.includes(boss));
  assert.ok(m.events.some((e) => e.type === 'bossdown' && e.attacker === seat)); assert.equal(m.snapshot().players[seat].kills, 1);
  assert.equal(m.snapshot().boss, undefined);
});

test('the ladder: a wave is made of tiers, a tough one takes its rounds and stops them, an elite has its own count, and fodder falls to one', async () => {
  const { ENEMIES, waveOf } = await import('../enemies.mjs');
  let k = 0; const dice = () => ((k++ * 0.37) % 1);
  for (const wave of [1, 2, 3, 4, 5, 6, 9, 12]) {
    const list = waveOf(wave, wave + 1, dice), tier = (t) => list.filter((id) => ENEMIES[id].tier === t).length;
    assert.equal(list.length, wave + 1);
    assert.ok(tier('fodder') >= list.length / 2, `fodder is never under half (wave ${wave})`);
    assert.equal(tier('tough') > 0, wave >= 3); assert.equal(tier('elite'), wave >= 9 ? 2 : wave >= 5 ? 1 : 0);
    assert.ok(!list.includes('gnat') || wave >= 2);
  }
  // A tough one in the air: three rounds, the first two stop in it.
  const { m, seat } = stage();
  firstHead(m);
  const h = m.heads[0], rec = ENEMIES.anvil;
  const far = () => Object.assign(m.seats[seat].player, { x: -7, z: -7, alive: true, health: 100 });
  const anvil = { ...h, id: 'head-a', kind: 'anvil', tier: 'tough', r: rec.r, pace: rec.pace, move: rec.move, shots: rec.hp, max: rec.hp, x: 3, y: 3, z: 5, vx: 0, vy: 0, vz: 0 };
  const behind = { ...h, id: 'head-b', x: 3, y: 3, z: 6.6, vx: 0, vy: 0, vz: 0 };
  m.heads = [anvil, behind]; m.headsOwed = 0; m.headQueue = []; m.events = [];
  const shoot = () => { m.bullets.push({ x: 3, y: 3, z: anvil.z - 1.2, vx: 0, vy: 0, vz: 32, owner: seat, born: m.tick, safeUntil: m.tick + HZ, bounces: 0, id: 9100 + m.tick, tally: { n: 0 } }); Object.assign(anvil, { x: 3, y: 3, vx: 0, vy: 0, vz: 0 }); Object.assign(behind, { x: 3, y: 3, z: anvil.z + 1.6, vx: 0, vy: 0, vz: 0 }); far(); m.step(); far(); m.step(); };
  shoot(); assert.equal(anvil.shots, 2); assert.ok(m.heads.includes(anvil) && m.heads.includes(behind), 'the round stopped in it');
  shoot(); assert.equal(anvil.shots, 1); assert.equal(m.events.filter((e) => e.type === 'bosshit').length, 2);
  shoot(); assert.ok(!m.heads.includes(anvil), 'the third ends it');
  assert.equal(m.snapshot().players[seat].kills >= 1, true);
  // An elite out: the snapshot says its count, for the bar.
  const bishop = { ...h, born: m.tick - HZ, id: 'head-e', kind: 'bishop', tier: 'elite', r: 0.8, pace: 1.1, move: 'orbit', shots: 8, max: 8, x: 4, y: 4, z: 6 };
  m.heads = [bishop];
  assert.deepEqual(m.snapshot().elite, { kind: 'bishop', stage: 0, hp: 8, max: 8 });
  assert.deepEqual(m.snapshot().heads[0].slice(5), ['bishop', 0, 1, null, 8, 8]); // (🩹 its hits left and whole, for its bar over it)
  bishop.shots = 5;
  assert.deepEqual(m.snapshot().heads[0].slice(9), [5, 8]);
  m.heads = [{ ...h, born: m.tick - HZ, id: 'head-p' }];
  assert.equal(m.snapshot().heads[0].length, 5, 'a one-hit head carries nothing more');
});

test('a new round publishes an empty floor and excludes its predecessor’s stain events', () => {
  const m = new Match();
  m.stain(1, 1); m.mark(2, 1, 4);
  const last = m.eventId, epoch = m.snapshot().decalEpoch;
  m.reset();
  const fresh = m.snapshot();
  assert.deepEqual(fresh.stains, []);
  assert.equal(fresh.decalStartId, last);
  assert.ok(m.snapshot().decalEpoch > epoch);
  m.stain(1, 2);
  assert.ok(m.events.at(-1).id > fresh.decalStartId);
});

test('a teammate surviving a bite keeps the wave until the last player falls', () => {
  const { m, seat } = stage();
  const other = m.join();
  Object.assign(m.seats[other].player, { x: 7, z: 7 });
  firstHead(m);
  const wave = m.wave, owed = m.headsOwed;
  const bite = (h, p) => Object.assign(h, { x: p.x, y: p.y, z: p.z, vx: 0, vy: 0, vz: 0 });
  bite(m.heads[0], m.seats[seat].player);
  for (let k = 0; k < HZ && m.seats[seat].player.alive; k++) m.step();
  assert.equal(m.seats[seat].player.alive, false);
  assert.equal(m.seats[other].player.alive, true);
  assert.equal(m.wave, wave);
  assert.equal(m.headsOwed, owed);
  while (!m.heads.length) m.step();
  bite(m.heads[0], m.seats[other].player);
  for (let k = 0; k < HZ && m.seats[other].player.alive; k++) m.step();
  assert.equal(m.wave, 0);
});

test('wave deaths leave a longer window for a cooperative wipe', () => {
  for (const [players, seconds] of [[1,5], [2,7], [3,9]]) {
    const { m, seat } = stage();
    while (m.count < players) m.join();
    m.damage(seat, 1000, -1);
    assert.equal(m.seats[seat].player.respawnAt - m.tick, HZ * seconds);
  }
});

test('respawn seats the survivor and movement releases the seated pose', () => {
  const { m, seat } = stage();
  m.damage(seat, 1000, -1);
  const tick = m.seats[seat].player.respawnAt;
  while (m.tick < tick) m.step();
  assert.equal(m.seats[seat].player.sitting, true);
  m.input(seat, [{seq:1, fwd:1, right:0, yaw:0, pitch:0, buttons:0}]);
  m.step();
  assert.ok(!m.seats[seat].player.sitting);
});

test('a bite warns the target, holds at contact through network delay, and a last-tick dodge cancels it', () => {
  const { m, seat } = stage();
  firstHead(m);
  const p = m.seats[seat].player, h = m.heads[0];
  m.seats[seat].link = { rtt: 145, jitter: 20 };
  m.heads = [h]; m.headsOwed = 0;
  Object.assign(h, { x: p.x, y: p.y - 0.11, z: p.z + .5, vx: 0, vy: 0, vz: 0 });
  m.step();
  const deadline = h.bite.until, z = h.z;
  assert.equal(deadline - m.tick, Math.ceil(.35 * HZ));
  assert.equal(m.snapshot().heads[0][8], seat);
  assert.ok(m.events.some(e => e.type === 'bitewarn' && e.seat === seat));
  while (m.tick < deadline - 1) m.step();
  assert.equal(p.alive, true);
  assert.equal(h.z, z);
  m.seats[seat].player.x += 1.5;
  m.step();
  assert.equal(m.seats[seat].player.alive, true);
  assert.equal(h.bite, null);
  assert.equal(m.snapshot().heads[0][8], undefined);
});

test('a head displaced from contact this tick cannot bite across a wall', () => {
  const { m, seat } = stage();
  firstHead(m);
  const p = m.seats[seat].player, h = m.heads[0];
  m.heads = [h]; m.headsOwed = 0;
  Object.assign(h, { x: p.x, y: p.y - .11, z: p.z + .5, vx: 0, vy: 0, vz: 0 });
  m.step();
  assert.ok(h.bite);
  m.setWalls([{ xMin: -2, xMax: 2, yMin: 0, yMax: 4, zMin: .21, zMax: .29 }]);
  for (let k = 0; k < HZ; k++) m.step();
  assert.equal(m.seats[seat].player.alive, true);
  assert.equal(h.bite, null);
});
