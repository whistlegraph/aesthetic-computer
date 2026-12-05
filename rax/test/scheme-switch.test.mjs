import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { SCHEME_SWITCH, STAGE_CLOUD_BOTTOM, reachesSchemeSwitch } from '../stage-furniture.mjs';
import { CFG, SKY_ENTRY_PITCH, direction, HZ, roofBoxes, STAGE_HALF, STAGE } from '../world.mjs';
import { rackFor } from '../armory.mjs';

test('the flying heads switch requires a fresh, reachable, unobstructed front-face use', () => {
  const m = new Match(),
    seat = m.join(),
    s = m.seats[seat];
  m.refreshWaveWalls = () =>
    m.setWalls(
      roofBoxes(STAGE_HALF, STAGE, !m.waves, m.wave, m.tick - m.waveChangedAt),
    );
  m.stageChanged = m.refreshWaveWalls;
  const pose = {
    x: SCHEME_SWITCH.x,
    y: 1.7,
    z: SCHEME_SWITCH.z + 1.7,
    yaw: 180,
    pitch: 0,
  };
  m.setWalls(roofBoxes(STAGE_HALF, STAGE));
  Object.assign(s.player, pose);
  m.useItem(s, { use: true });
  assert.equal(m.waves, false, 'switch is absent in other rooms');
  m.setStageScheme('practice');
  for (const [changes, cmd] of [
    [{ z: 2 }, { use: true }],
    [{ yaw: 0 }, { use: true }],
    [{ alive: false }, { use: true }],
    [{}, { use: true, repeatUse: true }],
    [{}, { drop: true }],
    [{ z: SCHEME_SWITCH.z - 1, yaw: 0 }, { use: true }],
  ]) {
    Object.assign(s.player, pose, { alive: true }, changes);
    m.useItem(s, cmd);
    assert.equal(m.stageScheme, 'practice');
  }
  Object.assign(s.player, pose);
  const cover = {
    xMin: -6,
    xMax: -5,
    yMin: 0,
    yMax: 3,
    zMin: -2.8,
    zMax: -2.7,
  };
  m.setWalls([cover]);
  m.useItem(s, { use: true });
  assert.equal(m.stageScheme, 'practice');
  m.setWalls(roofBoxes(STAGE_HALF, STAGE));
  assert(
    reachesSchemeSwitch(s.player, direction(s.player.yaw, s.player.pitch)),
  );
  m.useItem(s, { use: true });
  const start = m.tick + 3 * HZ;
  assert.equal(m.snapshot().schemeStartTick, start);
  assert.equal(m.stageScheme, 'flying-heads');
  assert.equal(m.balloons, null);
  for (let i = 0; i < 3 * HZ; i++) m.step();
  assert.equal(m.wave, 1);
  const two = m.join();
  m.damage(seat, 150, -1);
  m.step();
  assert.equal(m.stageScheme, 'flying-heads');
  m.damage(two, 150, -1);
  m.step();
  assert.equal(m.snapshot().stageScheme, 'practice');
  assert(m.balloons && !m.wave && !m.heads.length);
  for (let i = 0; i < 5 * HZ; i++) m.step();
  assert.equal(m.stageScheme, 'practice');
});

test('combat elevator deals one original weapon per slot and never shares an ID with practice gear', () => {
  const elevators = rackFor(STAGE, [0, 1]),
    practice = new Set(rackFor(STAGE).map((o) => o.id));
  const m = new Match({ random: () => 0.25 });
  m.setObjects(elevators);
  assert.equal(elevators.length, 8);
  assert(!elevators.some((o) => practice.has(o.id)));
  for (const slot of [0, 1]) {
    const options = elevators.filter((o) => o.stageSlot === slot);
    assert.deepEqual(
      options.map((o) => o.code),
      ['m6e', '754', 'wvj', '867'],
    );
    assert.equal(options.filter((o) => !m.items.get(o.id).awayUntil).length, 1);
  }
});

test('elevated weapons settle on the deck, can be picked up, and the roof catches a platform drop and a cloud fall preserves a solo run', () => {
  const m = new Match();
  m.half = STAGE_HALF;
  m.refreshWaveWalls = () =>
    m.setWalls(
      roofBoxes(STAGE_HALF, STAGE, !m.waves, m.wave, m.tick - m.waveChangedAt),
    );
  m.stageChanged = () => {
    m.refreshWaveWalls();
    m.setObjects(rackFor(STAGE, m.waves ? [0] : null));
  };
  const seat = m.join();
  m.setStageScheme('flying-heads');
  const s = m.seats[seat];
  assert(s.player.y > 7);
  for (let i = 0; i < HZ; i++) m.step();
  const gun = [...m.items.values()].find(
    (it) => it.stageSlot === 0 && !it.awayUntil,
  );
  assert.equal(gun.y, m.waveDeckHeight());
  Object.assign(s.player, { x: gun.x, z: gun.z });
  m.step();
  assert.equal(gun.holder, seat);
  Object.assign(s.player, { x: 10.5, y: 2.9, z: 1, vy: -8, onGround: false });
  for (let i = 0; i < HZ; i++) m.step();
  assert(s.player.alive && s.player.onGround);
  assert.equal(s.player.y, CFG.eyeHeight);
  assert.equal(gun.holder, seat);
  const wave = m.wave;
  Object.assign(s.player, { x: STAGE_HALF + 12, y: STAGE_CLOUD_BOTTOM - .1, vy: -18, onGround: false });
  m.step();
  assert.equal(m.stageScheme, 'flying-heads');
  assert.equal(m.wave, wave);
  const frag = m.events.find(e => e.type === 'frag' && e.seat === seat);
  assert(frag?.cloudFall && frag.at.y < STAGE_CLOUD_BOTTOM);
  assert(s.player.cloudFall && !m.events.some(e => e.type === 'gib'));
  m.roofBound = true;
  s.player.respawnAt = m.tick + 1;
  m.step();
  assert(s.player.alive);
  assert.equal(m.toRoof.length, 0);
  assert(s.player.skyEntry && !s.player.sitting && !s.player.onGround);
  assert(s.player.y > 25 && s.player.vy < 0);
  assert.equal(s.player.pitch, SKY_ENTRY_PITCH);
  for (let i = 0; i < 2 * HZ; i++) m.step();
  assert(s.player.alive && s.player.onGround && !s.player.skyEntry);
  assert.equal(s.deaths, 1);
});

test('fall respawns above the current landing surface in practice and during a surviving wave', () => {
  for (const mode of ['practice', 'flying-heads']) {
    const m = new Match();
    m.half = STAGE_HALF;
    m.stageChanged = m.refreshWaveWalls = () =>
      m.setWalls(roofBoxes(STAGE_HALF, STAGE, !m.waves, m.wave, m.tick - m.waveChangedAt));
    const a = m.join(), b = m.join();
    m.setStageScheme(mode);
    m.phase = 'playing';
    const s = m.seats[a];
    const floor = m.waveDeckHeight();
    Object.assign(s.player, {x: STAGE_HALF + 10, y: STAGE_CLOUD_BOTTOM - 1, vy: -12, onGround: false});
    m.step();
    assert.equal(s.player.alive, false);
    s.player.respawnAt = m.tick + 1;
    m.step();
    const start = m.snapshot().players[a];
    assert.equal(m.stageScheme, mode);
    assert(start.alive && start.skyEntry && start.vy < 0);
    assert(Math.abs(start.y - (floor + CFG.eyeHeight + 30)) < .2);
    for (let i = 0; i < 2 * HZ; i++) m.step();
    assert(s.player.onGround && !s.player.skyEntry && s.player.alive);
    assert(Math.abs(s.player.y - (m.waveDeckHeight() + CFG.eyeHeight)) < .02);
    m.damage(b, 150, -1);
    m.seats[b].player.respawnAt = m.tick + 1;
    m.step();
    assert(!m.seats[b].player.skyEntry && m.seats[b].player.sitting);
  }
});

test('the same local panel starts a full roof, clears carried gear and returns to either game', async () => {
  const { schemeSwitchFor, SCHEME_ROWS } = await import('../stage-furniture.mjs');
  const { ObjectStore } = await import('../object-store.mjs');
  const { command } = await import('../net.mjs');
  const store = new ObjectStore(), m = new Match();
  m.half = STAGE_HALF;
  m.stageChanged = () => {
    store.stageScheme = m.stageScheme;
    store.combatSlots = m.waves ? [0] : null;
    m.setObjects(store.objects(STAGE));
    m.setWalls(roofBoxes(STAGE_HALF, STAGE, m.stageScheme));
  };
  m.setStageScheme('practice');
  const seat = m.join(), s = m.seats[seat], gun = [...m.items.values()].find(it => it.kind === 'shoot');
  gun.holder = seat;
  function pick(mode, row=mode) {
    const panel = schemeSwitchFor(m.stageScheme);
    const target = SCHEME_ROWS.find(r => r.mode === row);
    const pitch = Math.atan2(target?.offset || 0, 1.5-panel.face)*180/Math.PI;
    Object.assign(s.player,{x:panel.x,y:panel.y,z:panel.z+1.5,yaw:180,pitch});
    m.useItem(s,command({seq:1,fwd:0,right:0,yaw:180,pitch,buttons:0,use:true,stageScheme:mode}));
  }
  pick('tower-trampoline','practice');
  assert.equal(m.stageScheme,'practice','the aim must hit the selected row');
  pick('unknown');
  assert.equal(m.stageScheme,'practice');
  pick('tower-trampoline');
  assert.equal(m.snapshot().stageScheme,'tower-trampoline');
  assert.equal(m.held(seat),null);
  assert.equal(store.objects(STAGE).some(o=>o.item),false);
  assert.equal(m.walls.some(w => w.fixture === 'trampolinePost' || w.fixture === 'rack'),false);
  assert.equal(s.player.y,m.trampoline.geometry.height+CFG.eyeHeight);
  m.setObjects([...rackFor(STAGE), {...rackFor('lobby')[0], carried:true}]);
  assert.equal(m.snapshot().items.length,0);
  const bed = m.trampoline;
  pick('tower-trampoline');
  assert.equal(m.trampoline,bed);
  m.trampoline.press(2,1,-100);
  m.trampoline.step([],1/HZ);
  const restored = new Match();
  restored.setStageScheme('practice');
  restored.resume(JSON.parse(JSON.stringify(m.flight())));
  assert.equal(restored.snapshot().stageScheme,'tower-trampoline');
  assert.deepEqual(restored.snapshot().trampoline,m.snapshot().trampoline);
  const join = restored.join();
  assert(restored.seats[join].player.y >= CFG.eyeHeight+bed.geometry.height-.02);
  pick('flying-heads');
  assert.ok(m.waves && m.snapshot().items.some(it=>it.kind==='shoot'));
  pick('practice');
  assert.equal(m.wave,0);
  assert.equal(m.openingWaveAt,null);
  assert.ok(m.balloons && m.items.has(gun.id));
});
