import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { WebSocket } from 'ws';

// Use the same Origin geometry and four stones as a release.
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match } = await import('../match.mjs');
const { STAGE, STAGE_HALF, CFG, roofBoxes, PROTOCOL, SCHEME_IDLE, HZ } = await import('../world.mjs');
const { playingScheme } = await import('../scheme-handoff.mjs');
const { createRaxServer } = await import('../server.mjs');
const { createBowlSoccer, SERVE } = await import('../bowl-soccer.mjs');
const { OBBY_BUTTON } = await import('../obby.mjs');
const { FLOWER_BUTTON, stoneEnabled } = await import('../bank-stone.mjs');
const { RACK } = await import('../raxette.mjs');
const { bowlHeight } = await import('../skate-bowl.mjs');
const { mutedStone, flowerStone } = await import('../stone-plug.mjs');
const { stoneCover } = await import('../soccer-panels.mjs');
const { obbyStones } = await import('../obby-stones.mjs');
const { saberRack } = await import('../saber-model.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

const stones = { soccer: SERVE, flower: FLOWER_BUTTON, obby: OBBY_BUTTON, saber: RACK };
const games = Object.keys(stones);
function place(m, seat, stone) {
  const button = stones[stone], scale = 1 - 2.65 / Math.hypot(button.x, button.z);
  const x = button.x * scale, z = button.z * scale;
  Object.assign(m.seats[seat].player, {x, z, y: CFG.eyeHeight + bowlHeight(x, z, STAGE_HALF),
    vx:0, vy:0, vz:0, onGround:true, skyEntry:false, alive:true});
}
function court() {
  const m = new Match();
  m.half = STAGE_HALF;
  m.now = () => Date.UTC(2026,11,13);
  m.setWalls(roofBoxes(STAGE_HALF, STAGE));
  m.setStageScheme('practice');
  m.bowlBall = createBowlSoccer(m);
  for (const stone of games) place(m, m.join(), stone);
  return m;
}
// Inspect each game separately so a display priority cannot hide an overlap.
function running(m) {
  return [m.obby && 'obby', m.flower && 'flower', m.duel.holders.some(x => x != null) && 'saber',
    m.bowlBall.active && 'soccer', m.training && 'training'].filter(Boolean);
}
function* orders(keys) {
  if (!keys.length) yield [];
  for (const a of keys) for (const rest of orders(keys.filter(x => x !== a))) yield [a, ...rest];
}

test('all 24 same-tick orders admit exactly the first eligible game, including duplicate requests', () => {
  let tried = 0;
  for (const order of orders(games)) {
    const m = court(), [first] = order;
    assert.equal(m.pressStone(first, games.indexOf(order[1]), 0), false, 'out of reach');
    assert.equal(m.bowlScheme, null);
    for (const stone of order) {
      const seat = games.indexOf(stone);
      assert.equal(m.pressStone(stone, seat, 0), stone === first);
      assert.equal(m.pressStone(stone, seat, 0), false);
      assert.deepEqual(running(m), [first]);
    }
    assert.equal(m.tick, 0);
    const state = m.snapshot();
    assert.equal(state.bowlScheme, first);
    assert.deepEqual(games.filter(game => stoneEnabled(state.bowlScheme, game)), [first]);
    m.mayTrain = () => true;
    assert.equal(m.startTraining(1, {}, 'test'), false);
    assert.deepEqual(running(m), [first]);
    tried++;
  }
  assert.equal(tried, 24);
});

test('a lone saber reserves the rack, releasing it invalidates stale presses, and the next seat can join', () => {
  const m = court();
  assert.ok(m.pressStone('saber', 3, 0));
  assert.equal(m.duel.startedAt, null);
  assert.equal(m.pressFlower(1), false);
  assert.equal(m.pressObby(2), false);
  assert.equal(m.bowlBall.open(m.seats[0].player), false);
  m.duel.use(m, m.seats[3].player, {drop:true});
  assert.equal(m.pressStone('flower', 1, 0), false);
  assert.deepEqual(running(m), []);
  const state = m.snapshot();
  assert.equal(state.bowlScheme, undefined);
  assert.equal(state.bowlTurn, 1);
  assert.ok(m.pressStone('saber', 3, 1));
  place(m, 0, 'saber');
  assert.ok(m.pressStone('saber', 0, 1));
  assert.equal(m.duel.startedAt, 0);
  assert.deepEqual(running(m), ['saber']);
  m.leave(3);
  assert.ok(m.pressStone('obby', 2, 2));
  assert.equal(m.duel.take(m, 0), false);
  assert.deepEqual(running(m), ['obby']);
});

test('a late teammate joins the existing flower, retries and scores leave the idle court free', () => {
  const m = court();
  assert.ok(m.pressStone('flower', 1, 0));
  const flower = m.flower, late = m.join();
  place(m, late, 'flower');
  assert.ok(m.pressStone('flower', late, 0));
  assert.equal(m.flower, flower);
  assert.equal(m.held(late)?.kind, 'shoot');
  m.clearFlower(2);
  assert.equal(m.snapshot().flowerRetry, 2);
  assert.ok(m.pressStone('soccer', 0, 1));
  assert.equal(m.bowlBall.panels.phase, 'countdown');
  assert.equal(m.pressStone('obby', 2, 1), false);
  m.bowlBall.restore({...m.bowlBall.checkpoint(), phase:'scored', age:90, scores:[[0,1]]});
  assert.equal(m.pressStone('obby', 2, 1), false);
  m.bowlBall.step();
  assert.equal(m.snapshot().bowlTurn, 2);
  assert.ok(m.pressStone('obby', 2, 2));
  assert.deepEqual(m.bowlBall.panels.scores, [[0,1]]);
  m.obby.until = m.tick + 1;
  m.step();
  assert.equal(m.bowlScheme, null);
  assert.equal(m.snapshot().bowlTurn, 3);
});

test('the last Flower loan opens the release window without overlapping the next game', () => {
  const m = court();
  assert.ok(m.pressStone('flower', 1, 0));
  for (let i=0; i<HZ; i++) m.step();
  for (const part of m.flowerParts()) for (let i=0; i<part.max; i++)
    m.hitFlower(part, {x:part.x, y:part.y, z:part.z, owner:1}, {x:0,y:0,z:1});
  assert.ok(m.flower.hp.every(hp => !hp));
  for (const seat of [0, 2, 3]) m.useItem(m.seats[seat], {drop:true});
  assert.equal(playingScheme(m), true);
  m.useItem(m.seats[1], {drop:true});
  assert.equal(playingScheme(m), false);
  assert.equal(m.pressStone('obby', 2, 0), false);
  for (let i=0; m.flower && i<5*HZ; i++) m.step();
  assert.equal(m.snapshot().flowerRetry, 2);
  place(m, 2, 'obby');
  assert.ok(m.pressStone('obby', 2, 1));
  assert.deepEqual(running(m), ['obby']);
});

test('disabled reliefs keep their geometry, lose color, and recover the original cached meshes', () => {
  const cover = stoneCover(), flower = flowerStone(), rack = saberRack(), pads = obbyStones();
  for (const render of [
    (draw,on) => cover(draw,null,null,on), (draw,on) => flower(draw,null,0,on),
    (draw,on) => rack(draw,null,on), (draw,on) => pads(draw,null,0,true,null,null,null,null,null,on),
  ]) {
    const meshes = on => { const result=[]; render(m => result.push(m),on); return result; };
    const bright = meshes(true), quiet = meshes(false), again = meshes(true);
    assert.equal(quiet.length, bright.length);
    assert.ok(bright.length > 0);
    for (const [j,mesh] of bright.entries()) {
      assert.equal(again[j], mesh);
      assert.equal(quiet[j], mutedStone(mesh));
      assert.equal(quiet[j].length, mesh.length);
      let colored = false;
      for (let i = 0; i < mesh.length; i += 6) {
        for (let k=0; k<3; k++) assert.equal(quiet[j][i+k], mesh[i+k]);
        assert.equal(quiet[j][i+3], quiet[j][i+4]);
        assert.equal(quiet[j][i+4], quiet[j][i+5]);
        if (mesh[i+3] !== mesh[i+5]) colored = true;
      }
      assert.ok(colored);
    }
  }
});

test('four simultaneous primary sockets cannot start competing games or revive a stale turn', {timeout:10000}, async t => {
  const app = createRaxServer({oneRoom:true, guests:true, movementRTC:true, listHandles:async()=>[]});
  const clients = [];
  t.after(async () => {
    for (const ws of clients) ws.terminate();
    await app.close();
  });
  await app.ready;
  app.clock.stepping(true);
  app.server.listen(0,'127.0.0.1');
  await once(app.server, 'listening');
  const url = `ws://127.0.0.1:${app.server.address().port}/play?room=${STAGE}&protocol=${PROTOCOL}`;
  await Promise.all(games.map(async game => {
    const ws = new WebSocket(url);
    clients.push(ws);
    ws.on('message', raw => {
      const p = JSON.parse(raw);
      if (p.type === 'welcome') { ws.game = game; ws.seat = p.seat; ws.epoch = p.movementEpoch; ws.emit('joined'); }
      if (p.type === 'pong') ws.emit('done');
    });
    await once(ws, 'joined');
  }));
  const m = app.rooms.get(STAGE).match;
  for (const ws of clients) {
    assert.ok(ws.seat >= 0);
    place(m, ws.seat, ws.game);
  }
  const race = async (turn, oldSeat = false) => Promise.all(clients.map(async ws => {
    const done = once(ws, 'done');
    for (let i=0; i<6; i++) ws.send(JSON.stringify({
      type:ws.game+'-open', in:STAGE, epoch:ws.epoch + Number(oldSeat), bowlTurn:turn,
    }));
    ws.send(JSON.stringify({type:'ping', at:0}));
    await done;
  }));
  await race(0,true);
  assert.deepEqual(running(m), []);
  for (let turn = 0; turn < 12; turn++) {
    for (const ws of clients) place(m, ws.seat, ws.game);
    if (turn) {
      await race(turn - 1);
      assert.deepEqual(running(m), []);
    }
    await race(turn);
    assert.equal(running(m).length, 1);
    const [winner] = running(m);
    assert.equal(m.snapshot().bowlScheme, winner);
    if (winner === 'saber') m.duel.reset();
    if (winner === 'flower') m.clearFlower();
    if (winner === 'obby') m.obby = null;
    if (winner === 'soccer') m.bowlBall.restore({...m.bowlBall.checkpoint(),phase:'ready'});
    clients.push(clients.shift());
  }
});

test('unattended sabers return to the rack, while joining and a legal strike renew the turn', () => {
  const m = court();
  assert.ok(m.pressStone('saber', 3, 0));
  m.tick = SCHEME_IDLE - 1;
  m.duel.step(m);
  assert.equal(m.bowlScheme, 'saber');
  m.tick++;
  m.duel.step(m);
  assert.equal(m.bowlScheme, null);
  assert.ok(m.pressStone('saber', 3, 1));
  m.tick += SCHEME_IDLE - 1;
  place(m, 0, 'saber');
  assert.ok(m.pressStone('saber', 0, 1));
  m.tick += SCHEME_IDLE - 1;
  m.duel.step(m);
  assert.equal(m.bowlScheme, 'saber');
  m.duel.use(m, m.seats[3].player, {use:true});
  assert.equal(m.duel.lastAction, m.tick);
  m.tick += SCHEME_IDLE - 1;
  m.duel.step(m);
  assert.equal(m.bowlScheme, 'saber');
  m.tick++;
  m.duel.step(m);
  assert.equal(m.duel.snapshot(), null);
  assert.ok(m.pressStone('flower', 1, 2));
});

test('a real kick at the idle deadline keeps play alive, then a quiet ball parks without a goal', () => {
  const m = court(), game = m.bowlBall;
  const saved = {...game.checkpoint(), phase:'play', opening:1, cleared:true,
    age:SCHEME_IDLE-1, idle:SCHEME_IDLE-1, scores:[[0,3]],
    ball:{x:-9,y:.34,z:SERVE.z,vx:0,vy:0,vz:0}};
  game.restore(saved);
  assert.equal(m.snapshot().bowlScheme, 'soccer');
  m.ballBodies = () => [{seat:0,x:-8,y:CFG.eyeHeight,z:SERVE.z,life:1,
    kickSteps:[{life:1,x:-8.45,y:CFG.eyeHeight,z:SERVE.z,vx:-6,vz:0},{}]}];
  game.step();
  assert.ok(game.kicked);
  assert.equal(game.flight().idle, 0);
  assert.equal(m.bowlScheme, 'soccer');
  m.ballBodies = () => [];
  game.restore(saved);
  game.step();
  assert.equal(game.active, false);
  assert.equal(game.panels.phase,'ready');
  assert.deepEqual(game.panels.scores,[[0,3]]);
  assert.ok(m.pressStone('obby', 2, 1));
});
