import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import WebSocket from 'ws';

const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { BALL, createBowlBall } = await import('../ball.mjs');
const { CFG, STAGE_HALF } = await import('../world.mjs');
const { bowlHeight } = await import('../skate-bowl.mjs');
const { createRaxServer } = await import('../server.mjs');
const { originQuery } = await import('../spectator-state.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

test('a kick climbs the bank, rolls back and floats through a wash', () => {
  let time = 0, players = [{x:2.5,y:CFG.eyeHeight,z:-4,vx:9,vz:0}];
  const sim = createBowlBall({now:()=>time, ballBodies:()=>players});
  const b = sim.ball;
  sim.step();
  assert.ok(sim.kicked && b.vy > 0);
  players = [];
  let bank = false;
  for (let i=0; i<1200; i++) {
    sim.step();
    assert.ok(Math.hypot(b.x,b.z) <= STAGE_HALF - BALL.r + 1e-6);
    const h = bowlHeight(b.x,b.z,STAGE_HALF);
    assert.ok(b.y >= h + BALL.r - 1e-6);
    if (h > .1) bank = true;
  }
  assert.ok(bank && sim.still());
  time = 13000;
  sim.step();
  assert.ok(b.y > 2);
  time = 0;
  for (let i=0; i<240; i++) sim.step();
  assert.ok(sim.still());
});

test('a new player receives the shared ball on the production roof', {timeout:8000}, async () => {
  const app = createRaxServer({guests:true,listHandles:async()=>[]});
  let ws;
  try {
    await app.ready;
    app.server.listen(0, '127.0.0.1');
    await once(app.server,'listening');
    ws = new WebSocket('ws://127.0.0.1:' + app.server.address().port + '/play?' + originQuery);
    const b = await new Promise((resolve,reject) => {
      ws.on('error',reject);
      ws.on('message', raw => {
        const msg = JSON.parse(raw);
        if (msg.type === 'ball') resolve(msg);
      });
    });
    assert.deepEqual([b.x,b.z],[3,-4]);
  } finally {
    ws?.close();
    await app.close();
  }
});
