import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { Room } from '../room.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';

test('a connected idle seat is released and can be reclaimed explicitly', async () => {
  const app = createRaxServer({guests:true});
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const ws = new WebSocket(`ws://127.0.0.1:${app.server.address().port}/play?room=test&protocol=${PROTOCOL}`);
  const messages = [];
  ws.on('message', raw => messages.push(JSON.parse(raw)));
  async function waitFor(predicate) {
    for (let i=0; i<250; i++) {
      if (predicate()) return;
      await delay(10);
    }
    assert.fail('timed out waiting for the room');
  }
  try {
    await waitFor(() => messages.some(m => m.type === 'welcome' && m.seat >= 0));
    const room=app.rooms.get('test'), member=[...room.sessions.values()][0];
    member.lastSeatInputAt = Date.now()-160000;
    ws.send(JSON.stringify({type:'seat-active'}));
    await waitFor(() => Date.now()-member.lastSeatInputAt < 2000);
    member.lastSeatInputAt = Date.now()-180001;
    ws.send(JSON.stringify({type:'ping',at:1}));
    await waitFor(() => messages.some(m => m.type==='role' && m.seat===-1));
    assert.equal(room.match.seats.filter(Boolean).length, 0);
    assert.equal(ws.readyState,WebSocket.OPEN);
    assert.ok(messages.some(m=>m.type==='seat-idle'));
    ws.send(JSON.stringify({type:'take-body'}));
    await waitFor(() => messages.some(m=>m.type==='role' && m.seat>=0));
    assert.equal(member.seatExpired,false);
    assert.ok(Date.now()-member.lastSeatInputAt < 2000);
  } finally {
    ws.terminate();
    await app.close();
  }
});

test('a bowl seat stays first-person through idle and leaves on disconnect',()=>{
  const messages=[];
  const room=new Room((ws,msg)=>messages.push(msg));
  room.key=STAGE;
  const screen=room.add({});
  const body=room.match.seats[screen.seat].player;
  screen.lastSeatInputAt=0;
  room.expireIdleSeats(3600000);
  assert.equal(room.match.seats[screen.seat].player,body);
  assert.ok(!screen.seatExpired && !screen.drone);
  assert.ok(!messages.some(m=>m.type==='seat-idle'));
  room.remove(screen.ws);
  assert.equal(room.match.seats.filter(Boolean).length,0);
});
