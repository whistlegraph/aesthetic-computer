import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { Room } from '../room.mjs';
import { PROTOCOL, STAGE, SKY_ENTRY_PITCH, STAGE_HALF, CFG, HZ } from '../world.mjs';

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

test('only a new bowl body takes the sky respawn on cold entry',()=>{
  const room=new Room(()=>{});
  room.key=STAGE;
  room.match.half=STAGE_HALF;
  room.match.setStageScheme('practice');
  room.match.tick=123;
  const enter=()=>{
    const member=room.add({},true,true);
    member.handle='rider';
    member.ready=true;
    room.assign(member.handle);
    return member;
  };
  const first=enter(), seat=first.seat, rider=()=>room.match.seats[seat].player;
  assert.equal(rider().y,CFG.eyeHeight+30);
  assert.ok(rider().skyEntry && !rider().onGround);
  assert.equal(rider().respawnTick,123);
  assert.equal(rider().pitch,SKY_ENTRY_PITCH);
  for(let t=0;t<2*HZ;t++) room.match.step();
  assert.equal(rider().y,CFG.eyeHeight+30,'asset loading does not spend the fall');
  for(let seq=1;seq<=3*HZ;seq++) {
    room.match.input(seat,[{seq,yaw:0,pitch:SKY_ENTRY_PITCH,fwd:0,right:0,buttons:0}]);
    room.match.step();
  }
  assert.ok(rider().onGround && !rider().skyEntry && !rider().sitting);
  const landed=rider(), next=enter();
  assert.equal(next.seat,seat);
  assert.equal(first.seat,-1);
  assert.equal(rider(),landed);
  assert.equal(next.dropIn,false);
  const other=new Room(()=>{});
  other.key='elsewhere';
  other.match.setStageScheme('practice');
  const local=other.add({},false,true);
  assert.ok(!other.match.seats[local.seat].player.skyEntry);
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

test('the signed-in host retains both active and parked seats without input', () => {
  const room = new Room(() => {});
  const host = room.add({}, true);
  Object.assign(host, { ready: true, handle: 'Jeffrey', signedIn: true, accountId: 'artist' });
  room.assign(host.handle);
  const seat = host.seat;
  assert.ok(seat >= 0);
  const later = Date.now() + 86400000;
  room.expireIdleSeats(later);
  assert.equal(host.seat, seat);
  host.drone = true;
  room.park(host);
  room.expireIdleSeats(later);
  assert.equal(room.parked.get('jeffrey')?.seat, seat);
  assert.ok(!host.seatExpired);
  room.remove(host.ws);
  room.expireIdleSeats(later);
  assert.equal(room.parked.size, 0);
});

test('neither a name nor another signed-in account keeps a timed seat', () => {
  for (const handle of ['jeffrey', 'guest']) {
    const room = new Room(() => {});
    const user = room.add({}, true);
    Object.assign(user, { ready: true, handle, signedIn: handle === 'guest', accountId: handle === 'guest' ? 'other' : null });
    room.assign(handle);
    assert.ok(user.seat >= 0);
    room.expireIdleSeats(Date.now() + 86400000);
    assert.equal(user.seat, -1);
    assert.ok(user.seatExpired);
  }
});
