import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { Connection } from '../connection.mjs';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';
import { ROUTE_PROBE } from '../direct.mjs';

test('a fast movement echo exposes a stalled game stream, then fresh packets clear it', () => {
  const c = new Connection();
  c.probe(0);
  c.echo(2115, 2200, 101215);
  c.snapshot(1, 2200, 60, 99015);
  assert.equal(c.routeDelay(2200), 2200);
  assert.equal(c.state(2200,true).label, 'STALLED');
  c.reply(0, 2250, 100100);
  c.snapshot(2, 2250, 60, 101265);
  assert.equal(c.routeDelay(2250), 2250, 'primary still slow even with a fresh UDP picture');
  c.probe(2300);
  c.reply(2300, 2400, 101365);
  c.snapshot(3, 2400, 60, 101415);
  assert.equal(c.routeDelay(2400), 0, 'do not wait for the displayed ping to settle');
  assert.equal(c.state(2400,true).stalled, false);
  c.reset();
  assert.equal(c.routeDelay(5000), 0);
});

test('a slow primary ping counts without UDP, but a shared slowdown needs stale snapshots', () => {
  const c = new Connection();
  c.probe(0);
  c.snapshot(1, 2500, 60, 100000);
  assert.equal(c.routeDelay(2500), 1500, 'still waiting for a pong');
  c.reply(0, 2500, 100000);
  assert.equal(c.routeDelay(2500), 2500);
  c.echo(1500, 2500, 100000);
  assert.equal(c.routeDelay(2500), 0);
  c.snapshot(2, 4000, 60, 100100);
  assert.equal(c.routeDelay(4000), 1400);
});

test('alternate socket echoes twice without occupying a room or receiving gameplay', async t => {
  const app = createRaxServer({guests:true, origins:['aesthetic.computer'], listHandles:async()=>[]});
  t.after(()=>app.close());
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server,'listening');
  const url = 'ws://127.0.0.1:' + app.server.address().port + '/play';
  const ws = new WebSocket(url,ROUTE_PROBE,{origin:'https://aesthetic.computer'});
  t.after(()=>ws.terminate());
  await once(ws,'open');
  assert.equal(ws.protocol,ROUTE_PROBE);
  const closed = once(ws,'close');
  for (let i=0;i<2;i++) {
    ws.send('?');
    const [reply] = await once(ws,'message');
    assert.equal(reply.toString(),'!');
  }
  await closed;
  assert.equal(app.rooms.size,0);
  for (const [suffix, origin] of [['?room=origin','https://aesthetic.computer'],['','https://unrelated.example']]) {
    const refused = new WebSocket(url+suffix,ROUTE_PROBE,{origin});
    const error = await once(refused,'error');
    assert.ok(error);
    assert.equal(app.rooms.size,0);
  }
});

test('only the same verified account replacing its current screen inherits the seat', async t => {
  const app = createRaxServer({
    guests:false, verifyIdentity:async token=>({handle:'pilot',sub:token}),
    listHandles:async()=>[], resolveHandleColors:async()=>null,
  });
  const sockets = [];
  t.after(async () => { for (const ws of sockets) ws.terminate(); await app.close(); });
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const url = `ws://127.0.0.1:${app.server.address().port}/play?room=watch&account=1&mirror=1&protocol=${PROTOCOL}`;
  async function join(accessToken, previousEye) {
    const ws = new WebSocket(url);
    sockets.push(ws);
    const [first] = await once(ws,'message');
    const {eye} = JSON.parse(first);
    return new Promise((resolve,reject) => {
      const timer = setTimeout(()=>reject(Error('no signed-in presence')),3000);
      ws.on('message',function listen(raw) {
        const data = JSON.parse(raw);
        if (data.type !== 'presence' || !data.self?.signedIn) return;
        clearTimeout(timer);
        ws.off('message',listen);
        resolve({eye,seat:data.self.seat});
      });
      ws.send(JSON.stringify({type:'account',accessToken,previousEye}));
    });
  }
  const player = await join('first');
  assert.equal(player.seat,0);
  assert.equal((await join('first','wrong-screen')).seat,-1);
  assert.equal((await join('other',player.eye)).seat,-1);
  const moved = await join('first',player.eye);
  assert.equal(moved.seat,0);
  assert.equal((await join('first',player.eye)).seat,-1,'old screen is no longer in control');
  assert.equal(app.rooms.get('watch').match.seats.filter(Boolean).length,1);
});

test('ping accepts only outstanding echoes, including a real zero ms sample', () => {
  const c = new Connection();
  assert.equal(c.state(0, true).label, '...');
  assert.equal(c.reply(12, 20), false);
  assert.deepEqual(c.probe(0), { type: 'ping', at: 0 });
  assert.equal(c.reply(0, 0), true);
  assert.equal(c.state(0, true).label, '0 MS');
  assert.equal(c.state(0, true).bars, 4);
  assert.equal(c.reply(0, 10), false);
  assert.equal(c.probe(500), null);
  c.probe(1000);
  c.reply(1000, 1100);
  assert.equal(c.rtt, 15);
  assert.equal(c.jitter, 15);
  c.snapshot(60, 1100);
  assert.equal(c.state(2200, true).label, 'STALLED');
  assert.equal(c.state(2200, false).label, 'OFFLINE');
  c.reset();
  assert.equal(c.samples, 0);
  assert.equal(c.rtt, null);
});
test('probes stay bounded under loss and queue congestion', () => {
  const c = new Connection();
  for (let n = 0; n < 60000; n += 100) c.probe(n);
  assert.ok(c.pending.size <= 6);
  assert.equal(c.probe(60000, false), null);
  assert.equal(c.state(60000, true, 8192).label, 'STALLED');
  c.reset();
  c.snapshot(0, 0);
  c.snapshot(2, 33.333, 60);
  assert.ok(c.arrivalJitter < 0.01);
  c.snapshot(4, 100, 60);
  assert.ok(c.arrivalJitter > 3);
});
test('presence uses verified AC handles, survives match reset and clears departed seats', async () => {
  const app = createRaxServer({ guests: true, 
    resolveHandleColors: async () => null,
    verifyIdentity: async (token) => {
      if (token === 'valid-test-token')
        return { handle: 'test_handle', sub: 'private-subject' };
      throw Error('not authenticated');
    },
  });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const url = `ws://127.0.0.1:${app.server.address().port}/play?room=names&protocol=${PROTOCOL}`;
  const clients = [];
  const wait = async (f) => {
    for (let i = 0; i < 100; i++) {
      if (f()) return;
      await delay(10);
    }
    throw Error('presence timeout');
  };
  try {
    const a = new WebSocket(url, {
      headers: { authorization: 'Bearer valid-test-token' },
    });
    clients.push(a);
    const messages = [];
    a.on('message', (raw) => messages.push(JSON.parse(raw)));
    await once(a, 'open');
    await wait(() =>
      messages.some(
        (m) => m.type === 'presence' && m.members[0]?.handle === 'test_handle',
      ),
    );
    assert.equal(messages[0].type, 'welcome');
    const b = new WebSocket(url);
    clients.push(b);
    await once(b, 'open');
    b.send(
      JSON.stringify({
        type: 'account',
        accessToken: 'invalid',
        handle: 'jeffrey',
      }),
    );
    await wait(
      () => app.rooms.get('names').members.filter(Boolean).length === 2,
    );
    await delay(30);
    assert.equal(app.rooms.get('names').members[1].handle, null);
    app.rooms.get('names').match.reset();
    assert.equal(app.rooms.get('names').members[0].handle, 'test_handle');
    a.send(JSON.stringify({ type: 'ping', at: 123.45 }));
    await wait(() =>
      messages.some((m) => m.type === 'pong' && m.at === 123.45),
    );
    assert.ok(!JSON.stringify(messages).includes('private-subject'));
    assert.ok(!JSON.stringify(messages).includes('valid-test-token'));
    b.close();
    await wait(
      () =>
        (messages.at(-1)?.type === 'presence' &&
          messages.at(-1).members.length === 1) ||
        app.rooms.get('names').members[1] === null,
    );
  } finally {
    for (const ws of clients) ws.terminate();
    await app.close();
  }
});

test('duplicate handle: a mirror watches until it takes the seat over; the older one watches and cannot play, build, or take a second slot', async () => {
  const app=createRaxServer({movementRTC:true,verifyIdentity:async token=>({handle:token==='another'?'another':'jeffrey',sub:'unused'}),resolveHandleColors:async()=>null});
  await app.ready;app.server.listen(0,'127.0.0.1');await once(app.server,'listening');
  const url=`ws://127.0.0.1:${app.server.address().port}/play?room=watch&mirror=1&protocol=${PROTOCOL}`;
  const sockets=[];const wait=async f=>{for(let i=0;i<200;i++){if(f())return;await delay(10);}throw Error('role timeout');};
  const connect=async token=>{const ws=new WebSocket(url,{headers:{authorization:'Bearer '+token}});ws.messages=[];ws.on('message',raw=>ws.messages.push(JSON.parse(raw)));sockets.push(ws);await once(ws,'open');return ws;};
  try {
    const a=await connect('same');await wait(()=>app.rooms.get('watch').members[0]?.handle==='jeffrey');
    const b=await connect('same');
    await wait(()=>b.messages.some(m=>m.type==='presence' && m.self?.canTakeBody));
    assert.equal(app.rooms.get('watch').match.seats.filter(Boolean).length,1);
    assert.equal(a.messages.some(m=>m.type==='role' && m.seat===-1),false);
    await wait(() => a.messages.some(m => m.seat === 0 && m.movementEpoch));
    const epoch = a.messages.findLast(m => m.seat === 0 && m.movementEpoch).movementEpoch;
    a.send(JSON.stringify({type:'movement-backup',epoch}));
    await wait(() => a.messages.some(m => m.type === 'movement-ticket'));
    const backup = new WebSocket(url.split('?')[0] + '?movement=backup');
    sockets.push(backup);
    await once(backup,'open');
    let ready;
    backup.once('message', raw => { ready = JSON.parse(raw).ready; });
    backup.send(a.messages.find(m => m.type === 'movement-ticket').ticket);
    await wait(() => ready === epoch);

    // The sockets can receive roles in either order. Hold back the new
    // tab's notification and check that the old one loses both paths.
    b.pause();
    b.send(JSON.stringify({type:'take-body'}));
    await wait(()=>a.messages.some(m=>m.type==='role'&&m.seat===-1));
    await wait(() => backup.readyState === WebSocket.CLOSED);
    assert.equal(b.messages.some(m => m.type==='role' && m.seat===0),false);
    assert.deepEqual([...app.rooms.get('watch').clients.values()].sort(),[-1,0]);
    assert.equal(app.rooms.get('watch').match.seats.filter(Boolean).length,1);
    a.send(JSON.stringify({type:'input',commands:[{seq:1,fwd:1,right:1,yaw:90,pitch:0,buttons:1}]}));
    a.send(JSON.stringify({type:'prompt',prompt:'build something'}));
    await wait(()=>a.messages.some(m=>m.error==='Spectators cannot build'));
    assert.equal(app.rooms.get('watch').match.seats[0].ack,0);
    b.resume();
    await wait(() => b.messages.some(m => m.type==='role' && m.seat===0));
    const role = b.messages.findLast(m => m.type === 'role');
    b.send(JSON.stringify({type:'input',epoch:role.movementEpoch,
      commands:[{seq:1,fwd:1,right:0,yaw:30,pitch:0}]}));
    await wait(() => app.rooms.get('watch').match.seats[0].ack===1);
    const c=await connect('another');await wait(()=>app.rooms.get('watch').members[1]?.handle==='another');
    assert.equal(app.rooms.get('watch').match.seats.filter(Boolean).length,2);
    a.close();await once(a,'close');assert.equal(app.rooms.get('watch').match.seats.filter(Boolean).length,2);
  } finally {for(const s of sockets)s.terminate();await app.close();}
});

test('two rooms and a late join receive identical process deadlines', async t => {
  const app = createRaxServer({ guests: true, listHandles: async () => [] });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  const clients = [];
  t.after(async () => { for (const ws of clients) ws.terminate(); await app.close(); });
  async function join(room) {
    const ws = new WebSocket('ws://' + host + '/play?protocol=' + PROTOCOL + '&room=' + room);
    clients.push(ws);
    const [raw] = await once(ws, 'message');
    const welcome = JSON.parse(raw);
    assert.equal(welcome.type, 'welcome');
    return { ws, timeline: welcome.lifecycle };
  }
  const nextNotice = ws => new Promise(resolve => {
    function read(raw) {
      const data = JSON.parse(raw);
      if (data.type !== 'restart') return;
      ws.off('message', read);
      resolve(data.lifecycle);
    }
    ws.on('message', read);
  });
  const a = await join('origin'), b = await join('studio');
  assert.equal(a.timeline.startAt, b.timeline.startAt);
  const notices = Promise.all([nextNotice(a.ws), nextNotice(b.ws)]);
  const closing = app.announceShutdown(400);
  const [first, second] = await notices;
  assert.deepEqual(first, second);
  await delay(40);
  const late = await join('origin');
  assert.deepEqual(late.timeline, first);
  const health = await (await fetch('http://' + host + '/health')).json();
  assert.equal(health.lifecycle.stopAt, first.stopAt);
  assert.equal(health.lifecycle.startAt, first.startAt);
  assert.ok(health.epoch < first.stopAt);
  await closing;
  assert.ok(Date.now() >= first.stopAt);
});

test('a datagram echo sets the room clock by the quicker trip and leaves the socket’s ping alone', () => {
  const c = new Connection();
  c.probe(0);
  assert.equal(c.reply(0, 120, 5060), true); // (the socket: 120 ms round, so the room is 5000 ahead)
  assert.equal(c.utcOffset, 5000);
  assert.equal(c.echo(1000, 1064, 6030), true); // (the lane: 64 ms round, a truer 4998)
  assert.equal(c.utcOffset, 4998);
  assert.equal(c.udpRtt, 64);
  assert.equal(c.rtt, 120);
  assert.equal(c.samples, 1);
  c.probe(2000);
  c.reply(2000, 2300, 7200); // (a slow socket trip after it changes nothing)
  assert.equal(c.utcOffset, 4998);
  for (const bad of [[10, 5, 1], [0, 6000, 1], [0, 50, NaN], [NaN, 50, 1]]) assert.equal(c.echo(...bad), false);
  c.reset();
  assert.equal(c.udpRtt, null);
});
