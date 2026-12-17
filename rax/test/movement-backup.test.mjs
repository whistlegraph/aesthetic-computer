import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';
import { movementStandby } from '../movement-standby.mjs';
import { movementChannel } from '../movement-channel.mjs';

const command = seq => ({ seq, fwd: 1, right: 0, yaw: 20, pitch: 0 });
const until = async predicate => {
  const end = Date.now() + 3500;
  while (Date.now() < end) {
    const found = predicate();
    if (found) return found;
    await delay(8);
  }
  throw Error('expected an event on the movement connection');
};

async function server(t) {
  const app = createRaxServer({ guests: true, movementRTC: true, listHandles: async () => [] });
  const clients = [];
  t.after(async () => {
    for (const ws of clients) ws.terminate();
    await app.close();
  });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const url = `ws://127.0.0.1:${app.server.address().port}/play?`;
  const open = async query => {
    const ws = new WebSocket(url + query);
    clients.push(ws);
    ws.packets = [];
    ws.on('message', raw => ws.packets.push(JSON.parse(raw)));
    ws.packet = type => ws.packets.findLast(p => p.type === type);
    ws.write = data => ws.send(JSON.stringify(data));
    await once(ws, 'open');
    return ws;
  };
  const join = async (watch = false) => {
    const ws = await open('room=origin&protocol=' + PROTOCOL + (watch ? '&watch=1' : ''));
    const { seat, movementEpoch: epoch, movementRecovery, room } = await until(() => ws.packet('welcome'));
    assert.equal(movementRecovery, 1);
    assert.equal(seat < 0, watch);
    const r = app.rooms.get(room);
    const primary = [...r.clients].find(([, s]) => s === seat)[0];
    const request = () => ws.write({ type: 'movement-backup', epoch });
    return { ws, epoch, room: r, primary, seat, request };
  };
  return { join, connect: () => open('movement=backup') };
}

test('one seated backup carries only its owner’s movement and nearby poses during a stale stream', async t => {
  const { join, connect } = await server(t);
  const { ws, primary, room, seat, epoch, request } = await join();
  const other = await join(), third = await join();
  request();
  const grant = await until(() => ws.packet('movement-ticket'));
  assert.equal(grant.epoch, epoch);
  assert.equal(grant.ticket.length, 36);
  const backup = await connect(), duplicate = await connect();
  backup.send(grant.ticket);
  await until(() => backup.packets[0]?.ready === epoch);
  assert.equal(backup.extensions, '');
  duplicate.send(grant.ticket);
  await until(() => duplicate.readyState === WebSocket.CLOSED);
  assert.equal(room.clients.size, 3);
  assert.equal(other.ws.packet('movement-ticket'), undefined);
  const send = (seq, extra = {}) => backup.write({ type: 'input', epoch, in: room.key, seen: 0,
    commands: [command(seq)], ...extra });
  send(1, {epoch: epoch + 1});
  send(1, {in: 'another'});
  send(1, {type: 'ping', at: 0});
  send(1, {commands: [command(1), ...Array(12).fill(command(2))]});
  send(2);
  const gap = await until(() => backup.packets.find(p => p.missing));
  assert.equal(gap.movementAck, 0);
  assert.equal(room.match.seats[seat].ack, 0);
  send(1);
  const correction = await until(() => backup.packets.find(p => p.acks?.[seat] === 2));
  assert.equal(correction.epoch, epoch);
  assert.equal(correction.room, room.key);
  assert.deepEqual(correction.bodies.map(row => row[0]).sort(), [other.seat, third.seat].sort());
  assert.ok(correction.players[seat]);
  assert.ok(!backup.packets.some(p => p.type), 'never carries a welcome, pong, or full snapshot');
  assert.equal(room.match.seats[other.seat].ack, 0);
  ws.write({type: 'input', epoch, commands: [command(1), command(2)]});
  const body = room.match.seats[seat];
  await until(() => ws.packet('snapshot')?.tick > correction.tick + 3);
  assert.equal(body.ack, 2);
  assert.equal(body.queue.length, 0);
  room.send(primary, {type: 'role', seat: -1});
  await until(() => backup.readyState === WebSocket.CLOSED);
  assert.equal(primary.movementBackup, null);
  assert.equal(primary.movementEpoch, epoch + 1);
});

test('spectators cannot request a ticket, and losing the primary closes its backup', async t => {
  const { join, connect } = await server(t);
  const player = await join(), watcher = await join(true);
  watcher.request();
  watcher.ws.write({ type: 'ping', at: 1 });
  await until(() => watcher.ws.packet('pong'));
  assert.equal(watcher.ws.packet('movement-ticket'), undefined);
  player.request();
  const grant = await until(() => player.ws.packet('movement-ticket'));
  const backup = await connect();
  backup.send(grant.ticket);
  await until(() => backup.packets[0]?.ready);
  player.ws.close();
  await until(() => backup.readyState === WebSocket.CLOSED);
  assert.equal(watcher.ws.readyState, WebSocket.OPEN);
});

test('a new epoch revokes a pending grant before the extra socket binds', async t => {
  const { join, connect } = await server(t);
  const { ws, primary, room, request } = await join();
  request();
  const grant = await until(() => ws.packet('movement-ticket'));
  const backup = await connect();
  room.send(primary, { type: 'role', seat: -1 });
  backup.send(grant.ticket);
  await until(() => backup.readyState === WebSocket.CLOSED);
  assert.equal(backup.packets.length, 0);
  assert.equal(primary.movementTicket, undefined);
});

test('standby strips private URLs, waits for a matching ticket, and cancels stale callbacks', t => {
  t.mock.timers.enable({ apis: ['setTimeout'] });
  const sent = [], sockets = [], heard = [];
  const primary = { url: 'wss://example.test/rax/play?room=x&passage=private', readyState: 1,
    send: text => sent.push(JSON.parse(text)) };
  const standby = movementStandby(primary, packet => heard.push(packet), class {
    constructor(url) { sockets.push(this); this.url = url.href; this.readyState = 1; }
    send(data) { this.grant = data; }
    close() { this.readyState = 3; this.onclose(); }
  });
  const ticket = 'x'.repeat(36);
  standby.start(2);
  standby.ticket({epoch: 2, ticket});
  assert.equal(sockets.length, 0);
  t.mock.timers.tick(2000);
  assert.deepEqual(sent, [{type: 'movement-backup', epoch: 2}]);
  standby.ticket({epoch: 1, ticket});
  assert.equal(sockets.length, 0);
  standby.ticket({epoch: 2, ticket});
  const ws = sockets[0];
  assert.equal(ws.url, 'wss://example.test/rax/play?movement=backup');
  ws.onopen();
  assert.equal(ws.grant, ticket);
  assert.equal(standby.current(), null);
  ws.onmessage({ data: '{"ready":2}' });
  assert.equal(standby.current(), ws);
  standby.start(0);
  ws.onmessage({ data: '{"epoch":2,"acks":[2],"players":[{}]}' });
  assert.deepEqual(heard, []);
  t.mock.timers.tick(60000);
  assert.equal(sent.length, 1);
  assert.equal(standby.current(), null);
});

test('disabled or older servers and spectators never request a standby', t => {
  t.mock.timers.enable({ apis: ['setTimeout'] });
  const primary = { readyState: 1, send: () => assert.fail('unexpected signaling') };
  const lane = movementChannel(primary, () => false, null, { Socket: WebSocket });
  lane.start(true);
  t.mock.timers.tick(60000);
  lane.start(false, 1);
  t.mock.timers.tick(60000);
  lane.close();
});
