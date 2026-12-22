import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';
import { routeRace, RACE_HOSTS } from '../route-race-client.mjs';
import { WireWatch, wireRow, wireSummary, relaySummary } from '../wire.mjs';
import { MovementInput } from '../movement-input.mjs';
import { Match } from '../match.mjs';

const until = async (test, expected) => {
  const until = Date.now() + 3500;
  while (Date.now() < until) {
    if (test()) return;
    await delay(10);
  }
  assert.fail(expected);
};

test('two relays race a single seat, ordered input and snapshots survive late copies and resets', async (t) => {
  const apps = [],
    sockets = [];
  const listen = async (options) => {
    const app = createRaxServer({ guests: true, listHandles: async () => [], ...options });
    apps.push(app);
    await app.ready;
    app.server.listen(0, '127.0.0.1');
    await once(app.server, 'listening');
    app.url = 'ws://127.0.0.1:' + app.server.address().port;
    return app;
  };
  function connect(url) {
    const ws = new WebSocket(url, { origin: 'https://rax.ac' });
    sockets.push(ws);
    ws.on('error', () => {});
    return ws;
  }
  let race;
  t.after(async () => {
    race?.close();
    for (const s of sockets) s.terminate();
    for (const app of apps.reverse()) await app.close();
  });
  const hosts = ['kc.rax.ac', 'mia.rax.ac'],
    regions = new Map();
  for (const host of hosts)
    regions.set(
      host,
      await listen({
        onlyRooms: [host.split('.')[0]],
        linkFrom: ['127.0.0.1'],
        origins: ['rax.ac'],
      }),
    );
  const home = await listen({
    movementRTC: true,
    raceHosts: hosts,
    origins: ['rax.ac'],
    linkURL: (host) => regions.get(host).url + '/link',
  });
  // A browser cannot impersonate home, even from an allowed link IP.
  const fake = connect(regions.get(hosts[0]).url + '/link?race=1');
  await until(() => fake.readyState === WebSocket.CLOSED, 'browser feed rejected');
  const url = home.url + '/play?room=' + STAGE + '&protocol=' + PROTOCOL;
  const player = connect(url);
  let welcome,
    latest = -1;
  const ordered = new Map(),
    copies = new Map(),
    paths = new Map();
  function accept(m, source) {
    race.heard(source, m.tick, performance.now());
    if (m.tick > latest) latest = m.tick;
  }
  race = routeRace(
    player,
    (m, host) => {
      copies.set(m.tick, m);
      accept(m, host);
    },
    {
      connect: (host) => {
        const ws = connect(regions.get(host).url + '/race');
        paths.set(host, ws);
        return ws;
      },
    },
  );
  player.on('message', (raw) => {
    const m = JSON.parse(raw);
    if (m.type === 'welcome') welcome = m;
    if (m.type === 'snapshot') {
      ordered.set(m.tick, m);
      accept(m, 'ws');
    }
  });
  await until(() => welcome, 'seated welcome');
  assert.deepEqual(welcome.raceHosts, hosts);
  const watcher = connect(url + '&watch=1');
  let observer;
  watcher.on('message', (raw) => {
    const m = JSON.parse(raw);
    if (m.type === 'welcome') observer = m;
  });
  await until(() => observer, 'observer welcome');
  assert.equal(observer.raceHosts, undefined);
  const { seat, movementEpoch: epoch } = welcome;
  // No state or control is granted before a valid primary claims this socket.
  const unbound = connect(regions.get(hosts[0]).url + '/race');
  const [hello] = await once(unbound, 'message');
  const { id } = JSON.parse(hello);
  assert.equal(id.length, 36);
  let leaked = false;
  unbound.on('message', () => {
    leaked = true;
  });
  watcher.send(JSON.stringify({ type: 'race-bind', host: hosts[0], id, epoch: observer.movementEpoch }));
  player.send(JSON.stringify({ type: 'race-bind', host: hosts[0], id, epoch: epoch + 1 }));
  race.start([...hosts, 'invalid.example'], epoch);
  await until(() => hosts.every((host) => race.status()[host]?.received > 2), 'both relays received snapshots');
  assert.equal(paths.size, 2);
  assert.equal(leaked, false);
  unbound.terminate();
  const tick = [...copies.keys()].find((k) => ordered.has(k));
  assert.deepEqual(copies.get(tick), ordered.get(tick));
  const room = home.rooms.get(STAGE),
    body = room.match.seats[seat];
  assert.equal(room.clients.size, 2);
  for (const region of regions.values()) assert.equal(region.rooms.has(STAGE), false);
  const [primary] = room.clients.keys(),
    original = primary.send.bind(primary);
  const held = [];
  primary.send = (text, ...options) => {
    if (JSON.parse(text).type === 'snapshot') held.push([text, ...options]);
    else original(text, ...options);
  };
  const command = (seq) => ({
    type: 'input',
    epoch,
    in: STAGE,
    commands: [{ seq, fwd: 1, right: 0, yaw: 10, pitch: 1, fire: true, use: true }],
  });
  const first = JSON.stringify(command(1)),
    second = JSON.stringify(command(2));
  const apply = room.match.input.bind(room.match),
    accepted = [];
  room.match.input = (who, commands) => {
    const active = apply(who, commands);
    if (active) accepted.push(...commands.filter((c) => c.fire).map((c) => c.seq));
    return active;
  };
  const a = paths.get('kc.rax.ac'), b = paths.get('mia.rax.ac');
  a.send(JSON.stringify({ ...command(1), epoch: epoch + 1 }));
  a.send(JSON.stringify({ ...command(1), in: 'east' }));
  a.send(second);
  await delay(70);
  assert.equal(body.ack, 0);
  race.flush(epoch, STAGE, command(1).commands, (c) => c);
  await until(() => body.ack === 2 && copies.get(latest)?.acks[seat] === 2, 'regional input repaired the gap');
  assert.ok(held.length);
  assert.ok(hosts.some((h) => race.status()[h].wins > 0));
  player.send(first);
  player.send(second);
  primary.send = original;
  for (const args of held) original(...args);
  await until(() => hosts.some((h) => race.status()[h].maxLeadMs > 20), 'paired lead');
  const relays = race.takeRelays();
  player.send(JSON.stringify({ type: 'wire-pace', ms: 5000, relays }));
  watcher.send(JSON.stringify({ type: 'wire-pace', ms: 5000, relays }));
  await until(() => !player.bufferedAmount && !watcher.bufferedAmount, 'reports sent');
  const wireURL = home.url.replace('ws:', 'http:') + '/wire';
  const getWire = async () => (await fetch(wireURL)).json();
  let report = await getWire();
  for (let i = 0; i < 30 && report.rowCount < 2; i++) {
    await delay(10);
    report = await getWire();
  }
  assert.equal(report.rowCount, 2);
  assert.deepEqual(report.pages.find(p => p.kind === 'seat').relays, report.relays);
  assert.equal(report.pages.find(p => p.kind === 'watch').relays, undefined);
  assert.ok(hosts.every(h => report.relays[h].paired > 0));
  assert.ok(hosts.some(h => report.relays[h].maxLeadMs > 20));
  const brief = await (await fetch(wireURL + '?rows=0')).json();
  assert.deepEqual(brief.relays, report.relays);
  assert.equal(brief.rows, undefined);
  assert.equal(body.ack, 2);
  assert.equal(body.queue.length, 0);
  assert.deepEqual(accepted, [1, 2]);
  a.terminate();
  b.send(JSON.stringify(command(3)));
  await until(() => body.ack === 3, 'Miami still delivers when Kansas City disconnects');
  room.send(primary, { type: 'role', seat, role: 'player' });
  await until(() => b.readyState === WebSocket.CLOSED, 'old seat routes revoked');
  player.send(JSON.stringify(command(4)));
  await delay(50);
  assert.equal(body.ack, 3);
  player.send(JSON.stringify({ ...command(4), epoch: epoch + 1 }));
  await until(() => body.ack === 4, 'ordered connection still works');
});

test('slow routes sample, then a competitive tick restores full delivery', () => {
  const sent = [],
    host = RACE_HOSTS[0];
  const socket = { readyState: 1, send: (text) => sent.push(text), close() {} };
  const r = routeRace({ readyState: 1, send() {} }, () => {}, { connect: () => socket });
  r.start([host], 7);
  const deliver = (m) => socket.onmessage({ data: JSON.stringify(m) });
  deliver({ id: 'x'.repeat(36) });
  deliver({ ready: true });
  for (let tick = 1; tick <= 60; tick++) {
    r.heard('ws', tick, 20 * tick);
    r.heard(host, tick, 20 * tick + 55);
  }
  assert.deepEqual(sent, ['sample']);
  const pending = Array.from({ length: 8 }, (_, i) => ({ seq: i + 15 }));
  r.flush(7, STAGE, pending, (c) => c);
  assert.deepEqual(JSON.parse(sent.pop()).commands, pending);
  r.heard(host, 90, 1800);
  r.heard('ws', 90, 1840);
  r.heard('udp', 89, 1900);
  assert.deepEqual(sent, ['sample', 'race']);
  assert.equal(r.status()[host].wins, 1);
  assert.equal(r.status()[host].meanLeadMs, 40);
  assert.equal(r.status().udp.wins, 0);
  assert.deepEqual(r.takeRelays()[host], {
    received: 61, sampled: 1, first: 1, paired: 61, beats: 1, leadMs: 40, maxLeadMs: 40,
  });
  r.close();
});

test('both relays can beat the ordered copy even if UDP wins, without double-counting or averaging rates', () => {
  const mia = 'mia.rax.ac', kc = 'kc.rax.ac', raceHosts = [mia, kc];
  const race = routeRace({ readyState: 1 }, () => {}, { connect: () => ({ close() {} }) });
  const wire = new WireWatch(() => 0);
  const read = at => wireRow(wire.tick(at, race), { session: 'page', at, raceHosts });
  race.start(raceHosts, 1);
  race.heard('udp', 1, 1);
  race.heard(mia, 1, 2.5);
  race.heard(mia, 1, 5);
  race.heard(kc, 1, 8);
  race.heard('ws', 1, 12);
  race.heard('ws', 1, 40);
  race.heard(mia, 2, 4995);
  assert.equal(wire.tick(4999, race), null);
  const a = read(5000);
  assert.deepEqual(a.relays[mia], { received: 2, sampled: 0, first: 1, paired: 1, beats: 1, leadMs: 9.5, maxLeadMs: 9.5 });
  assert.equal(a.relays[kc].leadMs, 4);
  assert.equal(a.relays[kc].first, 0);
  race.heard('ws', 2, 5015);
  race.heard('ws', 3, 5020);
  race.heard(mia, 3, 5020); // tie
  race.heard(kc, 3, 5030);
  race.heard('udp', 5, 5060); // both copies of 4 are stale
  race.heard(mia, 4, 5061);
  race.heard('ws', 4, 5065);
  race.heard('ws', 5, 5066); // no matching relay
  const b = read(10000);
  assert.equal(b.relays[mia].paired, 3);
  assert.equal(b.relays[mia].first, 0);
  assert.equal(b.relays[mia].leadMs, 24);
  const summary = relaySummary([a, b, { ms: 5000 }]);
  assert.deepEqual(wireSummary([a, b])[0].relays, summary);
  assert.deepEqual(summary[mia], { received: 4, sampled: 0, first: 1, paired: 4, beats: 3, beatPct: 75, meanLeadMs: 11.17, maxLeadMs: 20 });
  assert.equal(summary[kc].beatPct, 50);
  assert.equal(summary[kc].meanLeadMs, 4);
  assert.equal(race.status()[mia].wins, 1, 'browser totals survive a report');
  race.close();
});

test('reports never pair across seats or hidden tabs, and a missing copy is not a loss', () => {
  const page = new EventTarget(), host = 'mia.rax.ac';
  const race = routeRace({ readyState: 1 }, () => {}, { page, connect: () => ({ close() {} }) });
  race.start([host], 1);
  race.heard(host, 1, 5);
  const { [host]: r } = relaySummary([{ relays: race.takeRelays() }]);
  assert.equal(r.first, 1);
  assert.equal(r.beatPct, null);
  assert.equal(r.meanLeadMs, null);
  race.start([host], 2);
  race.heard('ws', 1, 20);
  assert.equal(race.takeRelays()[host].paired, 0);
  race.heard('ws', 2, 25);
  race.heard(host, 2, 30);
  const loss = relaySummary([{ relays: race.takeRelays() }])[host];
  assert.equal(loss.beatPct, 0);
  assert.equal(loss.meanLeadMs, null);
  page.hidden = true;
  page.dispatchEvent(new Event('visibilitychange'));
  assert.equal(race.takeRelays(), undefined);
  page.hidden = false;
  page.dispatchEvent(new Event('visibilitychange'));
  race.heard(host, 1, 50);
  assert.equal(race.takeRelays()[host].paired, 0);
  race.start([], 3);
  assert.equal(race.takeRelays(), undefined);
  race.close();
});

test('wire only retains bounded relay metrics from offered routes', () => {
  const host = 'mia.rax.ac', options = { raceHosts: [host] };
  const sample = { received: 5, sampled: 1, first: 1, paired: 5, beats: 2, leadMs: 12, maxLeadMs: 7 };
  const data = { ms: 5000, relays: { [host]: { ...sample, note: 'discard' }, 'unoffered.example': sample } };
  assert.equal(wireRow(data).relays, undefined);
  assert.deepEqual(wireRow(data, options).relays, { [host]: sample });
  for (const invalid of [{ paired: 1 }, { beats: -1 }, { received: 1e9 }, { sampled: '1' },
    { leadMs: Infinity }, { maxLeadMs: -1 }, { first: 6 }, { maxLeadMs: 4 }, { beats: 1.2 }]) {
    data.relays[host] = { ...sample, ...invalid };
    assert.equal(wireRow(data, options).relays, undefined);
  }
});

test('a break in snapshots wakes sampling immediately, an old epoch cannot send', () => {
  const sent = [],
    host = RACE_HOSTS[0];
  const socket = { readyState: 1, send: (text) => sent.push(text), close() {} };
  const r = routeRace({ readyState: 1, send() {} }, () => {}, { connect: () => socket });
  r.start([host], 9);
  socket.onmessage({ data: JSON.stringify({ id: 'x'.repeat(36) }) });
  socket.onmessage({ data: JSON.stringify({ ready: true }) });
  for (let tick = 1; tick <= 60; tick++) {
    r.heard('ws', tick, 20 * tick);
    r.heard(host, tick, 20 * tick + 50);
  }
  const gap = { lastSnapshot: performance.now() - 80, rtt: 20 };
  r.flush(8, STAGE, [{ seq: 3 }], (c) => c, gap);
  assert.deepEqual(sent, ['sample']);
  r.flush(9, STAGE, [{ seq: 4 }], (c) => c, gap);
  assert.equal(sent[1], 'race');
  assert.deepEqual(JSON.parse(sent[2]).commands, [{ seq: 4 }]);
  r.close();
});

function relayForTest(t, limitStalledReplay) {
  const packets = [];
  const ws = {
    readyState: 1, bufferedAmount: 0, close() {},
    send(text) {
      const { commands } = JSON.parse(text);
      assert.ok(Buffer.byteLength(text) <= 3500 && commands.length <= 12);
      packets.push(commands);
    },
  };
  const race = routeRace({ readyState: 1, send() {} }, () => {}, { connect: () => ws, limitStalledReplay });
  t.after(() => race.close());
  race.start([RACE_HOSTS[0]], 1);
  ws.onmessage({ data: JSON.stringify({ id: 'x'.repeat(36) }) });
  ws.onmessage({ data: JSON.stringify({ ready: true }) });
  const flush = (pending, lastSnapshot) => race.flush(1, STAGE, pending, (c) => c, { lastSnapshot, rtt: 90 });
  return { ws, flush, packets };
}

const walking = (seq) => ({ seq, yaw: 0, pitch: 0, fwd: 1, right: 0 });

test('FF1 relay probes a stalled link without starving new commands', (t) => {
  let now = 0;
  t.mock.method(performance, 'now', () => now);
  const { flush, packets } = relayForTest(t, true);
  const pending = [];
  for (let seq = 1; seq <= 180; seq++) {
    now = seq * 1000 / 60;
    pending.push(walking(seq));
    flush(pending, 0);
  }
  const copies = packets.flat().map((c) => c.seq);
  assert.deepEqual([...new Set(copies)], pending.map((c) => c.seq));
  assert.ok(copies.length > 180 && copies.length <= 192);
  assert.ok(copies.filter((n) => n === 1).length > 1);
});

test('FF1 relay refills missing commands in order after a blackout and respects socket pressure', (t) => {
  let now = 0;
  t.mock.method(performance, 'now', () => now);
  const { ws, flush, packets } = relayForTest(t, true);
  const pending = [], match = new Match(), seat = match.join(), receiver = new MovementInput();
  const direct = new Match();
  assert.equal(direct.join(), seat);
  const body = match.seats[seat];
  for (let tick = 1; tick <= 180; tick++) {
    now = tick * 1000 / 60;
    const input = walking(tick);
    pending.push(input);
    direct.input(seat, [input]);
    direct.step();
    while (pending[0]?.seq <= body.ack) pending.shift();
    // Establish the seat before the outage. The match starts accruing
    // simulation time only when the first input arrives.
    const blackout = tick > 5 && tick <= 125;
    ws.bufferedAmount = tick === 126 ? 5000 : 0;
    flush(pending, blackout ? 5 * 1000 / 60 : now);
    if (tick === 126) assert.equal(packets.length, 0);
    assert.ok(packets.length <= 2);
    for (const batch of packets.splice(0)) {
      if (blackout) continue;
      receiver.receive(match, seat, 1, batch, 'race');
    }
    match.step();
    assert.ok(body.ack <= tick);
    if (tick === 126) assert.equal(body.ack, 5);
  }
  assert.equal(body.ack, 180);
  assert.equal(body.queue.length, 0);
  assert.equal(receiver.waiting.size, 0);
  assert.deepEqual(body.player, direct.seats[seat].player);
});

test('FF1 repairs a second gap once snapshots and acknowledgements have resumed', (t) => {
  let now = 0;
  t.mock.method(performance, 'now', () => now);
  const { flush, packets } = relayForTest(t, true);
  const pending = Array.from({ length: 36 }, (_, i) => walking(i + 1));
  for (const time of [0, 20, 40, 300]) {
    now = time;
    flush(pending, 0);
  }
  assert.deepEqual(packets.at(-1), [walking(1)]);
  now = 310;
  flush(pending, now);
  // The first batch made it through, but the second went missing.
  const remaining = pending.slice(12);
  now = 327;
  flush(remaining, now);
  packets.length = 0;
  now = 451;
  flush(remaining, now);
  assert.equal(packets.length, 0);
  now = 453;
  flush(remaining, now);
  assert.deepEqual(packets.flat(), remaining);
});

test('default routes and a live FF1 snapshot stream retain full input repair', (t) => {
  let now = 0;
  t.mock.method(performance, 'now', () => now);
  const normal = relayForTest(t);
  const ff1 = relayForTest(t, true);
  const pending = Array.from({ length: 24 }, (_, i) => walking(i + 1));
  for (const time of [0, 16, 300, 316]) {
    now = time;
    normal.flush(pending, 0);
    ff1.flush(pending, now);
  }
  for (const { packets } of [normal, ff1]) assert.deepEqual(packets.flat(), [...pending, ...pending]);
});
