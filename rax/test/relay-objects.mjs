// Opt-in, two-host test of the regional Oskiewar carriers with an isolated Rax Match.
// Use Node 22+, synchronized host clocks and two fresh rooms (ow- + six letters + three digits).
// Start the authority and both players with the same HOST, ROOM_A and ROOM_B arguments:
//   node rax/test/relay-objects.mjs authority HOST ROOM_A ROOM_B
//   node rax/test/relay-objects.mjs player HOST ROOM_A 0
//   node rax/test/relay-objects.mjs player HOST ROOM_B 1  (second machine)
// HOST is relay-sfo.aesthetic.computer or session-server.aesthetic.computer.
// The game runs at 60 Hz. Each client checks the same 10 Hz object samples over
// ordered and unordered delivery. Production Rax uses a separate WebRTC input path.
import assert from 'node:assert/strict';
import dgram from 'node:dgram';
import { once } from 'node:events';
import { createHash } from 'node:crypto';
import { setTimeout as sleep } from 'node:timers/promises';

const [role, host, room, last] = process.argv.slice(2);
assert.ok(['authority', 'player'].includes(role));
assert.ok(['relay-sfo.aesthetic.computer', 'session-server.aesthetic.computer'].includes(host));
assert.match(room, /^ow-[a-z]{6}[0-9]{3}$/);
if (role === 'authority') {
  assert.match(last, /^ow-[a-z]{6}[0-9]{3}$/);
  assert.notEqual(room, last);
}
const END = 144;
const gapStats = (gaps) => {
  const sorted = gaps.slice().sort((a, b) => a - b);
  return {
    p95: Math.round(sorted[Math.ceil(sorted.length * 0.95) - 1] ?? 0),
    max: Math.round(sorted.at(-1) ?? 0),
  };
};
const deadline = setTimeout(() => {
  console.error('Relay test timed out');
  process.exit(1);
}, 60000);
const timers = [],
  sockets = [];
const every = (ms, fn) => timers.push(setInterval(fn, ms));
async function until(fn, label, ms = 20000) {
  const end = performance.now() + ms;
  while (!fn()) {
    if (performance.now() > end) throw Error(label);
    await sleep(10);
  }
}
// Keep the test publisher alive according to the relay's normal ghost policy.
function presence(seq) {
  const fighter = {
    name: 'PROBE',
    color: [0, 0, 0],
    x: 0,
    y: 0,
    z: 0,
    facing: 1,
    alive: true,
    grounded: true,
    ducking: false,
    blocking: false,
    score: 0,
    roundWins: 0,
    attack: '',
  };
  return {
    format: 'ac.oskiewar.live',
    version: 1,
    seq,
    at: Date.now(),
    phase: 'fight',
    fighters: [fighter, fighter],
    ball: { active: false, x: 0, y: 0, z: 0, radius: 1 },
    camera: { x: 0, y: 0, width: 12000 },
    round: { remainingMs: 3000, result: '' },
  };
}
async function link(id, receive) {
  const publisher = role === 'authority';
  const ws = new WebSocket(
    'wss://' +
      host +
      '/oskiewar-live?' +
      new URLSearchParams({ match: id, role: publisher ? 'publisher' : 'challenger', surface: 'probe' }),
  );
  sockets.push(ws);
  let offer,
    echo = false,
    closeCode;
  ws.onclose = (e) => {
    closeCode = e.code;
  };
  ws.onerror = () => {
    closeCode = 'error';
  };
  ws.onmessage = ({ data }) => {
    const m = JSON.parse(data);
    if (m.type === 'oskiewar:udp') offer = m.content;
    if (m.type === 'oskiewar:net') receive(m.content, false);
  };
  await until(() => offer || closeCode, 'no lane offer');
  assert.ok(offer, 'relay closed before offer: ' + closeCode);
  if (publisher) {
    let seq = 0;
    every(1500, () => {
      if (ws.readyState === 1)
        ws.send(JSON.stringify({ type: 'oskiewar:state', content: presence(++seq) }));
    });
  }
  const udp = dgram.createSocket('udp4');
  sockets.push(udp);
  udp.on('message', (data) => {
    const m = JSON.parse(data);
    if (m.u) echo = true;
    if (m.n) receive(m.n, true);
  });
  udp.connect(offer.port, offer.host || host);
  await once(udp, 'connect');
  const udpSend = (data) => udp.send(JSON.stringify({ k: offer.token, ...data }));
  const ping = () => udpSend({ t: Date.now() });
  ping();
  every(500, ping);
  await until(() => echo, 'no UDP echo for ' + id);
  return {
    fast: (packet) => udpSend({ n: packet }),
    ordered: (packet) => ws.send(JSON.stringify({ type: 'oskiewar:net', content: packet })),
  };
}

function command(seq, seat) {
  return {
    seq,
    fwd: 0,
    right: seq <= 45 ? 0.8 : seq <= 90 ? -0.8 : 0,
    yaw: seat ? 180 : 0,
    pitch: 12,
    buttons: 0,
    use: seq <= 90 || seq === 132,
    repeatUse: seq > 1 && seq <= 90,
    drop: seq === 132,
  };
}
async function player() {
  const seat = Number(last),
    digest = createHash('sha256');
  assert.ok(seat === 0 || seat === 1);
  let start,
    result,
    count = 0,
    lastTick = -1,
    newest = -1,
    stale = 0,
    longestFreshGap = null;
  const orderedPackets = new Map(),
    udpPackets = new Map();
  const latestAt = {},
    gaps = { ordered: [], udp: [], either: [] };
  function record(stream, now) {
    if (latestAt[stream] !== undefined) gaps[stream].push(now - latestAt[stream]);
    latestAt[stream] = now;
  }
  const lane = await link(room, (message, fast) => {
    const latestCopy = message.t === 'i' && message.objects;
    const p = latestCopy || message;
    if (p.t === 'start') start = p.at;
    if (p.t === 'objects') {
      const now = performance.now(),
        wire = JSON.stringify(p);
      if (fast) {
        record('udp', now);
        udpPackets.set(p.tick, wire);
      } else if (!latestCopy) {
        record('ordered', now);
        assert.ok(p.tick > lastTick, 'ordered ticks must advance');
        lastTick = p.tick;
        orderedPackets.set(p.tick, wire);
        digest.update(wire);
        count++;
      }
      if (p.tick > newest) {
        if (newest >= 0) {
          const ms = Math.round(now - latestAt.either);
          if (!longestFreshGap || ms > longestFreshGap.ms)
            longestFreshGap = { ms, fromTick: newest, toTick: p.tick, via: fast ? 'udp' : 'ordered' };
        }
        newest = p.tick;
        record('either', now);
      } else if (fast && p.tick < newest) stale++;
    }
    if (p.t === 'end') result = p;
  });
  const ready = () => lane.ordered({ t: 'ready' });
  ready();
  every(300, () => {
    if (!start) ready();
  });
  await until(() => start, 'no start from authority');
  const backup = [];
  for (let seq = 1; seq <= END; seq++) {
    await sleep(Math.max(0, start + ((seq - 1) * 1000) / 60 - Date.now()));
    const c = command(seq, seat);
    backup.push(c);
    // Stall both uplinks for seat zero for 400 ms, then deliver its ordered backlog.
    if (seat === 0 && seq >= 2 && seq < 26) continue; // includes first contact with the ball
    while (backup.length) lane.ordered({ t: 'backup', commands: backup.splice(0, 12) });
    // Drop every seventh UDP copy and delay every fifth.
    if (seq % 7) {
      const commands = seq > 1 ? [command(seq - 1, seat), c] : [c];
      setTimeout(() => lane.fast({ t: 'i', commands }), seq % 5 ? 0 : 60);
    }
  }
  await until(() => result, 'missing final state');
  assert.equal(digest.digest('hex'), result.digest);
  assert.equal(count, result.count);
  // Allow in-flight datagrams to arrive after the ordered end marker.
  await sleep(400);
  assert.ok(udpPackets.size > 0, 'no object datagrams received');
  for (const [tick, wire] of udpPackets)
    assert.equal(wire, orderedPackets.get(tick), 'object lanes disagree at tick ' + tick);
  assert.equal(newest, lastTick);
  const report = {
    count,
    udpCount: udpPackets.size,
    staleUdp: stale,
    longestFreshGap,
    gapMs: Object.fromEntries(Object.entries(gaps).map(([k, v]) => [k, gapStats(v)])),
  };
  lane.ordered({ t: 'verified', ...report });
  await sleep(200);
  console.log(JSON.stringify({ seat, ...report }));
}

async function authority() {
  const { Match, AUTO_CLIP, AUTO_SECONDS } = await import('../match.mjs');
  const { HZ } = await import('../world.mjs');
  const shotInterval = Math.round(HZ * AUTO_SECONDS);
  const { houseSmg } = await import('../armory.mjs');
  const { createBall } = await import('../ball.mjs');
  const { MovementInput } = await import('../movement-input.mjs');
  const m = new Match();
  m.join();
  m.join();
  m.phase = 'playing';
  m.nearOpponent = true;
  const guns = [0, 1].map((i) => houseSmg({ id: 'probe-' + i, x: i ? -2 : 2, z: i ? 4 : -4 }));
  m.setObjects(guns);
  guns.forEach((gun, i) => Object.assign(m.seats[i].player, { x: gun.x, z: gun.z, yaw: i ? 180 : 0 }));
  for (let i = 0; i < 16; i++) m.step();
  assert.ok(guns.every((g, i) => m.held(i)?.id === g.id));
  const ball = createBall({
    start: { room: 'probe', x: 0.9, z: -4 },
    neighbours: () => ({}),
    bodies: () => m.ballBodies(),
  });
  const seats = guns.map(() => ({
    input: new MovementInput(),
    udp: 0,
    early: 0,
    shots: [],
    ready: false,
    verified: null,
  }));
  let accepting = false;
  const lanes = await Promise.all(
    [room, last].map((id, i) =>
      link(id, (p, fast) => {
        const s = seats[i];
        if (p.t === 'ready') s.ready = true;
        if (p.t === 'verified') s.verified = p;
        if (!accepting || !['backup', 'i'].includes(p.t) || !Array.isArray(p.commands)) return;
        const tail = () => m.seats[i].queue.at(-1)?.seq ?? m.seats[i].ack;
        const before = tail();
        s.input.receive(m, i, 1, p.commands, fast);
        if (fast) {
          s.udp++;
          if (tail() > before) s.early++;
        }
      }),
    ),
  );
  await until(() => seats.every((s) => s.ready), 'missing test seat');
  accepting = true;
  const start = Date.now() + 1800;
  for (const lane of lanes) lane.ordered({ t: 'start', at: start });
  const digest = createHash('sha256'),
    q = (n) => Math.round(n * 100);
  let count = 0,
    crossed = false,
    maxBallSpeed = 0,
    firstKickAck = null,
    thrown = 0,
    concurrent = false,
    movingRounds = false;
  const prior = new Map(),
    sendGaps = [];
  let sentAt,
    maxBytes = 0,
    strafingFire = [0, 0];
  for (let frame = 0; frame < END + 120; frame++) {
    await sleep(Math.max(0, start + (frame * 1000) / 60 - Date.now()));
    m.step();
    ball.step();
    if (ball.kicked && firstKickAck === null) firstKickAck = m.seats[0].ack;
    for (const e of m.events.filter((e) => e.tick === m.tick)) {
      if (e.type === 'shot') {
        seats[e.seat].shots.push(m.tick);
        if (Math.abs(m.seats[e.seat].player.vx) > 0.1) strafingFire[e.seat]++;
      }
      if (e.type === 'throw') thrown++;
    }
    const snap = m.snapshot(),
      players = snap.players.slice(0, 2);
    crossed ||= players[0].x < players[1].x;
    concurrent ||= [0, 1].every((i) => snap.bullets.some((b) => b.owner === i));
    for (const b of snap.bullets) {
      const last = prior.get(b.id);
      if (last && Math.hypot(b.x - last.x, b.z - last.z) > 0.01) movingRounds = true;
      prior.set(b.id, b);
    }
    maxBallSpeed = Math.max(maxBallSpeed, Math.hypot(ball.ball.vx, ball.ball.vz));
    if (frame % 6 === 0) {
      const xyz = (p) => [q(p.x), q(p.y), q(p.z)];
      const packet = {
        t: 'objects',
        tick: m.tick,
        players: players.map(xyz),
        ball: xyz(ball.ball),
        items: snap.items.map((it) => [it.id, it.holder, ...xyz(it)]),
        bullets: snap.bullets.map((b) => [b.id, b.owner, ...xyz(b)]),
      };
      const bytes = Buffer.byteLength(JSON.stringify(packet));
      maxBytes = Math.max(maxBytes, bytes);
      assert.ok(bytes < 1100, 'keep object datagrams below the path MTU with their envelope');
      const now = performance.now();
      if (sentAt !== undefined) sendGaps.push(now - sentAt);
      sentAt = now;
      digest.update(JSON.stringify(packet));
      count++;
      for (const lane of lanes) {
        // The relay routes its transient 'i' envelope to the peer's UDP lane.
        lane.fast({ t: 'i', objects: packet });
        lane.ordered(packet);
      }
    }
  }
  accepting = false;
  const end = { t: 'end', count, digest: digest.digest('hex') };
  for (const lane of lanes) lane.ordered(end);
  await until(() => seats.every((s) => s.verified), 'client did not confirm object stream');
  const shots = seats.map((s) => s.shots),
    acks = m.seats.slice(0, 2).map((s) => s.ack);
  console.log(
    JSON.stringify({
      host,
      maxBytes,
      authorityGapMs: gapStats(sendGaps),
      strafingFire,
      shots: shots.map((s) => s.length),
      firstShotTick: shots.map((s) => s[0]),
      sharedFireTicks: shots[0].filter((t) => shots[1].includes(t)).length,
      acks,
      crossed,
      concurrent,
      movingRounds,
      maxBallSpeed,
      firstKickAck,
      thrown,
      udpReceived: seats.map((s) => s.udp),
      udpAdvanced: seats.map((s) => s.early),
      verified: seats.map((s) => s.verified),
    }),
  );
  assert.deepEqual(acks, [END, END]);
  assert.ok(crossed && concurrent && movingRounds && maxBallSpeed > 1);
  for (let i = 0; i < 2; i++) {
    assert.ok(seats[i].udp > 0);
    assert.equal(shots[i].length, Math.ceil(90 / shotInterval), 'all confirmed rounds must fire');
    assert.ok(shots[i].every((at, n) => !n || at - shots[i][n-1] >= shotInterval), 'SMG fire rate');
    assert.equal(AUTO_CLIP - m.items.get(guns[i].id).ammo, shots[i].length);
  }
  assert.ok(firstKickAck >= 2, 'contact was recovered after the uplink stall');
  assert.equal(thrown, 2);
  assert.ok(strafingFire.every((n) => n > 0));
}
try {
  if (role === 'authority') await authority();
  else await player();
} finally {
  clearTimeout(deadline);
  for (const t of timers) clearInterval(t);
  for (const s of sockets) s.close();
}
