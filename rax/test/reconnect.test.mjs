import assert from 'node:assert/strict';
import { test } from 'node:test';
import { setImmediate as flush } from 'node:timers/promises';
import { RoomRecovery, reachability } from '../reconnect.mjs';
import { Connection } from '../connection.mjs';
import { noSignalFrame, reconnectLines, reconnectNotice, SIGNAL } from '../no-signal.mjs';

const healthy = () => Response.json({name:'rax', revision:'1234567890'});
const ac = () => Response.json({service:'lith'});
const offline = () => { throw Error('network lost'); };

function fixture(t, { health = healthy, links = ac, paused, rejoin } = {}) {
  t.mock.timers.enable({ apis:['setTimeout','Date'] });
  const calls = { expired:0, health:0, links:0, rejoins:[] };
  const room = new RoomRecovery({
    health:'/health', now:Date.now, paused, log() {},
    request(url, options) {
      if (url === '/health') { calls.health++; return health(options); }
      calls.links++;
      return links(url, options);
    },
    rejoin(info, current) {
      calls.rejoins.push(info);
      if (rejoin) return rejoin(current);
      watch();
    },
  });
  t.after(() => room.stop());
  const watch = () => room.watch(() => { calls.expired++; room.lost(true); });
  watch();
  return { room, calls, watch, async tick(ms) { t.mock.timers.tick(ms); await flush(); } };
}

test('a brief gap clears on a fresh picture and a healthy game needs no checks', async t => {
  const {room, calls, tick} = fixture(t);
  for (let i = 0; i < 12; i++) {
    room.picture(Date.now());
    await tick(1000);
  }
  assert.equal(calls.links, 0);
  assert.equal(calls.health, 0);
  await tick(2000);
  assert.equal(room.down, true);
  assert.equal(room.links.ac, 'online');
  room.picture(Date.now());
  assert.equal(room.down, false);
  assert.equal(room.links, null);
  await tick(2900);
  assert.equal(calls.expired, 0);
});

test('progressively older room updates cannot keep the game alive indefinitely', async t => {
  const {room, calls, tick} = fixture(t);
  const c = new Connection();
  for (let i=0; i<32 && !calls.expired; i++) {
    c.snapshot(i*3, Date.now(), 60, 500000 + i*50);
    room.picture(Date.now(), c.snapshotLag);
    await tick(250);
  }
  assert.equal(c.state(Date.now(),true).stalled, true);
  assert.equal(calls.expired, 1);
  assert.equal(room.down, true);
});

test('a silent open socket expires without close, online or animation frames', async t => {
  const {room, calls, tick} = fixture(t);
  room.picture(Date.now());
  await tick(3000);
  await tick(3000);
  await tick(0);
  assert.equal(calls.expired, 1);
  assert.equal(calls.rejoins.length, 1);
  assert.equal(room.down, true, 'an HTTP reply alone is not a picture');
  await tick(SIGNAL.stuck);
  await tick(0);
  assert.equal(calls.expired, 2, 'opening or waiting for the first picture has a deadline too');
  assert.equal(calls.rejoins.length, 2);
  room.picture(Date.now());
  assert.equal(room.down, false);
  assert.equal(room.tries, 0);
});

test('wake leaves a live socket alone but skips the rest of a silent socket deadline', async t => {
  const {room, calls, tick} = fixture(t);
  room.picture(Date.now());
  await tick(2500);
  room.wake();
  assert.equal(calls.expired, 0);
  await tick(600);
  room.wake();
  await tick(0);
  assert.equal(calls.expired, 1);
  assert.equal(calls.rejoins.length, 1);
  room.picture(Date.now());
  await tick(1000);
  assert.equal(room.down, false);
});

test('a restart that answers health but keeps refusing play backs off', async t => {
  const {room, calls, tick} = fixture(t);
  room.lost(true);
  await tick(0);
  assert.equal(calls.rejoins.length, 1);
  room.lost(true);
  await tick(1000);
  assert.equal(calls.rejoins.length, 1);
  await tick(1500);
  assert.equal(calls.rejoins.length, 2);
  room.picture(Date.now());
  room.lost(true);
  await tick(0);
  assert.equal(calls.rejoins.length, 3);
});

test('no forced return during a planned handoff or after a deliberate leave', async t => {
  let paused = true;
  const {room, calls, tick} = fixture(t, {paused:() => paused});
  room.picture(Date.now());
  await tick(15000);
  room.wake();
  assert.equal(calls.expired, 0);
  paused = false;
  room.picture(Date.now());
  room.wake();
  assert.equal(calls.expired, 0);
  room.lost();
  room.stop();
  room.wake();
  await tick(30000);
  assert.equal(calls.health, 0);
});

test('wake replaces a stranded check, late replies cannot create a second socket', async t => {
  const pending = [];
  const {room, calls, tick} = fixture(t, {health:({signal}) => new Promise(resolve => pending.push({signal,resolve}))});
  room.lost(true);
  await tick(0);
  room.wake();
  await tick(0);
  assert.equal(pending[0].signal.aborted, true);
  pending[1].resolve(healthy());
  await flush();
  pending[0].resolve(healthy());
  await flush();
  assert.equal(calls.rejoins.length, 1);
  assert.equal(calls.health, 2);
});

function stalled({signal}) {
  return new Promise((_, reject) => signal.addEventListener('abort', () => reject(signal.reason), {once:true}));
}

test('a hung health endpoint times out, then the next attempt can rejoin', async t => {
  let hung = true;
  const {room, calls, tick} = fixture(t, {health:opts => hung ? stalled(opts) : healthy()});
  room.lost(true);
  await tick(0);
  await tick(4000);
  assert.equal(calls.rejoins.length, 0);
  hung = false;
  await tick(2500);
  assert.equal(calls.rejoins.length, 1);
  assert.equal(calls.health, 2);
});

test('a silent AC gives the asset host time to confirm internet access', async t => {
  const {room, calls, tick} = fixture(t, {links:(_, opts) =>
    opts.method === 'HEAD' ? new Response() : stalled(opts)});
  room.lost(true);
  await tick(0);
  assert.equal(calls.rejoins.length, 1, 'a status check never gates the join');
  assert.equal(room.links.ac, 'checking');
  await tick(2000);
  assert.deepEqual(room.links, { internet:'online', ac:'no reply' });
  assert.equal(calls.links, 2);
  room.picture(Date.now());
  for (let step=0; step<10; step++) {
    await tick(1000);
    room.picture(Date.now());
  }
  assert.equal(calls.links, 2, 'no further probes after the first snapshot');
});

test('the player can leave or change rooms while a release check is pending', async t => {
  let release, navigations = 0;
  const {room, tick, watch} = fixture(t, {rejoin: async current => {
    await new Promise(resolve => { release = resolve; });
    if (current()) navigations++;
  }});
  room.lost(true);
  await tick(0);
  watch();
  release();
  await flush();
  assert.equal(navigations, 0);
});

test('an hour offline stays bounded and rejoining does not depend on an online event', async t => {
  let reachable = false;
  const {room, calls, tick} = fixture(t, {health:() => reachable ? healthy() : offline(), links:offline});
  room.lost(true);
  for (let i = 0; i < 3600; i++) {
    await tick(1000);
    if (room.expire) room.lost();
  }
  assert.ok(calls.health > 400 && calls.health < 600, 'retries continue at the capped rate');
  assert.equal(calls.rejoins.length, Math.floor(calls.health/3), 'also try play when only HTTP is broken');
  assert.equal(room.down, true);
  reachable = true;
  await tick(8000);
  assert.equal(calls.rejoins.at(-1).name, 'rax');
  room.picture(Date.now());
  assert.equal(room.links, null);
  assert.equal(room.tries, 0);
});

test('a stuck status check cannot hold up the game or overwrite its next outage', async t => {
  let finish;
  const {room, calls, tick} = fixture(t, {links:() => new Promise(resolve => { finish = resolve; })});
  room.lost(true);
  await tick(0);
  assert.equal(calls.rejoins.length, 1);
  room.picture(Date.now());
  finish(ac());
  await flush();
  assert.equal(room.links, null);
});

test('internet, AC and a local connection hint are different evidence', async () => {
  const ok = await reachability(ac);
  assert.equal(ok.ac, 'online');
  assert.ok(ok.ms >= 0);
  assert.deepEqual(await reachability(async () => new Response('down',{status:503})),
    {internet:'online',ac:'unavailable'});
  assert.deepEqual(await reachability(async () => new Response('<html>login</html>')),
    {internet:'online',ac:'unavailable'});
  assert.deepEqual(await reachability(offline), {internet:'no reply',ac:'no reply'});
  const calls = [];
  const edgeOnly = await reachability(async (url, opts) => {
    assert.equal(opts.cache, 'no-store');
    assert.equal(opts.credentials, 'omit');
    assert.equal(opts.referrerPolicy, 'no-referrer');
    assert.equal(new URL(url).search, '');
    calls.push(new URL(url).hostname);
    if (opts.method !== 'HEAD') return offline();
    return new Response();
  });
  assert.deepEqual(calls, ['aesthetic.computer','assets.aesthetic.computer']);
  assert.deepEqual(edgeOnly, {internet:'online',ac:'no reply'});
});

test('both screens show the two readings and the spoken status omits the ticking timer', () => {
  const links = {internet:'online', ac:'online', ms:213, seconds:4};
  const lines = reconnectLines(links).map(l => l.text);
  assert.deepEqual(lines, ['reconnecting in 4s','internet online','AC online 213 ms']);
  assert.equal(reconnectNotice(links), reconnectNotice({...links, ms:200, seconds:3}));
  const frame = noSignalFrame({ W:320, H:180, now:1000, reconnect:links });
  assert.deepEqual(frame.words.map(w => w.text), ['no signal',...lines]);
  assert.ok(frame.words.every(w => w.y + 7 * w.unit <= 180));
  assert.equal(reconnectLines(links, 16)[2].text, 'AC online');
  assert.equal(reconnectLines(links,48,true)[0].text, 'reconnecting after update');
});
