import test from 'node:test';
import assert from 'node:assert/strict';
import { once, on } from 'node:events';
import { execFileSync } from 'node:child_process';
import { mkdtemp, rm, readdir, readFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';
import { walkAudience } from '../walks.mjs';
import { startRaxAudience } from '../../system/public/aesthetic.computer/lib/rax-audience.mjs';

test('Rax qualifies foreground controls once, including the first input during socket setup', () => {
  const events = {}, sent = [];
  const win = {
    location: new URL('https://aesthetic.computer/rax/?embed=prompt'),
    document: { visibilityState: 'visible', hasFocus: () => true },
    navigator: { userAgent: 'Mozilla/5.0' },
    performance: { now: () => time },
    addEventListener: (name, cb) => { events[name] = cb; },
  };
  const parent = win.parent = win.top = { document: { referrer: 'https://www.example.org/private?q=secret' }, location: new URL('https://aesthetic.computer/') };
  let open = false, socket = {}, ready = false, time = 0;
  const frame = startRaxAudience(win, { open: () => open, socket: () => socket,
    send: message => { if (ready) sent.push(message); return ready; } });
  const click = () => events.pointerdown({ isTrusted: true });
  click(); // parked
  open = true;
  events.keydown({ isTrusted: false });
  events.keydown({ isTrusted: true, target: { closest: () => ({}) } });
  win.document.visibilityState = 'hidden'; click();
  win.document.visibilityState = 'visible';
  for (const prop of ['acAutomation', 'acVisitTrackingDisabled']) {
    parent[prop] = true; click(); parent[prop] = false;
  }
  win.navigator.globalPrivacyControl = true; click(); win.navigator.globalPrivacyControl = false;
  ready = true; time += 500; frame([]);
  assert.deepEqual(sent.map(m => m.interacted), [false]);
  assert.equal(sent[0].referrerHost, 'example.org');
  ready = false; click(); ready = true; time += 500; frame([]);
  click(); frame([]);
  assert.deepEqual(sent.map(m => m.interacted), [false, true]);
  socket = {}; frame([{ buttons: [], axes: [0.2] }]);
  frame([{ buttons: [], axes: [0.8] }]);
  assert.deepEqual(sent.map(m => m.interacted), [false, true, false, true]);
  socket = {}; win.top = win.parent = win; win.location = new URL('https://rax.ac/');
  frame([], { rays: [], jump: true });
  assert.equal(sent.length, 5);
  assert.deepEqual(sent.at(-1), { type: 'audience', version: 1, interacted: true });
  for (const referrer of ['https://127.0.0.1/private', 'file:///private', 'https://a.internal/']) {
    win.document.referrer = referrer;
    socket = {}; click();
    assert.equal(sent.at(-1).referrerHost, undefined);
  }
  assert.equal(sent.length, 8);
  for (const flags of ['?film', '?ac-automation']) {
    socket = {}; win.location.search = flags; click(); frame([]);
  }
  assert.equal(sent.length, 8);
});

async function expectLightpandaClosed(url, userAgent = 'Lightpanda/1.0') {
  const ws = new WebSocket(url, { origin: 'https://rax.ac', headers: { 'user-agent': userAgent } });
  try {
    const messages = [];
    ws.on('message', raw => messages.push(JSON.parse(raw).type));
    const [code] = await once(ws, 'close', { signal: AbortSignal.timeout(4000) });
    assert.equal(code, 4005, 'stop reconnecting');
    assert.deepEqual(messages, []);
  } finally { ws.terminate(); }
}

test('Lightpanda never enters a room or gets a guest identity, even with a cached game page', async t => {
  const app = createRaxServer({ prefix: '/rax', alias: '/dool', origins: ['rax.ac'], listHandles: async () => [] });
  t.after(() => app.close());
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = `ws://127.0.0.1:${app.server.address().port}`;
  for (const [path, flags] of [['/rax/play', 'stay=1&trial=1'], ['/rax/play', 'watch=1'],
    ['/rax/play', 'movement=backup'], ['/dool/play', 'wait=1']]) {
    await expectLightpandaClosed(`${base}${path}?room=${STAGE}&protocol=${PROTOCOL}&${flags}`);
    assert.equal(app.rooms.size, 0);
  }
});

test('the production socket and report deduplicate guest profiles and handles and exclude unqualified connections', async t => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-audience-'));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const app = createRaxServer({ stateDir: dir, origins: ['rax.ac'],
    verifyIdentity: async () => ({ handle: 'Player', sub: 'test-account' }),
    listHandles: async () => [] });
  await app.ready;
  app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  const url = new URL('http://127.0.0.1:' + app.server.address().port);
  const cli = (summary = true) => JSON.parse(execFileSync(process.execPath, ['rax/walks-cli.mjs', '--json', ...(summary ? ['--audience'] : []), '--hours', '24'],
    { env: { ...process.env, RAX_STATE_DIR: dir }, encoding: 'utf8' }));
  let token;
  async function visit({ signed, input = true, headers = {}, flags = '' } = {}) {
    const ws = new WebSocket(`ws://${url.host}/play?room=lobby&protocol=${PROTOCOL}${flags}`, { origin: 'https://rax.ac', headers });
    const messages = on(ws, 'message', { signal: AbortSignal.timeout(4000) });
    async function message(type, predicate = () => true) {
      for (;;) {
        const { value: [raw] } = await messages.next();
        const m = JSON.parse(raw);
        if (m.type === type && predicate(m)) return m;
      }
    }
    try {
      await message('welcome');
      const send = data => ws.send(JSON.stringify(data));
      send({ type: 'identity', token }); token = (await message('identity')).token;
      if (signed) {
        send({ type: 'account', accessToken: 'test' });
        await message('presence', m => m.self?.handle === 'Player');
      }
      send({ type: 'audience', version: 1, interacted: false, country: 'FR', referrerHost: signed ? 'https://bad.example/path' : 'example.org' });
      if (input) for (let i = 0; i < 2; i++) send({ type: 'audience', version: 1, interacted: true, handle: 'spoof' });
      for (const step of ['open', 'input', 'jump', 'jump'])
        send({type:'entry-milestone',version:1,slot:1,step,take:'first',profile:'fresh',handle:'ignored'});
      ws.close(); await once(ws, 'close');
    } finally { await messages.return(); ws.terminate(); }
  }
  try {
    for (const path of ['/rax-audience.mjs', '/visit-model.mjs', '/entry-client.mjs']) assert.equal((await fetch(new URL(path, url))).status, 200);
    assert.equal(cli().connectionsWithInput, null);
    await visit({ headers: { 'cf-ipcountry': 'DK' } }); await visit(); await visit({ signed: true }); await visit({ signed: true });
    await visit({ input: false }); await visit({ headers: { dnt: '1', 'cf-ipcountry': 'US' } });
    await visit({ headers: { 'user-agent': 'HeadlessChrome' } }); await visit({ flags: '&watch=1' });
  } finally { await app.close(); }
  const folder = join(dir, 'entry-counts');
  const totals = {open:0,input:0,jump:0};
  for (const file of await readdir(folder)) {
    for (const line of (await readFile(join(folder,file),'utf8')).trim().split('\n')) {
      const row = JSON.parse(line);
      assert.deepEqual(Object.keys(row).sort(), ['input','jump','open','profile','slot','take']);
      for (const k of Object.keys(totals)) totals[k] += row[k];
    }
  }
  assert.deepEqual(totals, {open:5,input:5,jump:5});
  const { visits } = cli(false);
  assert.deepEqual(visits.map(v => v.country).filter(Boolean), ['DK']);
  assert.deepEqual(visits.map(v => v.referrerHost).filter(Boolean), Array(3).fill('example.org'));
  const report = cli();
  assert.equal(report.measuredConnections, 5);
  assert.equal(report.connectionsWithInput, 4);
  assert.equal(report.distinctGuestProfilesWithInput, 1);
  assert.equal(report.distinctSignedInHandlesWithInput, 1);
  assert.equal(report.unidentifiedConnectionsWithInput, 0);
  assert.equal(report.bySource, undefined);
  const aggregate = execFileSync(process.execPath, ['rax/walks-cli.mjs', '--sources', '--hours', '24'],
    { env: { ...process.env, RAX_STATE_DIR: dir }, encoding: 'utf8' });
  assert.doesNotMatch(aggregate, /example\.org|"visits"|"people"|"handle"|"drone"|test-account/);
  assert.deepEqual(JSON.parse(aggregate).bySource, {
    other: { measuredConnections: 3, connectionsWithInput: 2 },
    noReferrer: { measuredConnections: 2, connectionsWithInput: 2 },
  });
});

// A fresh visitor to rax.ac plays as a guest on a trial seat (client.mjs wantsTrial: stay=1, trial=1). The server
// filters what such a seat may send, and the two counting messages were left off that list: every opening from a
// labelled link went uncounted for exactly the people it is for (2026-12-19).
test('a guest on a trial seat is counted: the audience row and each entry milestone', async t => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-audience-trial-'));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const app = createRaxServer({ stateDir: dir, origins: ['rax.ac'], listHandles: async () => [] });
  await app.ready;
  app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  try {
    const url = `ws://${host}/play?room=${STAGE}&protocol=${PROTOCOL}&mirror=1&stay=1&trial=1`;
    const ws = new WebSocket(url, { origin: 'https://rax.ac', headers: { 'user-agent': 'Mozilla/5.0' } });
    const messages = on(ws, 'message', { signal: AbortSignal.timeout(4000) });
    try {
      let self;
      for (;;) {
        const { value: [raw] } = await messages.next();
        const m = JSON.parse(raw);
        if (m.type === 'welcome') ws.send(JSON.stringify({ type: 'identity' }));
        if (m.type === 'presence' && m.self) self = m.self;
        if (m.type === 'identity') break;
      }
      assert.equal(self?.trial, true, 'the visitor holds a trial seat');
      const room = app.rooms.get(STAGE);
      const body = room.match.seats.find(Boolean).player;
      await expectLightpandaClosed(url);
      await expectLightpandaClosed(url, 'Mozilla/5.0 (compatible; lightpanda/1.1)');
      assert.equal(room.sessions.size, 1);
      assert.equal(room.parked.size, 0);
      assert.equal(room.match.seats.filter(Boolean).length, 1);
      assert.equal(room.match.seats.find(Boolean).player, body, 'the original guest keeps their body');
      const send = data => ws.send(JSON.stringify(data));
      send({ type: 'audience', version: 1, interacted: false, referrerHost: 'example.org' });
      send({ type: 'audience', version: 1, interacted: true });
      for (const step of ['open', 'input', 'jump'])
        send({ type: 'entry-milestone', version: 1, slot: 1, step, take: 'first', profile: 'fresh' });
      ws.close(); await once(ws, 'close');
    } finally { await messages.return(); ws.terminate(); }
  } finally { await app.close(); }
  const folder = join(dir, 'entry-counts');
  const rows = [];
  for (const file of await readdir(folder).catch(() => []))
    rows.push(...(await readFile(join(folder, file), 'utf8')).trim().split('\n').map(line => JSON.parse(line)));
  assert.deepEqual(rows, [{ slot: 1, take: 'first', profile: 'fresh', open: 1, input: 1, jump: 1 }]);
  const report = JSON.parse(execFileSync(process.execPath, ['rax/walks-cli.mjs', '--json', '--audience', '--hours', '24'],
    { env: { ...process.env, RAX_STATE_DIR: dir }, encoding: 'utf8' }));
  assert.equal(report.measuredConnections, 1);
  assert.equal(report.connectionsWithInput, 1);
});

test('source coverage follows the first observation and counts each connection once', () => {
  const rows = [
    { t: 7, v: 'a', e: 'seen', referrerHost: 'google.co.uk' },
    { t: 10, v: 'a', e: 'control' },
    { t: 11, v: 'a', e: 'control', referrerHost: 'rax.ac' },
    { t: 12, v: 'b', e: 'seen', referrerHost: 'bing.com' },
    { t: 12, v: 'c', e: 'control', referrerHost: 'aesthetic.computer' },
    { t: 12, v: 'd', e: 'seen', referrerHost: 'rax.ac' },
    { t: 14, v: 'e', e: 'seen', referrerHost: null },
    { t: 15, v: 'f', e: 'control' },
    { t: 16, v: 'g', e: 'control', referrerHost: 'google.com.example.org' },
    { t: 20, v: 'd', e: 'control' },
  ].map(row => JSON.stringify(row));
  const options = { sources: true };
  assert.deepEqual(walkAudience(rows, 10, 20, options).bySource, {
    search: { measuredConnections: 2, connectionsWithInput: 1 },
    aestheticComputer: { measuredConnections: 1, connectionsWithInput: 1 },
    rax: { measuredConnections: 1, connectionsWithInput: 0 },
    noReferrer: { measuredConnections: 1, connectionsWithInput: 0 },
    unrecorded: { measuredConnections: 1, connectionsWithInput: 1 },
    other: { measuredConnections: 1, connectionsWithInput: 1 },
  });
  assert.equal(walkAudience(rows, 25, 30, options).bySource, null);
});

test('window boundaries use observation time and legacy rows carry no coverage', () => {
  const rows = [
    { t: 9, v: 'a', e: 'seen' }, { t: 10, v: 'a', e: 'control' },
    { t: 12, v: 'b', e: 'enter' }, { t: 20, v: 'b', e: 'control', g: '12345678' },
  ].map(row => JSON.stringify(row));
  const result = walkAudience(rows, 10, 20);
  assert.equal(result.measuredConnections, 1);
  assert.equal(result.unidentifiedConnectionsWithInput, 1);
  assert.equal(walkAudience(rows, 12, 20).distinctGuestProfilesWithInput, null);
});
