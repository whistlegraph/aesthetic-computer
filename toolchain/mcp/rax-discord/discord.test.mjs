import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { createServer } from 'node:net';
import { mkdtempSync, rmSync, mkdirSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { execFileSync } from 'node:child_process';
import { resolveCredentials } from '../../vault/credentials.mjs';
import { handler } from './server.mjs';
import { game, seated } from './rax.mjs';
import { connect, frame, tracker } from './presence.mjs';

const handle = 'player';
const application = '123456789123456789', channel = '234567891234567891';
const fixture = t => {
  const root = mkdtempSync(join(tmpdir(), 'rax-discord-'));
  t.after(() => rmSync(root, { recursive: true, force: true }));
  return root;
};
const call = (args = {}, name = 'rax_discord_announce') => ({ jsonrpc: '2.0', id: 1, method: 'tools/call',
  params: { name, arguments: args } });

test('public player detection includes stage and map players, excludes watchers, rejects stale responses', () => {
  const snapshot = { at: 100000, people: [{ handle: 'kim' }], watchers: [{ name: '@amy' }],
    stage: { bodies: [{ handle: 'Player' }, { seat: 2 }] } };
  assert.equal(seated(snapshot, handle, 100000), true);
  assert.equal(seated(snapshot, 'kim', 100000), true);
  assert.equal(seated(snapshot, 'amy', 100000), false);
  assert.throws(() => seated(snapshot, handle, 160000));
  assert.throws(() => seated({}, handle));
});

test('MCP previews only by default and posts only a fixed invite to the configured channel', async t => {
  const root = fixture(t);
  mkdirSync(join(root, 'discord'));
  writeFileSync(join(root, 'discord/.env'), 'RAX_DISCORD_BOT_TOKEN=fixture-bot-secret\nRAX_DISCORD_CHANNEL_ID=' + channel + '\n');
  const credentials = () => resolveCredentials('rax-discord', { env: { AC_VAULT: root } });
  assert.doesNotMatch(JSON.stringify(credentials()), /fixture-bot-secret/);
  let active = true, fail = false;
  const requests = [];
  const rpc = handler({ config: () => ({ handle, application }), credentials, live: async () => active,
    request: async (url, init) => {
      requests.push({ url, init });
      return fail ? new Response('fixture-bot-secret', { status: 403 }) : Response.json({ id: application });
    } });
  const status = await rpc(call({}, 'rax_discord_status'));
  assert.doesNotMatch(JSON.stringify(status), /fixture-bot-secret/);
  assert.equal(JSON.parse(status.result.content[0].text).botConfigured, true);
  assert.equal(JSON.parse((await rpc(call())).result.content[0].text).sent, false);
  for (const args of [{ channel: application }, { send: 'true' }, { content: '@everyone', send: true }]) {
    assert.equal((await rpc(call(args))).result.isError, true);
  }
  active = false;
  assert.equal((await rpc(call({ send: true }))).result.isError, true);
  assert.equal(requests.length, 0);
  active = true;
  assert.equal((await rpc(call({ send: true }))).result.isError, false);
  assert.equal(requests.length, 1);
  const { url, init } = requests[0];
  assert.equal(url, 'https://discord.com/api/v10/channels/' + channel + '/messages');
  assert.equal(init.headers.Authorization, 'Bot fixture-bot-secret');
  assert.equal(init.redirect, 'error');
  assert.deepEqual(JSON.parse(init.body).allowed_mentions.parse, []);
  assert.equal(JSON.parse(init.body).content, '@player is playing Rax. Join in ' + game);
  fail = true;
  const denied = await rpc(call({ send: true }));
  assert.equal(denied.result.isError, true);
  assert.doesNotMatch(JSON.stringify(denied), /fixture-bot-secret/);
});

test('stdio handshake and tool discovery work outside the checkout', t => {
  const root = fixture(t);
  const input = ['initialize', 'tools/list'].map((method, id) => JSON.stringify({ id, method })).join('\n') + '\n';
  const out = execFileSync(process.execPath, [join(import.meta.dirname, 'server.mjs')], {
    input, cwd: root, encoding: 'utf8', env: { HOME: root, AC_VAULT: root }, timeout: 5000 });
  const [init, tools] = out.trim().split('\n').map(s => JSON.parse(s).result);
  assert.equal(init.serverInfo.name, 'rax-discord');
  assert.deepEqual(tools.tools.map(t => t.name), ['rax_discord_status', 'rax_discord_announce']);
});

test('a reconnect preserves elapsed time, a departure or extended outage clears it', () => {
  const calls = [];
  let now = 1, session;
  const update = tracker({ now: () => now, open: (path, app, start) => {
    calls.push(start);
    return session = { closed: false, clear: () => calls.push('clear') };
  } });
  const tick = (time, active) => { now = time; update('/socket', application, active); };
  tick(10, true);
  tick(20, true);
  session.closed = true;
  tick(30, true);
  tick(15030, null);
  tick(45030, null);
  tick(60000, true);
  tick(61000, false);
  assert.deepEqual(calls, [10, 10, 'clear', 60000, 'clear']);
});

test('Discord IPC handshake, split frames, ping, join button, acknowledgement and clear', { timeout: 4000 }, async t => {
  const path = join(fixture(t), 'discord-ipc-0');
  const server = createServer();
  server.listen(path);
  await once(server, 'listening');
  t.after(() => server.close());
  const accepted = once(server, 'connection');
  const reports = [];
  const rpc = connect(path, application, 1700000000000, message => reports.push(message));
  const [peer] = await accepted;
  t.after(() => peer.destroy());
  const stream = peer[Symbol.asyncIterator]();
  let rest = Buffer.alloc(0);
  async function read() {
    while (rest.length < 8 || rest.length < 8 + rest.readUInt32LE(4)) {
      const { value, done } = await stream.next();
      assert.equal(done, false);
      rest = Buffer.concat([rest, value]);
    }
    const end = 8 + rest.readUInt32LE(4);
    const packet = [rest.readUInt32LE(), JSON.parse(rest.subarray(8, end))];
    rest = rest.subarray(end);
    return packet;
  }
  assert.deepEqual(await read(), [0, { v: 1, client_id: application }]);
  const ready = frame(1, { evt: 'READY' });
  peer.write(ready.subarray(0, 5));
  await new Promise(resolve => setTimeout(resolve, 15));
  peer.write(Buffer.concat([ready.subarray(5), frame(3, { n: 3 })]));
  const [op, msg] = await read();
  assert.equal(op, 1);
  assert.equal(msg.cmd, 'SET_ACTIVITY');
  assert.equal(msg.args.activity.timestamps.start, 1700000000000);
  assert.deepEqual(msg.args.activity.buttons, [{ label: 'Join Rax', url: 'https://rax.ac/' }]);
  assert.deepEqual(await read(), [4, { n: 3 }]);
  peer.write(Buffer.concat([frame(1, { nonce: msg.nonce, cmd: msg.cmd }), frame(3, {})]));
  await read();
  assert.match(reports[0], /confirmed/);
  rpc.clear();
  assert.equal((await read())[1].args.activity, null);
});
