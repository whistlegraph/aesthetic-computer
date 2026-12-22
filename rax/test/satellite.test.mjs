// Exercise the standalone entry. The normal test server defaults to multiple
// rooms, which used to hide a production-only rejection of the east seat.
import test from 'node:test';
import assert from 'node:assert/strict';
import { execFileSync, spawn } from 'node:child_process';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdir, mkdtemp, rm, symlink } from 'node:fs/promises';
import { findPackageJSON } from 'node:module';
import { tmpdir } from 'node:os';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { createInterface } from 'node:readline';
import WebSocket from 'ws';
import { PROTOCOL } from '../world.mjs';

test('a standalone satellite accepts east and keeps Origin out', { timeout: 15000 }, t => checkSatellite(t, false));
test('the packaged satellite streams snapshots with only its deployed dependencies', {
  timeout: 15000,
  skip: !existsSync(new URL('../../system/node_modules/.bin/esbuild', import.meta.url)) && 'install system dependencies to test the bundle',
}, t => checkSatellite(t, true));

async function checkSatellite(t, bundled) {
  const dir = await mkdtemp(join(tmpdir(), 'rax-east-'));
  let child;
  t.after(async () => {
    if (child && child.exitCode === null && !child.signalCode) {
      const exited = once(child, 'exit');
      child.kill();
      await exited;
    }
    await rm(dir, {recursive: true, force: true});
  });
  let entry = fileURLToPath(new URL('../satellite.mjs', import.meta.url));
  if (bundled) {
    const output = join(dir, 'rax');
    execFileSync(fileURLToPath(new URL('../satellite/build.sh', import.meta.url)), [output]);
    await mkdir(join(dir, 'node_modules'));
    for (const name of ['ws', 'obscenity'])
      await symlink(dirname(findPackageJSON(name, import.meta.url)), join(dir, 'node_modules', name), 'junction');
    entry = join(output, 'satellite.mjs');
  }
  const revision = '0123456789abcdef'.repeat(2) + 'fedcba98';
  child = spawn(process.execPath, [entry], {
    cwd: dir,
    env: { RAX_PORT: '0', RAX_STATE: dir, RAX_ONE_ROOM: '1', RAX_ONLY_ROOMS: 'east', RAX_LINK_FROM: '127.0.0.1', RAX_SATELLITE_REVISION: revision },
    stdio: ['ignore', 'pipe', 'inherit'],
  });
  let port;
  for await (const line of createInterface({input: child.stdout})) {
    port = line.match(/\[rax satellite\].*127\.0\.0\.1:(\d+)/)?.[1];
    if (port) break;
  }
  assert.ok(Number(port) > 0);
  const base = `http://127.0.0.1:${port}/rax`;
  const health = await (await fetch(base + '/health')).json();
  assert.equal(health.protocol, PROTOCOL);
  assert.equal(health.revision, revision);
  assert.equal(health.version, revision.slice(0, 10));
  assert.equal(health.pageBuild, null);
  assert.equal((await fetch(base + '/release-voice/absent')).status, 404);
  if (bundled) await checkRaceLink(base.replace('http:', 'ws:'));
  const joinRoom = room => new WebSocket(`ws://127.0.0.1:${port}/rax/play?protocol=${PROTOCOL}&watch=1&room=${room}`);
  const east = joinRoom('east');
  try {
    let extension, welcomed;
    east.once('upgrade', res => { extension = res.headers['sec-websocket-extensions']; });
    const snapshot = new Promise((resolve, reject) => {
      east.on('message', raw => {
        const message = JSON.parse(raw);
        if (message.type === 'welcome') welcomed = message.room;
        if (message.type === 'snapshot') resolve(message);
      });
      east.once('error', reject);
      east.once('close', () => reject(Error('east rejected')));
    });
    assert.ok(Number.isSafeInteger((await snapshot).tick));
    assert.equal(welcomed, 'east');
    assert.match(extension, /permessage-deflate/);
    assert.doesNotMatch(extension, /server_no_context_takeover/);
    const [code, reason] = await once(joinRoom('origin'), 'close');
    assert.equal(code, 1008);
    assert.equal(String(reason), 'Not kept here');
  } finally {
    east.terminate();
  }
}

// Use the same prefixed URLs as the public relay, with a local Origin feed.
// Attaching a second feed to a live host would drop its existing seats.
async function checkRaceLink(base) {
  const feed = new WebSocket(base + '/link?race=1');
  const read = async ws => JSON.parse((await once(ws, 'message'))[0]);
  let player;
  try {
    assert.deepEqual(await read(feed), { ready: true });
    player = new WebSocket(base + '/race', { origin: 'https://rax.ac' });
    const { id } = await read(player);
    assert.equal(id.length, 36);
    feed.send(JSON.stringify({ bind: id }));
    assert.deepEqual(await read(player), { ready: true });
    const snapshot = { type: 'snapshot', tick: 44, players: [], acks: [] };
    feed.send(Buffer.from(JSON.stringify(snapshot)));
    assert.deepEqual(await read(player), snapshot);
    const input = JSON.stringify({ type: 'input', in: 'origin', epoch: 7, commands: [{ seq: 1, fwd: 1 }] });
    player.send(input);
    assert.deepEqual(await read(feed), { id, input });
  } finally {
    player?.terminate();
    feed.terminate();
  }
}
