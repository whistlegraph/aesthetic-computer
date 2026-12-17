// Exercise the standalone entry. The normal test server defaults to multiple
// rooms, which used to hide a production-only rejection of the east seat.
import test from 'node:test';
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { createInterface } from 'node:readline';
import WebSocket from 'ws';
import { PROTOCOL } from '../world.mjs';

test('a standalone satellite accepts east and keeps Origin out', {timeout: 15000}, async t => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-east-'));
  const child = spawn(process.execPath, [fileURLToPath(new URL('../satellite.mjs', import.meta.url))], {
    env: { ...process.env, RAX_PORT: '0', RAX_STATE: dir, RAX_ONE_ROOM: '1', RAX_ONLY_ROOMS: 'east' },
    stdio: ['ignore', 'pipe', 'inherit'],
  });
  t.after(async () => {
    if (child.exitCode === null && !child.signalCode) {
      const exited = once(child, 'exit');
      child.kill();
      await exited;
    }
    await rm(dir, {recursive: true, force: true});
  });
  let port;
  for await (const line of createInterface({input: child.stdout})) {
    port = line.match(/\[rax satellite\].*127\.0\.0\.1:(\d+)/)?.[1];
    if (port) break;
  }
  assert.ok(Number(port) > 0);
  const joinRoom = room => new WebSocket(`ws://127.0.0.1:${port}/rax/play?protocol=${PROTOCOL}&watch=1&room=${room}`);
  const east = joinRoom('east');
  try {
    const welcome = new Promise((resolve, reject) => {
      east.on('message', raw => {
        const message = JSON.parse(raw);
        if (message.type === 'welcome') resolve(message.room);
      });
      east.once('error', reject);
      east.once('close', () => reject(Error('east rejected')));
    });
    assert.equal(await welcome, 'east');
    const [code, reason] = await once(joinRoom('origin'), 'close');
    assert.equal(code, 1008);
    assert.equal(String(reason), 'Not kept here');
  } finally {
    east.terminate();
  }
});
