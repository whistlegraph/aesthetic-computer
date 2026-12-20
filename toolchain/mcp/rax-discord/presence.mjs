import { createConnection } from 'node:net';
import { randomUUID } from 'node:crypto';
import { statSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { game, playing, settings } from './rax.mjs';

export function socketPath() {
  const run = process.env.XDG_RUNTIME_DIR || '/run/user/' + process.getuid();
  for (const dir of [run, join(run, 'app/com.discordapp.Discord'), process.env.TMPDIR, '/tmp'].filter(Boolean)) {
    for (let i = 0; i < 10; i++) {
      const path = join(dir, 'discord-ipc-' + i);
      const stat = statSync(path, { throwIfNoEntry: false });
      if (stat?.isSocket() && stat.uid === process.getuid()) return path;
    }
  }
}

export function frame(op, message) {
  const body = Buffer.from(JSON.stringify(message));
  const header = Buffer.alloc(8);
  header.writeUInt32LE(op);
  header.writeUInt32LE(body.length, 4);
  return Buffer.concat([header, body]);
}

// A single local connection owns the activity. Discord drops it on disconnect.
export function connect(path, application, started, report = () => {}) {
  const socket = createConnection(path);
  const nonce = randomUUID();
  let pending = Buffer.alloc(0), ready = false, shown = false;
  const timeout = setTimeout(() => socket.destroy(), 10000);
  const activity = value => frame(1, { cmd: 'SET_ACTIVITY', nonce: value ? nonce : randomUUID(),
    args: { pid: process.pid, activity: value } });
  socket.once('connect', () => socket.write(frame(0, { v: 1, client_id: application })));
  socket.on('error', () => socket.destroy());
  socket.once('close', () => {
    clearTimeout(timeout);
    report(shown ? 'Disconnected' : 'No acknowledgement. Check Discord sign-in and the Rax application ID.');
  });
  socket.on('data', chunk => {
    pending = Buffer.concat([pending, chunk]);
    while (pending.length >= 8) {
      const op = pending.readUInt32LE(), length = pending.readUInt32LE(4);
      if (length > 1024 * 1024 || op === 2) return socket.destroy();
      if (pending.length < 8 + length) return;
      const bytes = pending.subarray(8, 8 + length);
      pending = pending.subarray(8 + length);
      if (op === 3) {
        const header = Buffer.alloc(8);
        header.writeUInt32LE(4);
        header.writeUInt32LE(length, 4);
        socket.write(Buffer.concat([header, bytes]));
        continue;
      }
      if (op !== 1) continue;
      let msg;
      try { msg = JSON.parse(bytes); } catch { return socket.destroy(); }
      if (msg?.evt === 'ERROR') return socket.destroy();
      if (msg?.evt === 'READY' && !ready) {
        ready = true;
        socket.write(activity({ type: 0, details: 'Aesthetic Computer',
          timestamps: { start: started }, buttons: [{ label: 'Join Rax', url: game }] }));
      } else if (msg?.nonce === nonce && msg.cmd === 'SET_ACTIVITY') {
        shown = true;
        clearTimeout(timeout);
        report('Discord confirmed Rax activity');
      }
    }
  });
  return {
    get closed() { return socket.destroyed; },
    clear() {
      if (!ready || !socket.writable) return socket.destroy();
      socket.end(activity(null));
      setTimeout(() => socket.destroy(), 1000).unref();
    },
  };
}

export function tracker({ open = connect, now = Date.now, report = () => {} } = {}) {
  let started, rpc, lastSeen;
  return function update(path, application, active) {
    const time = now();
    if (active === null && lastSeen != null && time - lastSeen < 45000 && path && application) return;
    if (!active || !path || !application) {
      rpc?.clear();
      started = rpc = lastSeen = undefined;
      return;
    }
    lastSeen = time;
    started ??= time;
    if (!rpc || rpc.closed) rpc = open(path, application, started, report);
  };
}

async function run() {
  const { application, handle } = settings();
  if (!application) return console.log('Waiting for rax-discord setup.');
  const update = tracker({ report: console.log });
  let stopped = false, timer;
  function stop() {
    stopped = true;
    clearTimeout(timer);
    update(null, null, false);
  }
  process.once('SIGINT', stop);
  process.once('SIGTERM', stop);
  async function poll() {
    const path = socketPath();
    const active = path ? await playing(handle).catch(() => null) : false;
    if (stopped) return;
    update(path, application, active);
    timer = setTimeout(poll, 15000);
  }
  await poll();
}

if (resolve(process.argv[1] || '') === fileURLToPath(import.meta.url)) await run();
