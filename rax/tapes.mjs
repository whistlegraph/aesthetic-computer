// 📼 Tapes
// A whole game, kept (2026-11-29, @jeffrey: "store whole match replays since
// [the game]'s start"). The page keeps six seconds, for a death shown again;
// nothing kept a game. A tape is everything the room said from a game's first
// wave to its last body down: the room's own snapshots, as they were sent,
// so whatever can draw the room live can draw a tape.
//
// Under <state>/tapes/:
//   <room>-<start as ISO, no colons>.jsonl.gz   one tape. Its first line is
//       {tape: 1, room, hz, every, started}, then one snapshot a line, every
//       `every`th tick (EVERY: thirty a second), exactly as the room sent it.
//   index.jsonl   one line a finished tape:
//       {file, room, started, ended, seconds, frames, wave, players: [handle or name]}
//
// A game begins when a room with waves flies its first (match.wave leaves 0)
// and ends when it has none again; one that runs past LONGEST is cut there and
// goes on in a new tape. Tapes older than `keepDays` are deleted, and the
// oldest go first when the folder is over `mostBytes`.
import { createReadStream, createWriteStream } from 'node:fs';
import { appendFile, mkdir, readFile, readdir, stat, unlink } from 'node:fs/promises';
import { join } from 'node:path';
import { createGzip } from 'node:zlib';
import { HZ } from './world.mjs';

export const EVERY = 2, LONGEST = 45 * 60;

export function createTapes({ directory = null, keepDays = 30, mostBytes = 2e9, now = () => Date.now() } = {}) {
  const running = new Map(); // room → { file, gzip, out, started, frames, wave, players }
  let made = null, swept = 0;
  const ending = new Set(); // (tapes being finished: close waits for them)
  const ready = () => (made ||= mkdir(directory, { recursive: true }).catch(() => {}));
  const names = (members) => [...new Set((members || []).filter(Boolean).map((m) => (m.handle ? `@${m.handle}` : m.name || 'guest')))];
  async function sweep() {
    if (!directory || now() - swept < 3600e3) return;
    swept = now();
    try {
      const files = [];
      for (const name of await readdir(directory)) if (name.endsWith('.jsonl.gz')) { const s = await stat(join(directory, name)); files.push({ name, at: s.mtimeMs, size: s.size }); }
      files.sort((a, b) => a.at - b.at);
      let total = files.reduce((sum, f) => sum + f.size, 0);
      for (const f of files) {
        if (now() - f.at < keepDays * 86400e3 && total <= mostBytes) continue;
        if ([...running.values()].some((t) => t.file === f.name)) continue;
        await unlink(join(directory, f.name)).catch(() => {});
        total -= f.size;
      }
    } catch {}
  }
  function begin(room) {
    const started = now(), file = `${room.replace(/[^\w-]/g, '_')}-${new Date(started).toISOString().replace(/[:.]/g, '')}.jsonl.gz`;
    const gzip = createGzip({ level: 6 }), out = createWriteStream(join(directory, file));
    gzip.pipe(out);
    out.on('error', () => {}); gzip.on('error', () => {});
    gzip.write(JSON.stringify({ tape: 1, room, hz: HZ, every: EVERY, started }) + '\n');
    const tape = { file, gzip, out, started, frames: 0, wave: 0, players: new Set() };
    running.set(room, tape);
    return tape;
  }
  function end(room) {
    const tape = running.get(room);
    if (!tape) return Promise.resolve();
    running.delete(room);
    const line = JSON.stringify({ file: tape.file, room, started: tape.started, ended: now(), seconds: Math.round((tape.frames * EVERY) / HZ), frames: tape.frames, wave: tape.wave, players: [...tape.players] }) + '\n';
    const done = new Promise((ok) => { tape.out.on('close', ok); tape.out.on('error', ok); tape.gzip.end(); })
      .then(() => appendFile(join(directory, 'index.jsonl'), line)).catch(() => {}).finally(() => ending.delete(done));
    ending.add(done);
    return done;
  }
  return {
    // Each tick of a room: its match, the snapshot as it was sent (text), and who is in its seats.
    frame(room, match, snap, members = [], balls = []) {
      if (!directory || !match?.waves) return;
      let tape = running.get(room);
      if (!tape) {
        if (!(match.wave > 0)) return;
        if (!made) { ready().then(() => {}); return; } // (the folder is made first; the game's first frames after that)
        tape = begin(room);
        void sweep();
      }
      if (!(match.wave > 0)) { void end(room); return; }
      tape.wave = Math.max(tape.wave, match.wave);
      for (const n of names(members)) tape.players.add(n);
      if (match.tick % EVERY === 0) {
        const extra = {};
        if (match.tapeObjects && match.tapeObjects !== tape.objects) {
          tape.objects = match.tapeObjects;
          extra.objects = tape.objects.map(({ id, x, y, z, geometry, item }) => ({ id, x, y, z, geometry, item }));
        }
        if (balls.length) extra.balls = balls;
        const line = Object.keys(extra).length ? snap.slice(0, -1) + ',' + JSON.stringify(extra).slice(1) : snap;
        tape.gzip.write(line + '\n'); tape.frames++;
      }
      if ((tape.frames * EVERY) / HZ >= LONGEST) void end(room);
    },
    running: () => [...running.keys()],
    // The newest finished tapes, newest first: the index's own lines (those whose file is still kept).
    async list(most = 20) {
      if (!directory) return [];
      try {
        const kept = new Set(await readdir(directory));
        return (await readFile(join(directory, 'index.jsonl'), 'utf8')).trim().split('\n').map((l) => { try { return JSON.parse(l); } catch { return null; } })
          .filter((t) => t && kept.has(t.file)).slice(-most).reverse();
      } catch { return []; }
    },
    // A finished tape's file, as it lies on the disk (gzip), or null: only a name of the shape tapes are given is opened.
    open(file) {
      if (!directory || !/^[\w-]+\.jsonl\.gz$/.test(file || '') || [...running.values()].some((t) => t.file === file)) return null;
      return createReadStream(join(directory, file));
    },
    ready,
    end,
    async close() { for (const room of [...running.keys()]) void end(room); await Promise.all([...ending]); },
  };
}
