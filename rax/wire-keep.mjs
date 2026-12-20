// 📡 The wire's rows, kept through a restart (2026-12-19, @jeffrey: "what data
// we've collected over last hour"). They lived in the process alone, so every
// release emptied them: asked for an hour that evening, /wire had ten minutes.
// Each row and each late clock is one line of JSON, added to a file a few
// seconds after it came and read back when the process begins again. Two files
// take turns, so the pair never grows past twice `most` lines.
// Only what wire.mjs already keeps: numbers and fixed labels, no handles.
import { appendFile, mkdir, rename } from 'node:fs/promises';
import { appendFileSync, mkdirSync, readFileSync } from 'node:fs';
import { resolve } from 'node:path';

export function wireKeep(directory, { most = 6000, everyMs = 5000, keepMs = 24 * 60 * 60 * 1000, now = Date.now } = {}) {
  const file = directory && resolve(directory, 'wire-pace.jsonl'), older = file && file + '.1';
  let waiting = [], lines = 0, writing = Promise.resolve(), timer = null;
  // What the last process left, oldest first: wire rows have a `session`, late clocks a `gap`.
  function load() {
    const rows = [], loop = [];
    if (!file) return { rows, loop };
    const since = now() - keepMs;
    for (const [name, counted] of [[older, false], [file, true]]) {
      let text;
      try { text = readFileSync(name, 'utf8'); } catch { continue; } // (first boot, or never turned over)
      for (const line of text.split('\n')) {
        if (!line) continue;
        if (counted) lines++;
        let entry;
        try { entry = JSON.parse(line); } catch { continue; } // (a line cut short by a hard stop)
        if (!(entry?.at >= since)) continue;
        if (typeof entry.session === 'string') rows.push(entry);
        else if (Number.isFinite(entry.gap)) loop.push(entry);
      }
    }
    return { rows: rows.slice(-most), loop: loop.slice(-300) };
  }
  const text = () => { const out = waiting.map(entry => JSON.stringify(entry) + '\n').join(''); waiting = []; return out; };
  function flush() {
    if (!file || !waiting.length) return writing;
    const count = waiting.length, out = text();
    writing = writing.then(async () => {
      await mkdir(directory, { recursive: true });
      if (lines >= most) { await rename(file, older).catch(() => {}); lines = 0; }
      await appendFile(file, out);
      lines += count;
    }).catch(() => {}); // (a full disk loses telemetry, never the room)
    return writing;
  }
  return {
    load,
    add(entry) {
      if (!file) return;
      waiting.push(entry);
      if (waiting.length > 2000) waiting.shift();
      timer ??= setTimeout(() => { timer = null; void flush(); }, everyMs);
      timer.unref?.();
    },
    flush,
    // The process is going: what is still waiting is written before it does.
    close() {
      clearTimeout(timer); timer = null;
      if (!file || !waiting.length) return;
      try { mkdirSync(directory, { recursive: true }); appendFileSync(file, text()); } catch {}
    },
  };
}
