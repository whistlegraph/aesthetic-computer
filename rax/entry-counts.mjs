// Aggregate only. No connection IDs, profiles, URLs, user agents or event times.
import { appendFile, mkdir, readdir, unlink } from 'node:fs/promises';
import { join } from 'node:path';

export function entryCounts({ directory, now = Date.now, flushMs = 30000 } = {}) {
  const pending = new Map();
  const progress = new WeakMap();
  const day = () => new Date(now()).toISOString().slice(0, 10);
  let queue = Promise.resolve(), lastPrune;
  function observe(socket, event) {
    if (!directory || !Number.isInteger(event.slot) || event.slot < 1 || event.slot > 8 ||
        !['control', 'first'].includes(event.take) ||
        !['fresh', 'known', 'unknown'].includes(event.profile) ||
        !['open', 'input', 'jump'].includes(event.step)) return;
    let state = progress.get(socket);
    if (!state) {
      if (event.step !== 'open') return;
      state = { slot: event.slot, take: event.take, profile: event.profile, date: day(), next: 'open' };
      progress.set(socket, state);
    }
    if (state.slot !== event.slot || state.next !== event.step || state.take !== event.take || state.profile !== event.profile) return;
    state.next = { open: 'input', input: 'jump', jump: null }[event.step];
    const key = [state.date, state.slot, state.take, state.profile].join('/');
    if (!pending.has(key)) pending.set(key, { open: 0, input: 0, jump: 0 });
    pending.get(key)[event.step]++;
  }
  function flush() {
    if (!directory) return queue;
    const today = day();
    if (!pending.size && today === lastPrune) return queue;
    const rows = Array.from(pending);
    pending.clear();
    queue = queue.then(async () => {
      const earliest = new Date(now() - 34 * 86400000).toISOString().slice(0,10);
      await mkdir(directory, { recursive: true, mode: 0o700 });
      if (today !== lastPrune) {
        for (const file of await readdir(directory))
          if (/^\d{4}-\d\d-\d\d\.jsonl$/.test(file) && file.slice(0,10) < earliest)
            await unlink(join(directory,file)).catch(() => {});
        lastPrune = today;
      }
      for (const [key, totals] of rows) {
        const [date, slot, take, profile] = key.split('/');
        if (date >= earliest) await appendFile(join(directory, date + '.jsonl'),
          JSON.stringify({ slot: Number(slot), take, profile, ...totals }) + '\n', { mode: 0o600 });
      }
    }).catch(() => { console.warn('Rax entry totals could not be saved'); });
    return queue;
  }
  const timer = directory && setInterval(flush, flushMs);
  timer?.unref();
  return { observe, flush, close() { clearInterval(timer); return flush(); } };
}
