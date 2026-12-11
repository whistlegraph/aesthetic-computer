// memory-sync.mjs — the person's memory, kept in the cloud and unreadable there.
//
// person-memory.mjs seals every record with a key derived from the person's
// own memory key. This sends those sealed records to Aesthetic Computer and
// brings back the ones their other devices sent. The server sees an account,
// opaque ids, ciphertext and a check value; it never sees the key or a word.
//
// Order of one round: what was forgotten here is removed there, then what is
// new there is read, then what is new here is sent. Nothing waits on it: a
// turn never blocks, a failure is silent and the next round tries again.
import { SITE, USER_AGENT } from "./ac-session.mjs";

export const PUSH_BATCH = 500;
const PULL_ROUNDS = 40;              // 40 pages of 500 is more than a store holds

export function createMemorySync({
  memory, token, site = process.env.AESEL_SITE || SITE, userAgent = USER_AGENT, fetch: request = globalThis.fetch,
  now = Date.now, pushDelay = 4000, pullEvery = 5 * 60 * 1000, timeout = 15000,
} = {}) {
  const url = `${site}/api/aesel-memory`;
  let book = null;                   // {cursor, epoch, have:Set, deletes:Set, deleteAll}
  let running = null, timer = null, interval = null, lastPull = 0, lastError = "", stopped = false;

  const fresh = () => ({ cursor: 0, epoch: null, have: new Set(), deletes: new Set(), deleteAll: false });
  function open() {
    if (book) return book;
    const saved = memory.loadSync();
    book = fresh();
    if (saved) {
      book.cursor = Number(saved.cursor) || 0; book.epoch = saved.epoch ?? null;
      book.have = new Set(saved.have || []); book.deletes = new Set(saved.deletes || []); book.deleteAll = Boolean(saved.deleteAll);
    }
    return book;
  }
  const save = () => memory.saveSync({ cursor: book.cursor, epoch: book.epoch, have: [...book.have], deletes: [...book.deletes], deleteAll: book.deleteAll });

  const active = () => !stopped && Boolean(memory?.enabled) && Boolean(memory.cloud) && !memory.error && typeof token === "function";

  async function call(method, { query = "", body } = {}) {
    const bearer = await token();
    if (!bearer) throw new Error("signed out");
    const response = await request(`${url}${query}`, {
      method,
      headers: { Authorization: `Bearer ${bearer}`, "User-Agent": userAgent, ...(body ? { "Content-Type": "application/json" } : {}) },
      ...(body ? { body: JSON.stringify(body) } : {}),
      signal: AbortSignal.timeout(timeout),
    });
    let data = {}; try { data = await response.json(); } catch {}
    return { status: response.status, ok: response.ok, data: data || {} };
  }

  // Everything was erased from another device. What the server held is gone
  // here too; what this device never sent stays and is sent again.
  function erasedElsewhere(epoch) {
    memory.drop([...book.have]);
    book = { ...fresh(), epoch };
    memory.setCloudState({ mismatch: false, full: false });
  }

  function seen(data) {
    if (data.epoch === undefined || data.epoch === null) return;
    if (book.epoch !== null && data.epoch !== book.epoch) erasedElsewhere(data.epoch);
    else book.epoch = data.epoch;
  }

  async function round() {
    open();
    const state = memory.cloudState();
    // 1. removals owed
    if (book.deleteAll) {
      const reply = await call("DELETE", { body: { all: true } });
      if (!reply.ok) throw new Error(`delete ${reply.status}`);
      book = { ...fresh(), epoch: reply.data.epoch ?? null };
      memory.setCloudState({ mismatch: false, full: false });
      save();
    }
    while (book.deletes.size) {
      const ids = [...book.deletes].slice(0, PUSH_BATCH);
      const reply = await call("DELETE", { body: { ids } });
      if (!reply.ok && reply.status !== 404) throw new Error(`delete ${reply.status}`);
      for (const id of ids) { book.deletes.delete(id); book.have.delete(id); }
      save();
    }
    // 2. what is new there
    for (let page = 0; page < PULL_ROUNDS; page++) {
      const reply = await call("GET", { query: `?since=${book.cursor}&limit=${PUSH_BATCH}` });
      if (!reply.ok) throw new Error(`read ${reply.status}`);
      const before = book.epoch;
      seen(reply.data);
      if (before !== null && book.epoch !== before) { save(); continue; }   // erased elsewhere: read again from 0
      if (!reply.data.keyCheck && book.have.size && reply.data.epoch === undefined) { erasedElsewhere(null); save(); continue; }
      if (reply.data.keyCheck && reply.data.keyCheck !== memory.keyCheck) {
        memory.setCloudState({ mismatch: true }); save();
        return { ok: false, mismatch: true };
      }
      const arrived = [], gone = [];
      for (const record of reply.data.records || []) {
        if (!record?.id) continue;
        if (record.deleted) { gone.push(record.id); book.have.delete(record.id); book.deletes.delete(record.id); }
        else { book.have.add(record.id); if (!memory.has(record.id)) arrived.push({ id: record.id, blob: record.blob }); }
      }
      if (gone.length) memory.drop(gone);
      if (arrived.length) memory.absorb(arrived);
      const next = Number(reply.data.cursor);
      const moved = Number.isFinite(next) && next > book.cursor;
      if (Number.isFinite(next)) book.cursor = next;
      save();
      if (!reply.data.more || !moved) break;
    }
    lastPull = now();
    if (state.mismatch) memory.setCloudState({ mismatch: false });
    // 3. what is new here
    const owed = memory.ids().filter((id) => !book.have.has(id));
    for (let start = 0; start < owed.length; start += PUSH_BATCH) {
      const records = [];
      for (const id of owed.slice(start, start + PUSH_BATCH)) { const blob = memory.blob(id); if (blob) records.push({ id, blob }); }
      if (!records.length) continue;
      const reply = await call("POST", { body: { keyCheck: memory.keyCheck, records } });
      if (reply.status === 409) { memory.setCloudState({ mismatch: true }); save(); return { ok: false, mismatch: true }; }
      if (reply.status === 413) { memory.setCloudState({ full: true }); save(); return { ok: false, full: true }; }
      if (!reply.ok) throw new Error(`write ${reply.status}`);
      seen(reply.data);
      // A forgotten id stays taken on the server and is not accepted again;
      // either way the server has had its say about these.
      for (const record of records) book.have.add(record.id);
      save();
    }
    memory.setCloudState({ lastSync: now(), full: false });
    return { ok: true };
  }

  function sync() {
    if (!active()) return Promise.resolve({ ok: false, off: true });
    if (running) return running;
    running = round().then((result) => { lastError = ""; return result; },
      (error) => { lastError = String(error?.message || error); return { ok: false, error: lastError }; })
      .finally(() => { running = null; });
    return running;
  }

  // Shortly after a turn, not on it.
  function poke(delay = pushDelay) {
    if (!active() || timer) return;
    timer = setTimeout(() => { timer = null; void sync(); }, delay);
    timer.unref?.();
  }

  const unlisten = memory.listen?.((event) => {
    open();
    if (event.type === "removed") { for (const id of event.ids || []) if (book.have.has(id)) book.deletes.add(id); save(); poke(); }
    else if (event.type === "cleared") { book = { ...fresh(), epoch: book.epoch, deleteAll: true }; save(); poke(0); }
    else if (event.type === "rekeyed") { book = fresh(); save(); poke(0); }
    else if (event.type === "added") poke();
  }) || (() => {});

  return {
    get active() { return active(); },
    start() {
      if (!active()) return;
      void sync();
      if (!interval) { interval = setInterval(() => { if (now() - lastPull >= pullEvery) void sync(); }, Math.min(pullEvery, 60000)); interval.unref?.(); }
    },
    poke, sync,
    status() {
      const state = memory.cloudState();
      const pending = book ? memory.ids().filter((id) => !book.have.has(id)).length + book.deletes.size : null;
      return { cloud: Boolean(memory.cloud), ...state, pending, error: lastError };
    },
    // What is owed, sent before the window closes, within a short limit.
    async flush(limit = 1500) {
      if (!active()) return;
      if (timer) { clearTimeout(timer); timer = null; }
      await Promise.race([sync(), new Promise((resolve) => { const wait = setTimeout(resolve, limit); wait.unref?.(); })]);
    },
    stop() { stopped = true; if (timer) clearTimeout(timer); if (interval) clearInterval(interval); timer = interval = null; unlisten(); },
  };
}
