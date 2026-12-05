// ⏱️ The profiler: where a few seconds of this page's main thread went, read
// from outside (window.raxProfile, by a test or an agent: test/profile-app.mjs).
//
// Two ways of looking, the best the browser allows:
//   sample  the browser's own sampling profiler (the JS Self-Profiling API:
//           Chrome and Edge, on a page served with `?profile`, which asks for
//           `Document-Policy: js-profiling`). Every millisecond it notes the
//           whole stack, so every function is seen, exported or not.
//   probe   where there is no such thing (WebKit: the Mac app, Safari, the
//           phones), every method of every class the rax modules export is
//           wrapped for the while and timed, each call's own time apart from
//           what it called. Coarser (a function that is not a method is seen
//           only inside the method that called it) but it runs anywhere.
// Both are put beside the frame's own parts (view.mjs raxSections) and pace
// (stalls.mjs raxFrames). Numbers and code names only: nothing a person typed.

const WARM_MS = 400, HOT_PER_SECOND = 30000;
const sleep = (ms) => new Promise((done) => setTimeout(done, ms));
const short = (url) => String(url || '').replace(/^.*\/(?=[^/]+$)/, '').replace(/\?.*$/, '');

// 📋 Rows by name: { name, self, total, calls }, the costliest first, in ms.
function rows(table, top) {
  return [...table.values()]
    .map((r) => ({ ...r, self: +r.self.toFixed(1), total: +r.total.toFixed(1) }))
    .sort((a, b) => b.self - a.self || b.total - a.total)
    .slice(0, top);
}

// 🎯 The browser's sampler. Each sample stands for the time to the next one.
async function sample(ms) {
  const profiler = new globalThis.Profiler({ sampleInterval: 1, maxBufferSize: Math.ceil(ms * 2) + 1000 });
  await sleep(ms);
  const trace = await profiler.stop();
  const name = (f) => `${f.name || '(anonymous)'} ${short(trace.resources[f.resourceId])}${f.line ? ':' + f.line : ''}`;
  const table = new Map(), row = (key) => {
    let r = table.get(key);
    if (!r) table.set(key, (r = { name: key, self: 0, total: 0, calls: 0 }));
    return r;
  };
  let idle = 0, busy = 0;
  const { samples, stacks, frames } = trace;
  for (let i = 0; i < samples.length; i++) {
    const s = samples[i], next = samples[i + 1];
    const weight = Math.min(16, next ? next.timestamp - s.timestamp : 1);
    if (s.stackId === undefined) { idle += weight; continue; }
    busy += weight;
    const seen = new Set();
    let id = s.stackId, first = true;
    while (id !== undefined) {
      const key = name(frames[stacks[id].frameId]);
      const r = row(key);
      if (first) { r.self += weight; r.calls++; first = false; }
      if (!seen.has(key)) { r.total += weight; seen.add(key); }
      id = stacks[id].parentId;
    }
  }
  return { table, idle, busy, note: `${samples.length} samples` };
}

// 🪝 Every method of the classes the page's modules export, wrapped for `ms`.
async function probe(ms, filter = /\/rax\/|^[^/]*\/\/[^/]+\/[^/]+\.mjs/) {
  const page = location.origin;
  const urls = [...new Set(performance.getEntriesByType('resource').map((e) => e.name)
    .filter((u) => u.startsWith(page) && /\.mjs(\?|$)/.test(u) && !/profiler\.mjs/.test(u) && filter.test(u)))];
  const table = new Map(), undo = [], stack = [];
  const now = () => performance.now();
  for (const url of urls) {
    let mod;
    try { mod = await import(url); } catch { continue; } // (the same URL is the same module: its classes are the page's own)
    for (const [exported, value] of Object.entries(mod)) {
      if (typeof value !== 'function' || !value.prototype || !/^class\b/.test(Function.prototype.toString.call(value))) continue;
      const proto = value.prototype;
      for (const method of Object.getOwnPropertyNames(proto)) {
        if (method === 'constructor') continue;
        const d = Object.getOwnPropertyDescriptor(proto, method);
        if (!d || typeof d.value !== 'function' || !d.writable) continue;
        const original = d.value, key = `${exported}.${method} ${short(url)}`;
        const r = { name: key, self: 0, total: 0, calls: 0, restore: null };
        table.set(key, r);
        proto[method] = function (...args) {
          const t = now();
          stack.push(0);
          try { return original.apply(this, args); } finally {
            const took = now() - t, inner = stack.pop();
            r.total += took; r.self += took - inner; r.calls++;
            if (stack.length) stack[stack.length - 1] += took;
          }
        };
        r.restore = () => { proto[method] = original; };
        undo.push(r.restore);
      }
    }
  }
  // (A warm-up first: a method called thousands of times a second costs more wrapped than it does, so it is let go and its time is its caller's. Then the count begins again.)
  await sleep(WARM_MS);
  let freed = 0;
  for (const [k, r] of table) {
    if (r.calls > (HOT_PER_SECOND * WARM_MS) / 1000) { r.restore(); table.delete(k); freed++; }
    else { r.self = r.total = r.calls = 0; }
  }
  const began = now();
  await sleep(ms);
  undo.forEach((u) => u());
  for (const [k, r] of table) if (!r.calls) table.delete(k);
  const busy = [...table.values()].reduce((sum, r) => sum + r.self, 0);
  for (const r of table.values()) delete r.restore;
  return { table, idle: null, busy, note: `${undo.length - freed} methods in ${urls.length} modules for ${Math.round(now() - began)} ms; ${freed} called too often to time (counted in their callers). The coarse clock here makes one call's time rough; many are fair` };
}

// 🧾 One look: `mode` 'auto' (sample where it can, else probe), 'sample' or 'probe'.
export async function profile({ ms = 3000, mode = 'auto', top = 30, sections = null, frames = null } = {}) {
  ms = Math.max(200, Math.min(20000, Number(ms) || 3000));
  const canSample = typeof globalThis.Profiler === 'function';
  const how = mode === 'auto' ? (canSample ? 'sample' : 'probe') : mode;
  if (how === 'sample' && !canSample)
    return { ok: false, error: 'no sampling profiler here: Chrome or Edge, on a page opened with ?profile' };
  sections?.(); // (reading them clears their longest)
  let found;
  try { found = how === 'sample' ? await sample(ms) : await probe(ms); }
  catch (error) { return { ok: false, mode: how, error: String(error?.message || error) }; }
  const f = frames?.(Math.round(ms / 16), 25);
  return {
    ok: true, mode: how, ms, note: found.note,
    pace: f ? { fps: f.fps, frames: f.frames, work: f.work, render: f.render, gap: f.gap } : null,
    sections: sections?.() || null,
    busyMs: Math.round(found.busy), idleMs: found.idle === null ? null : Math.round(found.idle),
    top: rows(found.table, top),
  };
}
