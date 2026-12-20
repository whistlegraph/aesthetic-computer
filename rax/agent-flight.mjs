// The server binds the authenticated agent to one tab. Keep the tab in
// control of Escape and fit replies inside the room socket's 8 KB frame.
export const VERBS = Object.freeze(['state', 'describe', 'walkTo', 'look', 'move', 'stop', 'use', 'drop', 'jump', 'say', 'perf', 'stats']);
export const ANSWER_BYTES = 6500; // (under the /play socket's 8 KB, with room for the wrapper)

const size = (value) => new TextEncoder().encode(JSON.stringify(value ?? null)).length;

// An answer that fits: the nearest things kept when the list is long (the
// surface sorts them nearest first), long words cut, else a plain refusal.
export function fitAnswer(result, max = ANSWER_BYTES) {
  let out;
  try { out = JSON.parse(JSON.stringify(result ?? null)); } catch { return { ok: false, error: 'no answer' }; }
  if (size(out) <= max) return out;
  if (typeof out === 'string') {
    let cut = out.slice(0, Math.floor(max / 3));
    while (cut && size(cut + '…') > max) cut = cut.slice(0, -64);
    return cut + '…';
  }
  if (out && typeof out === 'object' && !Array.isArray(out)) {
    for (let i = 0; i < 40 && size(out) > max; i++) {
      const lists = Object.entries(out).filter(([, v]) => Array.isArray(v) && v.length);
      if (!lists.length) break;
      const [key, list] = lists.sort((a, b) => size(b[1]) - size(a[1]))[0];
      out[key] = list.slice(0, Math.floor(list.length / 2));
      out.cut = true;
    }
    for (const [key, value] of Object.entries(out)) {
      if (typeof value === 'string' && value.length > 1500) { out[key] = value.slice(0, 1500) + '…'; out.cut = true; }
    }
  }
  return size(out) <= max ? out : { ok: false, error: 'the answer was too long' };
}

export function createAgentFlight({ api, send, now = () => performance.now() }) {
  let flying = false, visibleUntil = 0;
  const active = new Set();
  const samples = new Map();

  function reset() {
    if (!flying) return;
    flying = false;
    for (const controller of samples.values()) controller.abort();
    samples.clear();
    active.clear();
    visibleUntil = 0;
    try { api.stop(); } catch {}
  }

  function release() {
    if (!flying) return false;
    send({ type: 'agent-release' });
    reset();
    return true;
  }

  async function run({ id, verb, args }) {
    if (!flying || !VERBS.includes(verb) || typeof api[verb] !== 'function') {
      send({ type: 'agent-done', id, result: { ok: false, error: flying ? 'no such call' : 'not flying' } });
      return;
    }
    const list = Array.isArray(args) ? args.slice(0, 2) : [];
    // Passive state polls must not keep the guide running between asks.
    const sample = verb === 'perf' && list[0]?.sampleMs !== undefined;
    const command = !sample && !['state', 'stats', 'describe', 'stop'].includes(verb);
    if (sample) {
      const controller = new AbortController();
      samples.set(id, controller);
      list[1] = controller.signal;
    }
    const call = {};
    if (command) {
      active.add(call);
      visibleUntil = now() + 480; // one stride for a quick action
    }
    let result;
    try { result = await api[verb](...list); } catch (error) { result = { ok: false, error: String(error?.message || error).slice(0, 200) }; }
    active.delete(call);
    if (sample && !samples.delete(id)) return;
    send({ type: 'agent-done', id, result: fitAnswer(result) });
  }

  return {
    // A message on the room's socket: true when it was the lane's.
    hear(data) {
      switch (data?.type) {
        case 'agent-flying': flying = true; return true;
        case 'agent-do': void run(data); return true;
        case 'agent-cancel':
          samples.get(data.id)?.abort();
          samples.delete(data.id);
          return true;
        case 'agent-gone': reset(); return true;
        default: return false;
      }
    },
    key: code => code === 'Escape' && release(),
    release,
    reset,
    flying: () => flying,
    working: board => flying && (active.size > 0 || now() < visibleUntil ||
      !!board?.asks?.some(a => a.status === 'working' || a.status === 'retrying')),
  };
}
