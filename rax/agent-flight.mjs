// 🛸 The tab's half of the agent lane (agent-lane.mjs on the server,
// 2026-12-09): an agent holding this person's token (Aesel's RAX cockpit)
// asks to fly the drone; a plate asks here, ⏎ lets it and esc says no. Once
// the server says the yes was taken, each call it passes on is run on the
// page's own agent surface (agent.mjs: rax.state(), walkTo(), look() …) and
// the answer sent back, cut to fit the socket's 8 KB frame. esc takes the
// stick back at any time, and the agent leaving lets go of it.

export const VERBS = Object.freeze(['state', 'describe', 'walkTo', 'look', 'move', 'stop', 'use', 'drop', 'jump', 'say', 'perf', 'stats']);
export const ANSWER_BYTES = 6500; // (under the /play socket's 8 KB, with room for the wrapper)
const SHOW_MS = 3500; // How long a call stays on the plate.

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

// A call in a few words, for the plate.
export function callWords(verb, args = []) {
  const [first] = args;
  const what = typeof first === 'string' ? first : first && typeof first === 'object'
    ? Number.isFinite(first.x) ? `${Math.round(first.x)}, ${Math.round(first.z)}` : Number.isFinite(first.yaw) ? `${Math.round(first.yaw)}°` : '' : '';
  const words = {
    state: 'looks around', describe: 'looks around', walkTo: `walks to ${what}`, look: `looks ${what}`,
    move: 'moves', stop: 'stops', use: 'uses', drop: 'drops', jump: 'jumps', say: `says "${what}"`, perf: 'times a frame', stats: 'shows the ` panel',
  }[verb] || verb;
  return words.trim().slice(0, 40);
}

export function createAgentFlight({ api, send, now = () => performance.now() }) {
  let asking = null; // { ask, name }
  let flying = null; // { name, last, lastAt }

  function answer(yes) {
    if (!asking) return false;
    send({ type: 'agent-answer', ask: asking.ask, yes });
    asking = null;
    return true;
  }

  function release() {
    if (!flying) return false;
    send({ type: 'agent-release' });
    flying = null;
    try { api.stop(); } catch {}
    return true;
  }

  async function run({ id, verb, args }) {
    if (!flying || !VERBS.includes(verb) || typeof api[verb] !== 'function') {
      send({ type: 'agent-done', id, result: { ok: false, error: flying ? 'no such call' : 'not flying' } });
      return;
    }
    const list = Array.isArray(args) ? args.slice(0, 2) : [];
    // (A cockpit reads state every second; only what the drone does goes on the plate.)
    if (verb !== 'state') Object.assign(flying, { last: callWords(verb, list), lastAt: now() });
    let result;
    try { result = await api[verb](...list); } catch (error) { result = { ok: false, error: String(error?.message || error).slice(0, 200) }; }
    send({ type: 'agent-done', id, result: fitAnswer(result) });
  }

  return {
    // A message on the room's socket: true when it was the lane's.
    hear(data) {
      switch (data?.type) {
        case 'agent-ask': if (!flying && typeof data.ask === 'string') asking = { ask: data.ask, name: String(data.name || 'an agent').slice(0, 40) }; return true;
        case 'agent-ask-over': if (asking?.ask === data.ask) asking = null; return true;
        case 'agent-flying': flying = { name: String(data.name || 'an agent').slice(0, 40), last: null, lastAt: now() }; return true;
        case 'agent-do': void run(data); return true;
        case 'agent-gone':
          asking = null;
          if (flying) { flying = null; try { api.stop(); } catch {} }
          return true;
        default: return false;
      }
    },
    // A key, when nothing is being typed: true when the lane spent it.
    key(code) {
      if (asking && (code === 'Enter' || code === 'NumpadEnter')) return answer(true);
      if (asking && code === 'Escape') return answer(false);
      if (flying && code === 'Escape') return release();
      return false;
    },
    answer,
    release,
    // The socket went: whatever was asked or flying went with it (the server ends the lane).
    reset() { asking = null; flying = null; },
    flying: () => !!flying,
    // What the plate over the picture says now, or null.
    plate(t = now()) {
      if (asking) return { kind: 'ask', name: asking.name };
      // Flying, it stays up (whose hands, and esc to take them back), with the last thing done for a while.
      if (flying) return { kind: 'flying', name: flying.name, last: t - flying.lastAt < SHOW_MS ? flying.last : null };
      return null;
    },
  };
}
