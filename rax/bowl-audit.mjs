// 🔎 What changes a bowl, and who (2026-12-24, for one bowl on several
// boxes: replica.mjs). A second box can keep the same bowl only if it is told
// everything that changes it. Players' inputs are one such thing; the server
// also calls some forty of the bowl's methods, writes thirty-odd of its
// fields, and reaches inside it, from three hundred places. This watches one
// live bowl and writes the list down from play itself:
//   calls   each method of the bowl called from outside it, how often, and
//           how large its arguments are (what a box would have to send);
//   writes  each place in the bowl that changed while none of its methods
//           was running: the server's own hand, straight in;
//   outside what hangs on the bowl but is not the bowl (the shop, the paint
//           wall, the sessions): too large to be its state, or holding sockets.
// It only reads. The bowl's methods are called as they were, through a
// prototype that counts and then calls the bowl's own. Noting the whole bowl
// is a fifth of a millisecond and a tick has ten such moments, so only one
// tick in `every` is watched for writes; calls are counted on all of them.
const held = (v) => v !== null && typeof v === 'object';
// (Not state: a socket, a timer, a stream. A thing that holds one is the server's.)
const foreign = (v) => typeof v.on === 'function' && typeof v.emit === 'function' && '_events' in v || typeof v.ref === 'function' && typeof v.unref === 'function';
const LIMIT = 6000; // things under one of the bowl's own fields before it is taken to be the server's
const shape = (path) => path.replace(/\[\d+\]/g, '[]').replace(/\{[^}]*\}/g, '{}');
const brief = (v) => {
  if (typeof v === 'function') return 'ƒ';
  if (!held(v)) return typeof v === 'string' && v.length > 24 ? v.slice(0, 24) + '…' : v;
  return Array.isArray(v) ? `[${v.length}]` : v instanceof Map ? `Map(${v.size})` : v instanceof Set ? `Set(${v.size})` : `{${v.constructor?.name || 'Object'}}`;
};

// Every thing the bowl reaches, with the path to it and what it held.
function note(root, outside) {
  const notes = new Map();
  for (const top of Object.keys(root)) {
    if (outside.has(top)) continue;
    const first = root[top];
    if (!held(first)) continue;
    const stack = [[first, top]];
    let count = 0, bad = null;
    const mine = [];
    while (stack.length && !bad) {
      const [v, path] = stack.pop();
      if (notes.has(v) || Object.isFrozen(v)) continue;
      if (foreign(v)) { bad = 'holds a ' + (v.constructor?.name || 'socket'); break; }
      if (++count > LIMIT) { bad = `over ${LIMIT} things`; break; }
      let was;
      if (Array.isArray(v)) {
        was = v.slice();
        for (let i = 0; i < v.length; i++) if (held(v[i])) stack.push([v[i], `${path}[${i}]`]);
      } else if (ArrayBuffer.isView(v)) was = v.slice();
      else if (v instanceof Map) {
        was = [...v];
        for (const [k, x] of was) if (held(x)) stack.push([x, `${path}{${held(k) ? '·' : k}}`]);
      } else if (v instanceof Set) {
        was = [...v];
        for (const x of was) if (held(x)) stack.push([x, `${path}{·}`]);
      } else if (v instanceof WeakMap || v instanceof WeakSet || v instanceof Promise || v instanceof ArrayBuffer) continue;
      else {
        const keys = Object.keys(v), values = new Array(keys.length);
        for (let i = 0; i < keys.length; i++) { const x = (values[i] = v[keys[i]]); if (held(x)) stack.push([x, `${path}.${keys[i]}`]); }
        was = { keys, values };
      }
      notes.set(v, { path, was });
      mine.push(v);
    }
    if (bad) {
      for (const v of mine) notes.delete(v);
      outside.set(top, { is: first.constructor?.name || typeof first, why: bad });
    }
  }
  // The bowl's own fields: the top of every path.
  const keys = Object.keys(root).filter((k) => !outside.has(k));
  notes.set(root, { path: '', was: { keys, values: keys.map((k) => root[k]) } });
  return notes;
}

// What differs between two notings, as [path, before, after].
function differ(before, after) {
  const out = [];
  // (A field given a new thing that says the same as the old, as the server's per-tick lists are, is `same`.)
  const alike = (a, b) => { if (!held(a) || !held(b)) return false; try { const x = JSON.stringify(a); return x.length < 4000 && x === JSON.stringify(b); } catch { return false; } };
  const say = (path, a, b) => out.push([path, brief(a), brief(b), alike(a, b)]);
  for (const [v, { path, was }] of after) {
    const old = before.get(v);
    if (!old) continue; // (new since: its parent's field says so)
    const a = old.was, b = was;
    if (Array.isArray(v) || ArrayBuffer.isView(v)) {
      if (a.length !== b.length) say(`${path}.length`, a.length, b.length);
      const n = Math.min(a.length, b.length);
      for (let i = 0; i < n; i++) if (a[i] !== b[i] && !(a[i] !== a[i] && b[i] !== b[i])) say(`${path}[${i}]`, a[i], b[i]);
    } else if (v instanceof Map) {
      const was = new Map(a);
      for (const [k, x] of b) { if (!was.has(k)) say(`${path}{${held(k) ? '·' : k}}`, undefined, x); else if (was.get(k) !== x) say(`${path}{${held(k) ? '·' : k}}`, was.get(k), x); was.delete(k); }
      for (const [k, x] of was) say(`${path}{${held(k) ? '·' : k}}`, x, undefined);
    } else if (v instanceof Set) {
      const was = new Set(a);
      for (const x of b) if (!was.delete(x)) say(`${path}{·}`, undefined, x);
      for (const x of was) say(`${path}{·}`, x, undefined);
    } else {
      const dot = path ? path + '.' : '';
      for (let i = 0; i < b.keys.length; i++) {
        const k = b.keys[i], j = a.keys[i] === k ? i : a.keys.indexOf(k);
        if (j < 0) say(dot + k, undefined, b.values[i]);
        else if (a.values[j] !== b.values[i] && !(a.values[j] !== a.values[j] && b.values[i] !== b.values[i])) say(dot + k, a.values[j], b.values[i]);
      }
      for (let j = 0; j < a.keys.length; j++) if (!b.keys.includes(a.keys[j])) say(dot + a.keys[j], a.values[j], undefined);
    }
  }
  return out;
}

export function auditBowl(match, { every = 8 } = {}) {
  const proto = Object.getPrototypeOf(match), watching = Object.create(proto);
  const calls = new Map(), writes = new Map(), outside = new Map();
  let depth = 0, last = null, walks = 0, walkMs = 0, stopped = false, steps = 0, watched = 0;
  const from = match.tick, began = Date.now();
  const noted = () => { const at = performance.now(); const n = note(match, outside); walkMs += performance.now() - at; walks++; return n; };
  function enter(name, args) {
    // What changed since the bowl's last method returned was not the bowl's doing.
    if (last) for (const [path, a, b, same] of differ(last, noted())) {
      const key = shape(path);
      let w = writes.get(key);
      if (!w) writes.set(key, (w = { times: 0, same: 0, ticks: new Set(), example: null, before: name }));
      w.times++;
      if (same) w.same++;
      if (w.ticks.size < 100000) w.ticks.add(match.tick);
      w.example ??= { path, from: a, to: b };
    }
    let c = calls.get(name);
    if (!c) calls.set(name, (c = { times: 0, bytes: 0, sized: 0, most: 0, example: null }));
    c.times++;
    // (The size of one call in eight: what it would cost to send.)
    if (c.times % 8 === 1) {
      let text = '';
      try { text = JSON.stringify(args, (k, v) => (typeof v === 'function' ? 'ƒ' : v instanceof Map ? [...v] : v instanceof Set ? [...v] : v)) ?? ''; } catch { text = '"(not sayable)"'; }
      c.bytes += text.length; c.sized++;
      c.most = Math.max(c.most, text.length);
      c.example ??= text.length > 160 ? text.slice(0, 160) + '…' : text;
    }
  }
  for (let p = proto; p && p !== Object.prototype; p = Object.getPrototypeOf(p))
    for (const name of Object.getOwnPropertyNames(p)) {
      const d = Object.getOwnPropertyDescriptor(p, name);
      if (name === 'constructor' || typeof d.value !== 'function' || Object.hasOwn(watching, name)) continue;
      const own = d.value;
      watching[name] = function (...args) {
        if (stopped || this !== match) return own.apply(this, args);
        const first = depth === 0;
        if (first) enter(name, args);
        depth++;
        try { return own.apply(this, args); }
        finally {
          depth--;
          if (first) {
            // (A watched tick runs from one step's end to the next one's.)
            if (name === 'step' && (last = null, ++steps % every === 0)) watched++;
            if (name !== 'step' ? last : steps % every === 0) last = noted();
          }
        }
      };
    }
  Object.setPrototypeOf(match, watching);
  return {
    report() {
      const ticks = Math.max(1, match.tick - from);
      const round = (n) => Math.round(n * 100) / 100;
      return {
        ticks, watched, seconds: Math.round((Date.now() - began) / 1000), walkMs: round(walkMs / Math.max(1, walks)), walksATick: round(walks / ticks),
        calls: Object.fromEntries([...calls].sort((a, b) => b[1].times - a[1].times).map(([name, c]) => [name, { times: c.times, aTick: round(c.times / ticks), bytes: Math.round(c.bytes / Math.max(1, c.sized)), most: c.most, example: c.example }])),
        writes: Object.fromEntries([...writes].sort((a, b) => b[1].ticks.size - a[1].ticks.size).map(([path, w]) => [path, { times: w.times, same: w.same, ticks: w.ticks.size, share: round(w.ticks.size / Math.max(1, watched)), before: w.before, example: w.example }])),
        outside: Object.fromEntries(outside),
        hooks: Object.keys(match).filter((k) => typeof match[k] === 'function'),
      };
    },
    stop() {
      stopped = true;
      if (Object.getPrototypeOf(match) === watching) Object.setPrototypeOf(match, proto);
    },
  };
}
