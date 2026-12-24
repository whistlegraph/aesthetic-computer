// 📼 A bowl on tape, and a shadow bowl that plays the tape (2026-12-24, for
// one bowl on several boxes: replica.mjs, bowl-audit.mjs). The shadow is a
// second bowl on another box that nobody plays on. It is given what the live
// one is given and is compared with it as it goes, so that what a second box
// must be told is found out from real play before anyone depends on it.
//
// The tape is everything that reaches the bowl from outside it, in order:
//   c  a method of the bowl called from outside, with what it was given
//   =  a field of the bowl set from outside (seen at the next call: what
//      changed while none of the bowl's methods was running)
//   t  the clock: the bowl's `now` is held still between the server's calls
//   h  a function hung on the bowl for it to ask (nameOf, mayTrain, …)
//   > <  the bowl asking one of those, and the answer; what the server did
//      to the bowl while answering lies between the two
//   l  a seat's link (the one place the server writes inside the bowl on
//      every pong)
//   o  a thing with methods of its own hung on the bowl (the ball game, a
//      wall of paint). The bowl reaches it through a membrane:
//   r  the bowl reading a value off such a thing, written when it differs
//      from the last one read there; `> <` when it calls one of its
//      methods. What such a method does to the bowl from inside is
//      NOT on the tape: the shadow has the answer and not the doing
//   a  a list of the bowl's that the server emptied or cut in place
//      (`deaths`, drained after every step): what is left of it
//   ?  a field set to something that cannot be sent: a store, a wall of
//      paint, a thing holding sockets. The shadow goes without it, and
//      that is a known way for the two to part
//   #  what the bowl came to, every `digestEvery` ticks, to compare
// One line is one tick: a JSON list of records, written when `step` returns.
//
// The recorder must be put on a bowl as it is born (room.mjs `born`), before
// anything else touches it: a shadow starts from a new bowl too. `recordBowl`
// gives back `match`, the bowl as the server is to hold it: a Proxy whose
// reads, calls and sets are written down and then done to the bowl itself.
// Inside itself the bowl is untouched and pays nothing (a first recorder put
// a writing prototype under the bowl, as the audit does, and every call the
// bowl made to itself went through it: a tenth more CPU). It ends itself if
// it has used more than `most` ms of any five seconds (bowl-audit.mjs).
import { seedChance } from './replica.mjs';

const held = (v) => v !== null && typeof v === 'object';
const BIG = 4000, ARGS = 1 << 20; // characters: a field's new value past this is not sent; nor what a method was given
const MOST = 100; // ms of any five seconds (a server gives 250: a bowl's birth says its walls nine times, a tenth of a megabyte each)

// What JSON cannot say, said: a Map, a Set, a number that is not finite, nothing at all.
const replacer = (key, v) =>
  typeof v === 'function' ? { $f: 1 } : v === undefined ? { $u: 1 } : v instanceof Map ? { $map: [...v] } : v instanceof Set ? { $set: [...v] } : typeof v === 'number' && !Number.isFinite(v) ? { $n: String(v) } : v;
const reviver = (key, v) => (!held(v) ? v : v.$u ? undefined : v.$map ? new Map(v.$map) : v.$set ? new Set(v.$set) : v.$n ? Number(v.$n) : v.$f ? undefined : v);
// A thing that does, not only says: an instance of a class, or an object carrying functions.
const PLAIN = new Set([Object.prototype, Array.prototype, Map.prototype, Set.prototype, null]);
const lively = (v) => !ArrayBuffer.isView(v) && (!PLAIN.has(Object.getPrototypeOf(v)) || (!Array.isArray(v) && !(v instanceof Map) && !(v instanceof Set) && Object.values(v).some((x) => typeof x === 'function')));
const foreign = (v) => held(v) && ((typeof v.on === 'function' && typeof v.emit === 'function' && '_events' in v) || (typeof v.ref === 'function' && typeof v.unref === 'function'));
function say(v, limit = Infinity) {
  if (foreign(v)) return null;
  let text;
  try { text = JSON.stringify(v, replacer); } catch { return null; }
  return text === undefined ? '{"$u":1}' : text.length > limit ? null : text;
}

// What a bowl has come to, small enough to send every second: the tick, the
// state of chance, each body, and how many of each loose thing there are.
const COUNTED = ['bullets', 'rockets', 'items', 'loot', 'zombies', 'drones', 'events', 'stains', 'chalk', 'deaths', 'objects'];
export function bowlDigest(match) {
  const bodies = match.seats.map((s) => (s ? [s.player.x, s.player.y, s.player.z, s.player.yaw, s.player.health, s.player.score, +!!s.player.alive, s.ack] : null));
  const counts = COUNTED.map((key) => match[key]?.size ?? match[key]?.length ?? 0);
  return [match.tick, match.chance >>> 0, match.phase, bodies, counts];
}

export function recordBowl(match, { seed = 1, write, digestEvery = 60, most = MOST } = {}) {
  const lengths = new Map(), read = new Map(), links = [], unfed = new Map(), unsaid = new Map(), asked = new Map();
  const stats = { ticks: 0, records: 0, bytes: 0, calls: 0, writes: 0, asks: 0, reads: 0, ms: 0, worstMs: 0, ended: null, unfed, unsaid, asked };
  let wall = match.now, clock = wall.call(match), batch = [], mode = 'out', level = 0, stopped = false, lists = [];
  let windowAt = performance.now(), windowMs = 0;
  const count = (map, key) => map.set(key, (map.get(key) || 0) + 1);
  const emit = (text) => { batch.push(text); stats.records++; };
  const held_ = () => clock;
  const spend = (from) => {
    const now = performance.now(), ms = now - from;
    stats.ms += ms;
    if (ms > stats.worstMs) stats.worstMs = ms;
    if (now - windowAt > 5000) { windowAt = now; windowMs = 0; }
    if ((windowMs += ms) > most && !stopped) end(`used ${Math.round(windowMs)} ms of five seconds`);
  };
  function end(why) {
    if (stopped) return;
    stopped = true; stats.ended = why;
    batch.push(JSON.stringify(['x', why]));
    flush();
    if (match.now === held_) match.now = wall;
    for (const [key, hook] of hooks) if (match[key] === hook.wrapper) match[key] = hook.own;
    for (const [key, thing] of things) if (match[key] === thing.proxy) match[key] = thing.own;
  }
  function flush() {
    if (!batch.length) return;
    const line = '[' + batch.join(',') + ']';
    batch = [];
    stats.bytes += line.length + 1;
    try { write?.(line); } catch {}
  }
  // The bowl asking the server something: the question is marked, the server answers
  // (and may call the bowl while it does: those calls are taped), the answer is written.
  const hooks = new Map();
  function hang(key, own) {
    const mark = JSON.stringify(key);
    const wrapper = function (...args) {
      if (stopped || mode !== 'bowl') return own.apply(this, args); // (the server calling its own function is not the bowl asking)
      emit(`[">",${mark}]`);
      stats.asks++; count(asked, key);
      mode = 'out';
      let answer;
      try { return (answer = own.apply(this, args)); }
      finally {
        mode = 'bowl';
        let text = say(answer, BIG);
        if (text === null) { count(unsaid, '< ' + key); text = '{"$u":1}'; }
        emit(`["<",${mark},${text}]`);
      }
    };
    hooks.set(key, { own, wrapper });
    return wrapper;
  }
  // A thing with methods of its own, as the bowl reaches it: what it reads and what it is answered are written.
  // The server reaching through the bowl to the same thing gets the thing itself (`get` below).
  const things = new Map();
  function membrane(key, own) {
    const asks = new Map();
    const proxy = new Proxy(own, {
      get(target, prop) {
        const v = Reflect.get(target, prop, target);
        if (typeof prop === 'symbol') return v;
        if (typeof v !== 'function') {
          if (stopped || mode !== 'bowl') return v;
          stats.reads++;
          const name = key + '.' + prop;
          if (read.get(name) === v && (v !== undefined || read.has(name))) return v;
          read.set(name, v);
          let text = held(v) ? null : say(v, 400);
          if (text === null) { count(unsaid, `r ${name}`); text = '{"$o":1}'; }
          emit(`["r",${JSON.stringify(name)},${text}]`);
          return v;
        }
        let ask = asks.get(prop);
        if (ask?.of === v) return ask.fn;
        const mark = JSON.stringify(key + '.' + prop);
        const fn = function (...args) {
          if (stopped || mode !== 'bowl') return v.apply(target, args);
          emit(`[">",${mark}]`);
          stats.asks++; count(asked, key + '.' + prop);
          mode = 'out';
          let answer;
          try { return (answer = v.apply(target, args)); }
          finally {
            mode = 'bowl';
            let text = say(answer, BIG);
            if (text === null) { count(unsaid, `< ${key}.${prop}`); text = '{"$u":1}'; }
            emit(`["<",${mark},${text}]`);
          }
        };
        asks.set(prop, { of: v, fn });
        return fn;
      },
      set(target, prop, value) { target[prop] = value; return true; },
    });
    things.set(key, { own, proxy });
    return proxy;
  }
  // What only looking finds, before a call from outside: the clock, the lists the server
  // cut in place since the bowl last returned, and at a step each seat's link.
  function look(stepping) {
    const t = wall.call(match);
    if (t !== clock) { clock = t; emit(`["t",${t}]`); }
    for (const key of lists) {
      const v = match[key];
      if (!Array.isArray(v) || v.length === lengths.get(key)) continue;
      lengths.set(key, v.length);
      const text = v.length ? say(v, BIG) : '[]';
      if (text === null) { count(unfed, key + '[]'); emit(`["?",${JSON.stringify(key + '[]')}]`); } else emit(`["a",${JSON.stringify(key)},${text}]`);
    }
    if (!stepping) return;
    for (let i = 0; i < match.seats.length; i++) {
      const link = match.seats[i]?.link, text = link ? `${link.rtt},${link.jitter}` : '';
      if (text === (links[i] || '')) continue;
      links[i] = text;
      emit(link ? `["l",${i},${link.rtt},${link.jitter}]` : `["l",${i}]`);
    }
  }
  const remember = (stepping) => {
    if (stepping && match.tick % 60 === 0) lists = Object.keys(match).filter((key) => Array.isArray(match[key]));
    for (const key of lists) { const v = match[key]; if (Array.isArray(v)) lengths.set(key, v.length); }
  };
  // The bowl's methods as the server has them: written down, then the bowl's own, on the bowl itself.
  const outside = new Map();
  function method(name, own) {
    const mark = JSON.stringify(name), step = name === 'step';
    const fn = function (...args) {
      if (stopped || mode !== 'out') return own.apply(match, args);
      const top = level === 0, from = performance.now();
      if (top) look(step);
      let text = args.length ? say(args, ARGS) : '[]';
      if (text === null) { count(unsaid, name); text = 'null'; }
      emit(`["c",${mark},${text}]`);
      stats.calls++;
      spend(from);
      if (stopped) return own.apply(match, args);
      mode = 'bowl'; level++;
      try { return own.apply(match, args); }
      finally {
        level--; mode = 'out';
        if (top && !stopped) {
          const from = performance.now();
          remember(step);
          if (step) {
            stats.ticks++;
            if (match.tick % digestEvery === 0) emit(`["#",${JSON.stringify(bowlDigest(match))}]`);
            flush();
          }
          spend(from);
        }
      }
    };
    outside.set(name, { own, fn });
    return fn;
  }
  // The server's side of the bowl. Inside itself the bowl is as it was and pays nothing:
  // only what the server reads, calls and sets goes through here.
  const taped = new Proxy(match, {
    get(target, prop) {
      const v = target[prop];
      if (typeof v !== 'function' || typeof prop === 'symbol') return v; // (a method is given through this side even after the tape has ended: called on this side's `this` it would not be the bowl's)
      if (Object.hasOwn(target, prop)) return hooks.get(prop)?.wrapper === v ? hooks.get(prop).own : v; // (its own function, read back)
      const known = outside.get(prop);
      return known?.own === v ? known.fn : method(prop, v);
    },
    set(target, prop, value) {
      if (stopped || typeof prop === 'symbol' || prop === 'random' || prop === 'chance') { target[prop] = value; return true; }
      if (prop === 'now') { wall = value; clock = wall.call(target); emit(`["t",${clock}]`); return true; }
      if (!held(value) && typeof value !== 'function' && target[prop] === value && (value !== undefined || prop in target)) return true; // (set to what it is: nothing to say)
      const mark = JSON.stringify(prop);
      stats.writes++;
      if (typeof value === 'function') { target[prop] = hang(prop, value); emit(`["h",${mark}]`); return true; }
      if (held(value) && lively(value)) { target[prop] = membrane(prop, value); emit(`["o",${mark}]`); return true; }
      target[prop] = value;
      if (Array.isArray(value)) lengths.set(prop, value.length);
      const text = say(value, BIG);
      if (text === null) { count(unfed, prop); emit(`["?",${mark}]`); } else emit(`["=",${mark},${text}]`);
      return true;
    },
    deleteProperty(target, prop) {
      if (!stopped && typeof prop !== 'symbol' && prop in target) emit(`["=",${JSON.stringify(prop)},{"$u":1}]`);
      return delete target[prop];
    },
  });
  // The bowl as it is born, said first: chance from a seed, the clock held.
  seedChance(match, seed);
  match.now = held_;
  remember(false);
  lists = Object.keys(match).filter((key) => Array.isArray(match[key]));
  remember(false);
  emit(`["seed",${seed >>> 0}]`); emit(`["t",${clock}]`);
  return { match: taped, stats, stop: () => end('stopped'), get running() { return !stopped; } };
}

// The second bowl. `feed` takes one line of the tape, a whole tick, and does
// to this bowl what was done to the live one. `report` says how the two compare.
export class Shadow {
  constructor(match) {
    this.match = match;
    this.clock = 0;
    match.now = () => this.clock;
    this.queue = []; this.at = 0;
    this.last = new Map(); this.methods = new Set();
    this.ticks = 0; this.checks = 0; this.same = 0; this.parted = null; this.partedAt = [];
    this.worst = 0; this.apart = 0; this.errors = new Map(); this.strays = new Map(); this.missed = new Map(); this.unfed = new Set(); this.ended = null;
  }
  feed(line) {
    this.queue = JSON.parse(line, reviver); this.at = 0;
    this.run(null);
  }
  // Records in order. Inside an asking (`until` is its name) it runs to the answer and returns it.
  run(until) {
    const m = this.match, count = (map, key) => map.set(key, (map.get(key) || 0) + 1);
    while (this.at < this.queue.length) {
      const r = this.queue[this.at++];
      switch (r[0]) {
        case 'c':
          if (r[1] === 'step') this.ticks++;
          try { m[r[1]](...(r[2] || [])); } catch (error) { count(this.errors, `${r[1]}: ${String(error?.message).slice(0, 80)}`); }
          break;
        case 't': this.clock = r[1]; break;
        case '=': m[r[1]] = r[2]; break;
        case 'l': if (m.seats[r[1]]) { if (r.length > 2) m.seats[r[1]].link = { rtt: r[2], jitter: r[3] }; else delete m.seats[r[1]].link; } break;
        case 'h': m[r[1]] = this.stub(r[1]); break;
        case 'o': m[r[1]] = this.thing(r[1]); break;
        case 'r': this.last.set(r[1], r[2]); break; // (read there and not here: it is still the last value read)
        case 'a': if (Array.isArray(m[r[1]])) { m[r[1]].length = 0; m[r[1]].push(...r[2]); } else m[r[1]] = r[2]; break;
        case '?': this.unfed.add(r[1]); break;
        case 'seed': seedChance(m, r[1]); break;
        case '>': count(this.missed, r[1]); this.run(r[1]); break; // (the live bowl asked and this one did not: what was done while it was answered is still done)
        case '<': if (until !== null) { this.last.set(r[1], r[2]); return r[2]; } break;
        case '#': this.compare(r[1]); break;
        case 'x': this.ended = r[1]; break;
      }
    }
    return undefined;
  }
  stub(key) {
    return () => {
      const next = this.queue[this.at];
      if (next && next[0] === '>' && next[1] === key) { this.at++; return this.run(key); }
      this.strays.set(key, (this.strays.get(key) || 0) + 1); // (this bowl asked and the live one did not)
      return this.last.get(key);
    };
  }
  // A thing with methods of its own, as this bowl reaches it: the tape's readings and answers, in order.
  thing(key) {
    const stray = (name) => this.strays.set(name, (this.strays.get(name) || 0) + 1);
    return new Proxy({}, {
      get: (target, prop) => {
        if (typeof prop === 'symbol') return undefined;
        const name = key + '.' + prop, next = this.queue[this.at];
        if (next && next[0] === 'r' && next[1] === name) { this.at++; this.last.set(name, next[2]); return next[2]; }
        if ((next && next[0] === '>' && next[1] === name) || this.methods.has(name)) {
          this.methods.add(name);
          return () => {
            const now = this.queue[this.at];
            if (now && now[0] === '>' && now[1] === name) { this.at++; return this.run(name); }
            stray(name);
            return this.last.get(name);
          };
        }
        return this.last.get(name);
      },
      set: () => true,
    });
  }
  compare(live) {
    const mine = bowlDigest(this.match);
    this.checks++;
    if (JSON.stringify(mine) === JSON.stringify(live)) { this.same++; this.apart = 0; return; }
    const what = [];
    if (mine[0] !== live[0]) what.push('tick');
    if (mine[1] !== live[1]) what.push('chance');
    if (mine[2] !== live[2]) what.push('phase');
    let far = 0;
    for (let i = 0; i < Math.max(mine[3].length, live[3].length); i++) {
      const a = mine[3][i], b = live[3][i];
      if (!a !== !b) { what.push(`seat ${i} ${a ? 'only here' : 'only there'}`); continue; }
      if (!a) continue;
      far = Math.max(far, Math.hypot(a[0] - b[0], a[1] - b[1], a[2] - b[2]));
      if (JSON.stringify(a) !== JSON.stringify(b)) what.push(`body ${i}`);
    }
    live[4].forEach((n, i) => { if (n !== mine[4][i]) what.push(`${COUNTED[i]} ${mine[4][i]}≠${n}`); });
    this.apart = far; this.worst = Math.max(this.worst, far);
    this.parted ??= { tick: live[0], what };
    if (this.partedAt.length < 12 || live[0] % 3600 === 0) this.partedAt.push({ tick: live[0], cm: Math.round(far * 100), what: what.slice(0, 6) });
  }
  report() {
    const list = (map) => Object.fromEntries([...map].sort((a, b) => b[1] - a[1]).slice(0, 20));
    return { ticks: this.ticks, tick: this.match.tick, checks: this.checks, same: this.same, parted: this.parted, apartNowCm: Math.round(this.apart * 100), worstCm: Math.round(this.worst * 100),
      errors: list(this.errors), strays: list(this.strays), missed: list(this.missed), unfed: [...this.unfed], ended: this.ended, partedAt: this.partedAt };
  }
}
