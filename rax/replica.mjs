// 🪞 One bowl on several boxes (2026-12-24, @jeffrey: "so we can get one
// bowl and try and get low pings everywhere by … relaying info to the local
// instance the player is connected to"). Under one server two players meet
// through both their trips to it: two in Europe played each other through
// California, 149 ms each. Here every box runs the whole bowl (match.mjs) and
// a player is on the nearest. The boxes send each other what their own
// players pressed, stamped with the tick it was taken at, and never a
// picture. A box steps at once with what it has; when a far box's input for
// a tick already stepped comes in, it puts the bowl back to before that tick
// and steps it again. Every box ends at the same bowl, since the same inputs
// at the same ticks make the same bowl on the same kind of machine (measured
// that day: Kansas City and Amsterdam agree to the bit over 7200 ticks; an
// ARM Mac and an x64 box differ in the sixteenth place, so the boxes must be
// of one architecture).
//
// This file is the putting back and stepping again. It is not yet wired to
// the server: what the server does once for a tick (a death counted, a build
// saved, a round sent to the room beside) is still to be given to one box.

// What a bowl holds, noted so it can be put back: every thing it reaches,
// with what that thing held. The things themselves stay the ones they are (a
// callback or a class's own private parts still belong to them after), and
// only what they hold is set back. Functions and frozen things are the
// code's own and are passed over, as is anything in `same` (the room's
// walls: thousands of boxes nothing moves). A class that keeps something
// where no one outside can read it (a `#field`) gives it here under REWIND:
// a method that notes it and returns the putting back.
export const REWIND = Symbol.for('rax.rewind');
const held = (v) => v !== null && typeof v === 'object';
export function saveBowl(root, same = []) {
  const seen = new Set(same), notes = [], stack = [root];
  while (stack.length) {
    const v = stack.pop();
    if (seen.has(v) || Object.isFrozen(v)) continue;
    seen.add(v);
    if (Array.isArray(v)) {
      notes.push(v, v.slice());
      for (let i = 0; i < v.length; i++) if (held(v[i])) stack.push(v[i]);
    } else if (ArrayBuffer.isView(v)) notes.push(v, v.slice());
    else if (v instanceof Map) {
      const all = [...v];
      notes.push(v, all);
      for (const [k, x] of all) { if (held(k)) stack.push(k); if (held(x)) stack.push(x); }
    } else if (v instanceof Set) {
      const all = [...v];
      notes.push(v, all);
      for (const x of all) if (held(x)) stack.push(x);
    } else if (v instanceof WeakMap || v instanceof WeakSet || v instanceof Promise || v instanceof ArrayBuffer) continue; // (a cache or a handle: the same one after)
    else {
      const keys = Object.keys(v), values = new Array(keys.length);
      for (let i = 0; i < keys.length; i++) { const x = (values[i] = v[keys[i]]); if (held(x)) stack.push(x); }
      notes.push(v, { keys, values, own: v[REWIND]?.() });
    }
  }
  return notes;
}
// Back to a noted bowl. Whatever was made since is let go.
export function restoreBowl(root, notes) {
  for (let n = 0; n < notes.length; n += 2) {
    const v = notes[n], was = notes[n + 1];
    if (Array.isArray(v)) {
      v.length = was.length;
      for (let i = 0; i < was.length; i++) v[i] = was[i];
    } else if (ArrayBuffer.isView(v)) v.set(was);
    else if (v instanceof Map) { v.clear(); for (const [k, x] of was) v.set(k, x); }
    else if (v instanceof Set) { v.clear(); for (const x of was) v.add(x); }
    else {
      const { keys, values } = was;
      for (const key of Object.keys(v)) if (!keys.includes(key)) delete v[key];
      for (let i = 0; i < keys.length; i++) v[keys[i]] = values[i];
      was.own?.();
    }
  }
  return root;
}

// 🎲 Chance that goes back with the bowl: its place in the sequence is the
// bowl's own (`match.chance`), so a tick stepped again draws what it drew.
export function seedChance(match, seed) {
  match.chance = seed >>> 0;
  match.random = () => {
    let a = (match.chance = (match.chance + 0x6d2b79f5) | 0);
    let t = Math.imul(a ^ (a >>> 15), 1 | a);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

// One box's bowl. `local` takes what a player on this box pressed and gives
// back the word to send the other boxes; `remote` takes theirs; `step` is
// the tick. `keep`: how many ticks back it can go (a word older than that
// cannot be placed: `lost` counts them, and the bowls have parted).
// 🔮 `guess`: a far player whose word for a tick has not come is taken to be
// doing what they last did (turned the same way, the same keys down), not
// to be standing still, which is what the bowl does for a late hand of its
// own. Their word, when it comes, takes the guess's place. A guess is only
// ever this box's picture of the present; it is in no box's truth.
export class Replica {
  constructor(match, { keep = 30, same = [], guess = true } = {}) {
    this.match = match;
    this.keep = keep;
    this.same = same;
    this.words = new Map(); // tick → Map(seat → commands)
    this.saves = new Map(); // tick → the bowl before that tick was stepped
    this.from = Infinity; // the earliest tick already stepped that a word has since come for
    this.rewinds = 0; // ticks on which it went back
    this.again = 0; // ticks stepped a second time
    this.lost = 0;
    this.guess = guess;
    this.here = new Set(); // the seats whose players are on this box
    this.latest = new Map(); // seat → the newest word of theirs to come, { tick, command }
  }
  put(tick, seat, commands) {
    let row = this.words.get(tick);
    if (!row) this.words.set(tick, (row = new Map()));
    row.set(seat, commands);
    const last = commands.at(-1), had = this.latest.get(seat);
    if (last && !(had?.tick > tick)) this.latest.set(seat, { tick, command: last });
  }
  local(seat, commands) {
    const tick = this.match.tick + 1;
    this.here.add(seat);
    this.put(tick, seat, commands);
    return { tick, seat, commands };
  }
  remote({ tick, seat, commands }) {
    if (tick <= this.match.tick && !this.saves.has(tick)) { this.lost++; return false; }
    this.put(tick, seat, commands);
    if (tick <= this.match.tick && tick < this.from) this.from = tick;
    return true;
  }
  advance() {
    const tick = this.match.tick + 1;
    this.saves.set(tick, saveBowl(this.match, this.same));
    this.saves.delete(tick - this.keep);
    this.words.delete(tick - this.keep);
    const row = this.words.get(tick);
    // (By seat, whatever order the words came in.)
    if (row) for (const seat of [...row.keys()].sort((a, b) => a - b)) this.match.input(seat, row.get(seat));
    if (this.guess) for (const [seat, { tick: at, command }] of this.latest) {
      if (this.here.has(seat) || at >= tick || row?.has(seat) || !this.match.seats[seat]) continue;
      // (Held things only: a press is not pressed again by a guess.)
      const { seq, yaw, pitch, fwd, right, buttons } = command;
      this.match.input(seat, [{ seq: seq + tick - at, yaw, pitch, fwd, right, buttons }]);
    }
    this.match.step();
  }
  // Back to the earliest tick a word has since come for, and forward again to now.
  settle() {
    const now = this.match.tick;
    if (this.from <= now) {
      restoreBowl(this.match, this.saves.get(this.from));
      this.rewinds++;
      while (this.match.tick < now) { this.advance(); this.again++; }
    }
    this.from = Infinity;
  }
  step() {
    this.settle();
    this.advance();
  }
}
