// 🗣️ rax speaks: its calls to action in @jeffrey's own voice, on the tower's key
// and on the room's beat. The clips are made ahead by rax/voice/generate.mjs and
// kept under rax/voice/ (manifest.json + clips/*.mp3); this module only fetches
// those files. It never asks a voice service for anything.
//
//   const voice = createVoice({
//     audio: () => sfx.audio,                        // the page's AudioContext (null until it wakes)
//     clock: () => Date.now() + (clockOffset || 0),  // the room's shared clock, in ms
//     warm: ['5', '4', '3', '2', '1'],               // decoded ahead: a countdown cannot wait for a fetch
//   });
//   voice.say('grab');                               // on the next beat
//   voice.say('double-kill', { when: 'now' });       // at once
//   voice.say('wait for wave 3 on the bell');        // the game's own text: put together from cached words
//   voice.say('3', { when: second * 1000 });         // its stressed syllable ON that instant of the clock
//   voice.goal(goal);                                // each frame: speaks a goal's text once, when it changes
//   voice.drop('goal');                              // a line that is no longer true is taken back
//
// A line is one clip or several. Each clip's manifest row says where its stressed
// syllable falls (`stress`, seconds in), so a line is started early by that much
// and the syllable lands on the beat. Lines never talk over each other: they wait
// their turn (one voice), a line with a higher `priority` cuts in, a line that
// has waited past its `ttl` is never said, and a line with a `key` replaces any
// line of the same key still waiting.
//
// Everything above "createVoice" is pure (no page, no sound): rax/test/voice.test.mjs.

// The words a clip stands for: lower case, digits kept, everything else a space.
export const norm = (s) => String(s ?? '').toLowerCase().replace(/[^a-z0-9]+/g, ' ').trim();

// 🧩 The rule for a line nobody recorded whole: its words are covered left to right
// by the LONGEST clips that fit ("wait for wave 3 on the bell" → wait-for-wave, 3,
// on-the-bell). A clip's own id is itself. If any word is left uncovered the line
// is not said at all (null): half a sentence is worse than none.
export function phraseFor(text, manifest) {
  const clips = manifest?.clips || {};
  if (clips[text]) return [text];
  const words = norm(text).split(' ').filter(Boolean);
  if (!words.length) return null;
  const table = new Map(); // "wait for wave" → id
  for (const [id, c] of Object.entries(clips)) for (const m of c.match?.length ? c.match : [norm(c.text)]) if (!table.has(m)) table.set(m, id);
  const out = [];
  for (let i = 0; i < words.length;) {
    let found = null;
    for (let n = words.length - i; n > 0 && !found; n--) {
      const id = table.get(words.slice(i, i + n).join(' '));
      if (id) { found = id; i += n; }
    }
    if (!found) return null;
    out.push(found);
  }
  return out;
}

// 🥁 The first instant at or after `ms` that is on the grid: a multiple of `step` ms of the clock (plus `phase`).
// (rax's beat is 120 a minute, a kick on each second and its half: step 500. A bar of it is a second: 1000.)
export const nextGrid = (ms, step = 500, phase = 0) => Math.ceil((ms - phase - 1e-6) / step) * step + phase;

const STEPS = { beat: 500, half: 250, second: 1000, bar: 1000 };

// 🗓️ When each clip of a line starts, in clock ms. → [{ id, start, land, end, skip }] or null (too late to land).
//   clips  [{ id, dur, stress }] (seconds)
//   now    the clock, ms
//   when   'now': at once · 'beat' | 'half' | 'second': the stress on the next of those ·
//          a number: the stress on exactly that instant of the clock
//   lead   ms it takes to get a sound started (never asked to start sooner than now + lead)
// Later clips follow on: each one's stress on the next `join` grid step that lets it start after the one before
// has ended (`overlap` ms of its tail may be talked over); after 'now' they simply follow, end to start.
// An exact instant that cannot be reached whole is met by starting INSIDE the clip (`skip` ms in), as long as
// the stress itself has not gone by; past that it is null, and the line is not said.
export function plan(clips, { now, when = 'beat', lead = 30, step = 500, join = 250, overlap = 40, phase = 0 } = {}) {
  const out = [];
  let free = now + lead; // the first instant the voice is free
  for (const [i, c] of clips.entries()) {
    const stress = (c.stress || 0) * 1000, dur = c.dur * 1000;
    let start, skip = 0;
    if (i === 0 && typeof when === 'number') {
      start = when - stress;
      if (start < free) { skip = free - start; if (skip > stress + 20) return null; start = free; }
    } else if (when === 'now') {
      start = free;
    } else {
      const grid = i === 0 ? (STEPS[when] || step) : join;
      start = nextGrid(free + stress, grid, phase) - stress;
    }
    out.push({ id: c.id, start, land: start - skip + stress, end: start + dur - skip, skip });
    free = start + dur - skip - overlap;
  }
  return out;
}

// 🎟️ Whose turn it is. Pure: every time is handed in (clock ms).
//   add(line, now)   line: { ids, key?, priority = 0, ttl = 4000, … } → 'queued' | 'cut' (it should cut in on what is being said)
//   next(now)        the line to say now, or null (one is being said, or none is waiting). Stale lines are thrown out here.
//   began(line, until)  it is being said until `until`
//   drop(key)        take back what waits under a key → true if the line being said has that key (the caller stops it)
export class Turns {
  constructor() { this.waiting = []; this.current = null; this.until = 0; this.n = 0; }
  add(line, now) {
    const l = { priority: 0, ttl: 4000, ...line, asked: now, n: this.n++ };
    if (l.key != null) this.waiting = this.waiting.filter((w) => w.key !== l.key);
    this.waiting.push(l);
    this.waiting.sort((a, b) => b.priority - a.priority || a.n - b.n);
    return this.current && now < this.until && l.priority > (this.current.priority || 0) ? 'cut' : 'queued';
  }
  busy(now) { return !!this.current && now < this.until; }
  next(now, ready = () => true) {
    this.waiting = this.waiting.filter((l) => now - l.asked <= l.ttl && !(typeof l.when === 'number' && now > l.when));
    if (this.busy(now)) return null;
    this.current = null;
    const i = this.waiting.findIndex((l) => ready(l));
    return i < 0 ? null : this.waiting.splice(i, 1)[0];
  }
  began(line, until) { this.current = line; this.until = until; }
  stop() { this.current = null; this.until = 0; }
  drop(key) {
    this.waiting = key == null ? [] : this.waiting.filter((l) => l.key !== key);
    return !!this.current && (key == null || this.current.key === key);
  }
}

// Where a decoded clip's sound really starts (the first sample over 0.05), in seconds: an mp3 decoder may add
// or keep a few ms of quiet before it, and the manifest says where the generator found it (`head`).
export function headOf(samples, rate, threshold = 0.05) {
  for (let i = 0; i < samples.length; i++) if (samples[i] > threshold || samples[i] < -threshold) return i / rate;
  return null; // (never that loud: nothing to go by)
}

// —————————————————————————————————————————————————————————————————————————
// 🔊 The player.
//   audio    () => AudioContext | null
//   clock    () => ms, the shared clock
//   output   (at) => AudioNode to play into (none: the context's destination). `at` is say()'s { x, y, z }, if given.
//   base     where voice/manifest.json is (default: beside this module)
//   volume   0…1 over every line (voice.volume can be set later; voice.muted too)
//   warm     ids to fetch and decode as soon as there is sound (a countdown's numbers: they have no time to be fetched)
export function createVoice({ audio, clock, output = null, base = new URL('./voice/', import.meta.url), volume = 0.6, step = 500, warm = null, fetcher = (u) => fetch(u) } = {}) {
  const turns = new Turns();
  const buffers = new Map(); // id → AudioBuffer | Promise | null (failed)
  let manifest = null, asked = null, speaking = null, timer = null, goalText = '', goalAt = 0;
  const rested = new Map(); // a goal's words → when they were last said
  const phrases = new Map(); // text → ids | null, worked out once
  const phrase = (text) => { if (!phrases.has(text)) phrases.set(text, phraseFor(text, manifest)); return phrases.get(text); };
  const self = { volume, muted: false };

  // The manifest, once, the first time anything wants it. A page whose server has no voice plays on, silent.
  const load = () => (asked ||= Promise.resolve(fetcher(new URL('manifest.json', base)))
    .then((r) => (r.ok ? r.json() : null)).then((m) => { manifest = m || { clips: {} }; return manifest; })
    .catch(() => (manifest = { clips: {} })));

  // A clip, fetched and decoded the first time it is wanted.
  function clip(id) {
    if (buffers.has(id)) return buffers.get(id);
    const a = audio?.(), c = manifest?.clips?.[id];
    if (!a || !c) return null;
    const p = Promise.resolve(fetcher(new URL(c.file, base))).then((r) => (r.ok ? r.arrayBuffer() : null)).then((b) => b && a.decodeAudioData(b))
      .then((buffer) => {
        if (buffer) { const head = headOf(buffer.getChannelData(0), buffer.sampleRate); buffer.shift = head === null ? 0 : head - (c.head || 0); } // (this decoder's own lead-in)
        buffers.set(id, buffer || null); pump(); return buffer || null;
      }).catch(() => { buffers.set(id, null); pump(); return null; });
    buffers.set(id, p);
    return p;
  }
  const decoded = (id) => { const b = buffers.get(id); return b && typeof b.then !== 'function' ? b : null; };
  const failed = (l) => l.ids.some((id) => buffers.get(id) === null);

  function hush(fade = 0.04) {
    const a = audio?.();
    if (speaking && a) {
      const t = a.currentTime;
      try { speaking.gain.gain.cancelScheduledValues(t); speaking.gain.gain.setValueAtTime(speaking.gain.gain.value, t); speaking.gain.gain.linearRampToValueAtTime(0, t + fade); } catch {}
      for (const s of speaking.sources) try { s.stop(t + fade + 0.01); } catch {}
    }
    speaking = null; turns.stop();
  }

  function pump() {
    clearTimeout(timer); timer = null;
    const a = audio?.();
    if (!a || a.state !== 'running') { turns.waiting = []; return; } // (sound went away: what waited is stale)
    if (!manifest) return; // (say() comes back when it is here)
    const now = clock();
    turns.waiting = turns.waiting.filter((l) => !failed(l));
    // (a line of higher priority than the one being said, and ready: it cuts in)
    const top = turns.waiting[0];
    if (top && turns.busy(now) && top.priority > (turns.current?.priority || 0) && top.ids.every(decoded)) hush();
    const line = turns.next(now, (l) => l.ids.every(decoded));
    if (line) {
      const clips = line.ids.map((id) => ({ id, dur: decoded(id).duration, stress: Math.max(0, (manifest.clips[id].stress || 0) + decoded(id).shift) }));
      const sched = plan(clips, { now, when: line.when, lead: line.lead, step: line.step || step, join: line.join ?? step / 2 });
      if (sched) {
        const gain = a.createGain(), sources = [];
        gain.gain.value = self.muted ? 0 : self.volume * (line.volume ?? 1);
        gain.connect(output ? output(line.at || null) : a.destination);
        for (const s of sched) {
          const src = a.createBufferSource();
          src.buffer = decoded(s.id);
          src.connect(gain);
          src.start(a.currentTime + (s.start - now) / 1000, s.skip / 1000);
          sources.push(src);
        }
        speaking = { gain, sources, line };
        turns.began(line, sched.at(-1).end);
        line.said?.(sched);
      }
    }
    const wait = turns.busy(clock()) ? turns.until - clock() + 5 : turns.waiting.length ? 60 : 0;
    if (wait > 0) timer = setTimeout(pump, Math.min(wait, 1000));
  }

  // 📣 Say a line. `what`: a clip's id, a list of ids, or the game's own text (phraseFor puts it together).
  //   when      'beat' (default: each clip's own `when` from the manifest) | 'now' | 'half' | 'second' | a clock time in ms
  //   lead      ms to leave before the first clip once the voice is free (default 30)
  //   key       a name for it: a newer line of the same key replaces it while it waits, and drop(key) takes it back
  //   priority  higher cuts in on lower (default: the highest of its clips' own, from the manifest)
  //   ttl       ms it may wait for its turn before it is stale (default 4000)
  //   at        { x, y, z }: handed to `output`, for a voice that stands somewhere
  // → true if it was taken up, false if there is no such line (or no sound yet). Never throws.
  let warmed = !warm;
  self.say = (what, opts = {}) => {
    const a = audio?.();
    if (!a || a.state !== 'running') return false; // (nothing is saved up for when sound comes back: it would be stale)
    if (!warmed) { warmed = true; self.warm(warm); }
    if (!manifest) { load().then(() => self.say(what, opts)); return true; }
    const ids = Array.isArray(what) ? (what.every((id) => manifest.clips[id]) ? what : null) : phrase(what);
    if (!ids?.length) return false;
    const own = ids.map((id) => manifest.clips[id]);
    const line = { ids, when: opts.when ?? own[0].when ?? 'beat', priority: opts.priority ?? Math.max(...own.map((c) => c.priority || 0)), ttl: opts.ttl ?? 4000, key: opts.key ?? null, at: opts.at, volume: opts.volume, step: opts.step, join: opts.join, lead: opts.lead, said: opts.said };
    ids.forEach(clip);
    turns.add(line, clock());
    pump();
    return true;
  };

  // 🎯 The goal over the crosshair, spoken. Call it every frame with the goal (or its text): it says the text
  // once when it changes, takes back a goal that is no longer the goal, and hands back what it was given, so
  // it can be wrapped round the expression that makes the goal.
  //   again   ms after which a goal still standing is said once more (0, the default: never)
  //   rest    ms before the same words may be said again after the goal has been something else (default 15000)
  self.goal = (goal, opts = {}) => {
    const a = audio?.();
    if (!a || a.state !== 'running') { goalText = ''; return goal; } // (no sound yet: when it comes, the goal standing then is said)
    if (!warmed) { warmed = true; self.warm(warm); }
    const text = goal?.silent ? '' : norm(typeof goal === 'string' ? goal : goal?.text), now = clock(); // (a goal marked `silent` is shown and never said: "grab", which was said to everyone who came in without a gun)
    if (text !== goalText) {
      goalText = text; goalAt = now;
      if (turns.drop('goal')) hush();
      // (a goal that comes straight back, as "blast the red heads" does after each streak's shout, is not said again so soon)
      if (text && now - (rested.get(text) ?? -Infinity) > (opts.rest ?? 15000)) { rested.set(text, now); self.say(text, { key: 'goal', ...opts }); }
    } else if (text && opts.again && now - goalAt > opts.again) { goalAt = now; self.say(text, { key: 'goal', ...opts }); }
    return goal;
  };

  // 📞 What is being said this moment, in its words (the caller's picture and its subtitles: view.mjs), or null.
  self.saying = () => (manifest && turns.current && turns.busy(clock()) ? turns.current.ids.map((id) => manifest.clips[id]?.text || '').join(' ').trim() || null : null);

  // 🧹 Take a line back: what waits under `key` is forgotten, and if it is being said it is faded out. No key: everything.
  self.drop = (key) => { if (turns.drop(key)) hush(); };
  // 🔥 Fetch and decode ahead (a countdown has no time to fetch its numbers): ids, or none for every clip.
  self.warm = (ids) => load().then((m) => Promise.all((ids || Object.keys(m.clips)).map((id) => clip(id))));
  self.has = (what) => !!manifest && !!(Array.isArray(what) ? what.every((id) => manifest.clips[id]) : phrase(what));
  self.load = load;
  Object.defineProperty(self, 'speaking', { get: () => turns.busy(clock()) });
  Object.defineProperty(self, 'manifest', { get: () => manifest });
  return self;
}
