// merry-tune, 26.12.28
// The tune a merry keeps going under its pieces (`merry:tune`, or
// `merry:tune-sea` for one by name). It counts 120 BPM from Unix epoch zero
// on the network clock, so a piece that counts beats from the same clock
// lands on it, and one piece leaving for the next does not break it. A win
// or a loss is sung over it.

export const beatMs = 500;
const stepMs = beatMs / 2; // A tune moves in eighth notes.
const ahead = 320; // ms of notes kept waiting in the speaker.
const keep = true; // A piece change kills every voice but these.

// Each tune is eight bars of eight steps: a bass note and a lead line to a
// bar. `lead` and `bass` are the voices; `win` and `lose` are how a result
// is sung in its key.
export const tunes = {
  // C, A minor, F, G: a plucked lead over a bass on the beat.
  meadow: {
    lead: { type: "harp", duration: 0.32, volume: 0.2 },
    bass: { type: "triangle", volume: 0.3 },
    win: ["c6", "e6", "g6", "c7"], lose: [["g4", "e4"], ["e4", "c4"]],
    bars: [
      ["c3", "e5", 0, "g5", "e5", "c6", 0, "g5", 0],
      ["a2", "a5", 0, "c6", "a5", "e5", 0, "a5", 0],
      ["f2", "f5", 0, "a5", "f5", "c6", 0, "a5", "g5"],
      ["g2", "g5", 0, "b5", "g5", "d6", 0, "b5", 0],
      ["c3", "c6", 0, "g5", "e5", "g5", 0, "c6", 0],
      ["a2", "c6", 0, "a5", "e5", "a5", 0, "c6", 0],
      ["f2", "a5", 0, "f5", "a5", "c6", 0, "d6", "c6"],
      ["g2", "b5", 0, "d6", "b5", "g5", "a5", "b5", "d6"],
    ],
  },
  // F, D minor, B flat, C: round sine drops that rise like bubbles.
  sea: {
    lead: { type: "sine", duration: 0.26, attack: 0.01, decay: 0.6, vibrato: 0.15, volume: 0.15 },
    bass: { type: "sine", volume: 0.27 },
    win: ["f5", "a5", "c6", "f6"], lose: [["c5", "a4"], ["a4", "f4"]],
    bars: [
      ["f2", "a5", 0, "c6", 0, "f6", 0, "c6", "a5"],
      ["d3", "a5", 0, "d6", 0, "f6", 0, "d6", "a5"],
      ["a#2", "a#5", 0, "d6", 0, "f6", 0, "d6", "a#5"],
      ["c3", "g5", 0, "c6", 0, "e6", 0, "g6", "e6"],
      ["f2", "f6", 0, "c6", "a5", "c6", 0, "f6", 0],
      ["d3", "f6", 0, "d6", "a5", "d6", 0, "f6", 0],
      ["a#2", "d6", 0, "a#5", "d6", "f6", 0, "g6", "f6"],
      ["c3", "e6", 0, "g6", "e6", "c6", "d6", "e6", "g6"],
    ],
  },
  // A minor, F, C, G: a square blip on every step, a little computer.
  space: {
    lead: { type: "square", duration: 0.09, attack: 0.002, decay: 0.5, volume: 0.085 },
    bass: { type: "triangle", volume: 0.37 },
    win: ["a5", "c6", "e6", "a6"], lose: [["e5", "c5"], ["c5", "a4"]],
    bars: [
      ["a2", "a5", "e5", "c6", "e5", "a5", "e5", "c6", "e6"],
      ["f2", "a5", "f5", "c6", "f5", "a5", "f5", "c6", "f6"],
      ["c3", "g5", "e5", "c6", "e5", "g5", "e5", "c6", "e6"],
      ["g2", "g5", "d5", "b5", "d5", "g5", "d5", "b5", "d6"],
      ["a2", "e6", "c6", "a5", "c6", "e6", "c6", "a5", "e5"],
      ["f2", "f6", "c6", "a5", "c6", "f6", "c6", "a5", "f5"],
      ["c3", "e6", "c6", "g5", "c6", "e6", "c6", "g5", "e5"],
      ["g2", "d6", "b5", "g5", "b5", "d6", "b5", "g5", "b5"],
    ],
  },
  // D minor, B flat, G minor, A: a tiptoe on low plucked strings.
  spooky: {
    lead: { type: "harp", duration: 0.2, volume: 0.24 },
    bass: { type: "triangle", volume: 0.3 },
    win: ["d6", "f6", "a6", "d7"], lose: [["a4", "f4"], ["f4", "d4"]],
    bars: [
      ["d3", "d5", 0, "f5", 0, "a5", 0, "f5", 0],
      ["a#2", "d5", 0, "f5", 0, "a#5", 0, "f5", 0],
      ["g2", "d5", 0, "g5", 0, "a#5", 0, "g5", 0],
      ["a2", "c#5", 0, "e5", 0, "a5", 0, "g5", "e5"],
      ["d3", "a5", 0, "f5", "d5", "f5", 0, "a5", 0],
      ["a#2", "a#5", 0, "f5", "d5", "f5", 0, "a#5", 0],
      ["g2", "a#5", 0, "g5", "d5", "g5", 0, "a#5", "a5"],
      ["a2", "a5", "g5", "e5", "c#5", "e5", "g5", "a5", "c#6"],
    ],
  },
  // E minor, C, G, D: a glass bell that falls through each chord, over a deep sine.
  taprax: {
    lead: { type: "triangle", duration: 0.22, attack: 0.004, decay: 0.7, volume: 0.13 },
    bass: { type: "sine", volume: 0.34 },
    win: ["e5", "g5", "b5", "e6"], lose: [["b4", "g4"], ["g4", "e4"]],
    bars: [
      ["e2", "b5", 0, "g5", "e5", 0, "g5", "b5", 0],
      ["c3", "c6", 0, "g5", "e5", 0, "g5", "c6", 0],
      ["g2", "d6", 0, "b5", "g5", 0, "b5", "d6", 0],
      ["d3", "d6", 0, "a5", "f#5", 0, "a5", "d6", "e6"],
      ["e2", "e6", 0, "b5", "g5", "b5", 0, "e6", 0],
      ["c3", "e6", 0, "c6", "g5", "c6", 0, "e6", 0],
      ["g2", "d6", 0, "b5", "d6", "g6", 0, "d6", "b5"],
      ["d3", "a5", "d6", "f#6", "d6", "a5", "f#5", "a5", "d6"],
    ],
  },
  // B flat, G minor, E flat, F: a fairground organ piping over an oom-pah bass.
  railrax: {
    lead: { type: "square", duration: 0.16, attack: 0.004, decay: 0.6, volume: 0.07 },
    bass: { type: "triangle", volume: 0.34 },
    win: ["a#4", "d5", "f5", "a#5"], lose: [["f4", "d4"], ["d4", "a#3"]],
    bars: [
      ["a#2", "d5", 0, "f5", "d5", "a#5", 0, "f5", "d5"],
      ["g2", "d5", 0, "g5", "d5", "a#5", 0, "g5", "d5"],
      ["d#3", "d#5", 0, "g5", "d#5", "a#5", 0, "g5", "a#5"],
      ["f2", "c6", 0, "a5", "f5", "a5", 0, "c6", "d#6"],
      ["a#2", "d6", 0, "a#5", "f5", "a#5", 0, "d6", 0],
      ["g2", "d6", 0, "a#5", "g5", "a#5", 0, "d6", 0],
      ["d#3", "a#5", 0, "g5", "a#5", "d#6", 0, "f6", "d#6"],
      ["f2", "c6", "a5", "f5", "a5", "c6", "d#6", "f6", "a6"],
    ],
  },
  // G, E minor, C, D: a toy piano skipping up and down, over a plucked bass.
  spell: {
    lead: { type: "harp", duration: 0.24, volume: 0.21 },
    bass: { type: "triangle", volume: 0.3 },
    win: ["g5", "b5", "d6", "g6"], lose: [["d5", "b4"], ["b4", "g4"]],
    bars: [
      ["g2", "g5", "b5", "d6", 0, "b5", 0, "g5", 0],
      ["e3", "g5", "b5", "e6", 0, "b5", 0, "g5", 0],
      ["c3", "e5", "g5", "c6", 0, "g5", 0, "e5", "g5"],
      ["d3", "f#5", "a5", "d6", 0, "a5", "f#5", "a5", 0],
      ["g2", "d6", 0, "b5", "g5", "b5", 0, "d6", 0],
      ["e3", "e6", 0, "b5", "g5", "b5", 0, "e6", 0],
      ["c3", "c6", "e6", "g6", 0, "e6", 0, "c6", "e6"],
      ["d3", "d6", "c6", "a5", "f#5", "a5", "c6", "d6", "f#6"],
    ],
  },
  // D, B minor, G, A: a soft walking tune for the tale (lib/onebut-tale.mjs),
  // which sings its verse over it.
  tale: {
    lead: { type: "triangle", duration: 0.3, attack: 0.01, decay: 0.6, volume: 0.13 },
    bass: { type: "sine", volume: 0.28 },
    win: ["d5", "f#5", "a5", "d6"], lose: [["a4", "f#4"], ["f#4", "d4"]],
    bars: [
      ["d3", "d5", 0, "f#5", 0, "a5", 0, "f#5", 0],
      ["b2", "d5", 0, "f#5", 0, "b5", 0, "f#5", 0],
      ["g2", "d5", 0, "g5", 0, "b5", 0, "g5", "e5"],
      ["a2", "e5", 0, "a5", 0, "c#6", 0, "a5", 0],
      ["d3", "a5", 0, "f#5", "d5", "f#5", 0, "a5", 0],
      ["b2", "b5", 0, "f#5", "d5", "f#5", 0, "b5", 0],
      ["g2", "g5", 0, "b5", "g5", "d6", 0, "b5", "g5"],
      ["a2", "a5", 0, "c#6", "a5", "e5", "f#5", "a5", "c#6"],
    ],
  },
};

const named = (name) => tunes[name] || tunes.meadow;

// 🗣️ While the announcer speaks the tune steps back, so the words stay clear.
// Kept on the worker itself, so every loaded copy of this module agrees.
const kept = (globalThis.acTune ||= { hushed: 0 }); // hushed: the wall clock ms the tune is soft until.
export const hush = (seconds) => (kept.hushed = Date.now() + seconds * 1000);

// 🎼 The band. Each tune has a full arrangement rendered ahead of time
// (pop/onebut/bin/tunes.mjs): sixteen bars, 32 s, then 1.5 s of ringing
// tail. A new copy starts on every 32 s of the clock, over the tail of the
// last, so it never drifts off the beat. Until the file is in, and wherever
// it cannot load, the tune below is played live in its place. A tune marked
// `live` has no band yet.
const loopMs = 32000, level = 0.7, soft = 0.4;
const band = (name) => tunes[name] && !tunes[name].live && `aesthetic.computer/lib/onebut/tune-${name}.mp3`;

function strike(sound, tune, step, at) {
  const [bass, ...lead] = tune.bars[Math.floor(step / 8) % tune.bars.length], i = step % 8;
  const k = at < kept.hushed ? 0.25 : 1, low = tune.bass.volume * k;
  if (lead[i]) sound.synth({ ...tune.lead, tone: lead[i], volume: tune.lead.volume * k, at, keep });
  if (i % 4 === 0) sound.synth({ ...tune.bass, tone: bass, duration: 0.24, attack: 0.005, decay: 0.7, volume: low, at, keep });
  if (i === 3) sound.synth({ ...tune.bass, tone: bass.replace(/\d/, (n) => +n + 1), duration: 0.1, attack: 0.005, decay: 0.6, volume: low / 2, at, keep }); // The octave, off the beat.
  if (i % 2) sound.synth({ type: "noise-white", tone: 7000, duration: 0.03, attack: 0.001, decay: 0.3, volume: 0.05 * k, at, keep });
}

// Start a tune by name. `utc` reads the network clock in ms; `net` loads
// the band. Returns its `stop`.
export function playTune(sound, utc, name, net) {
  const tune = named(name), file = net?.preload && band(name);
  let next = Math.ceil((utc() + 60) / stepMs);
  let voices = [], from = Infinity, asked = null, quiet = false, stopped = false;

  // Start a copy of the band at clock ms `want`, or on the first beat that
  // can still be made. A piece change drops every loaded sample, so each
  // copy loads the file again (from the browser's cache) just before it
  // plays. A file that loaded before the speaker woke is not decoded yet,
  // and would start late: that load is asked for again.
  const start = (want) => {
    asked = want;
    net.preload(file).then((id) => {
      if (stopped) return;
      const seconds = sound.duration(id);
      if (!seconds) throw new Error("not decoded");
      const now = utc(), wall = Date.now() - now;
      const at = Math.max(want, Math.ceil((now + 250) / beatMs) * beatMs), into = at % loopMs;
      const voice = sound.play(id, { at: at + wall, from: into / 1000 / seconds, volume: level * (quiet ? soft : 1), keep });
      voices.push({ voice, end: at - into + seconds * 1000 });
      from = Math.min(from, at);
      console.log(`🎼 ${name} band from ${(into / 1000).toFixed(2)} s of ${seconds.toFixed(3)}`);
    }).catch(() => setTimeout(() => (asked = null), 600)); // So is a load cut off by a piece change.
  };

  const tick = () => {
    const now = utc(), wall = Date.now() - now; // `at` is in the local wall clock.
    next = Math.max(next, Math.ceil(now / stepMs)); // After a stall, skip what was missed.
    for (; next * stepMs <= now + ahead; next++) {
      if (next * stepMs >= from) continue; // The band has it from here.
      try { strike(sound, tune, next, next * stepMs + wall); } catch { /* audio not ready */ }
    }
    if (!file) return;
    voices = voices.filter((v) => v.end > now);
    const turn = Math.ceil(now / loopMs) * loopMs; // The next time the band comes round.
    if (!voices.length && asked === null) start(now);
    else if (turn - now < 5000 && from < turn && (asked === null || asked < turn)) start(turn);
    const low = Date.now() < kept.hushed;
    if (low !== quiet) voices.forEach((v) => v.voice?.update?.({ volume: level * (low ? soft : 1), duration: 0.12 }));
    quiet = low;
  };
  tick();
  const timer = setInterval(tick, 90);
  return () => {
    stopped = true;
    clearInterval(timer);
    voices.forEach((v) => v.voice?.kill?.(0.3));
  };
}

// 🏁 Sung at once over the tune: a run up for a win, a soft fall for a loss.
export function cheer(sound, won, name) {
  const at = Date.now() + 20, { win, lose } = named(name);
  if (won) win.forEach((tone, i) =>
    sound?.synth?.({ type: "harp", tone, duration: 0.3, volume: 0.32, at: at + i * 62, keep }));
  else lose.forEach(([tone, slide], i) =>
    sound?.synth?.({ type: "triangle", tone, slide, duration: 0.26, attack: 0.02, decay: 0.5, vibrato: 0.3, volume: 0.36, at: at + i * 250, keep }));
}
