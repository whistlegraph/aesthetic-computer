// merry-tune, 26.12.28
// The tune a merry keeps going under its pieces (`merry:tune`). It counts
// 120 BPM from Unix epoch zero on the network clock, so a piece that counts
// beats from the same clock lands on it, and one piece leaving for the next
// does not break it. A win or a loss is sung over it.

export const beatMs = 500;
const stepMs = beatMs / 2; // The tune moves in eighth notes.
const ahead = 320; // ms of notes kept waiting in the speaker.
const keep = true; // A piece change kills every voice but these.

// Eight bars over C, A minor, F and G: a plucked lead, a bass on the beat.
const bars = [
  { bass: "c3", lead: ["e5", 0, "g5", "e5", "c6", 0, "g5", 0] },
  { bass: "a2", lead: ["a5", 0, "c6", "a5", "e5", 0, "a5", 0] },
  { bass: "f2", lead: ["f5", 0, "a5", "f5", "c6", 0, "a5", "g5"] },
  { bass: "g2", lead: ["g5", 0, "b5", "g5", "d6", 0, "b5", 0] },
  { bass: "c3", lead: ["c6", 0, "g5", "e5", "g5", 0, "c6", 0] },
  { bass: "a2", lead: ["c6", 0, "a5", "e5", "a5", 0, "c6", 0] },
  { bass: "f2", lead: ["a5", 0, "f5", "a5", "c6", 0, "d6", "c6"] },
  { bass: "g2", lead: ["b5", 0, "d6", "b5", "g5", "a5", "b5", "d6"] },
];

function strike(sound, step, at) {
  const bar = bars[Math.floor(step / 8) % bars.length], i = step % 8;
  if (bar.lead[i]) sound.synth({ type: "harp", tone: bar.lead[i], duration: 0.32, volume: 0.2, at, keep });
  if (i % 4 === 0) sound.synth({ type: "triangle", tone: bar.bass, duration: 0.24, attack: 0.005, decay: 0.7, volume: 0.3, at, keep });
  if (i === 3) sound.synth({ type: "triangle", tone: bar.bass.replace(/\d/, (n) => +n + 1), duration: 0.1, attack: 0.005, decay: 0.6, volume: 0.16, at, keep }); // The octave, off the beat.
  if (i % 2) sound.synth({ type: "noise-white", tone: 7000, duration: 0.03, attack: 0.001, decay: 0.3, volume: 0.05, at, keep });
}

// Start the tune. `utc` reads the network clock in ms. Returns its `stop`.
export function playTune(sound, utc) {
  let next = Math.ceil((utc() + 60) / stepMs), timer;
  const tick = () => {
    const now = utc(), wall = Date.now() - now; // `at` is in the local wall clock.
    next = Math.max(next, Math.ceil(now / stepMs)); // After a stall, skip what was missed.
    for (; next * stepMs <= now + ahead; next++) {
      try { strike(sound, next, next * stepMs + wall); } catch { /* audio not ready */ }
    }
  };
  tick();
  timer = setInterval(tick, 90);
  return () => clearInterval(timer);
}

// 🏁 Sung at once over the tune: a run up for a win, a soft fall for a loss.
export function cheer(sound, won) {
  const at = Date.now() + 20;
  if (won) ["c6", "e6", "g6", "c7"].forEach((tone, i) =>
    sound?.synth?.({ type: "harp", tone, duration: 0.3, volume: 0.42, at: at + i * 62, keep }));
  else [["g4", "e4"], ["e4", "c4"]].forEach(([tone, slide], i) =>
    sound?.synth?.({ type: "triangle", tone, slide, duration: 0.26, attack: 0.02, decay: 0.5, vibrato: 0.3, volume: 0.36, at: at + i * 250, keep }));
}
