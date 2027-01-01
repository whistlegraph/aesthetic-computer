// rax's sounds, rendered to samples for a Roblox title, which cannot make a
// sound from nothing. Each is built as rax/sfx.mjs builds it in the browser:
// `noise` is white noise through a low-pass that sweeps down, `voice` is one
// oscillator that slides. The numbers are sfx.mjs's own.
//
//   shot      the SMG's round (sfx.mjs shot, with `arp`): the crack, and under
//             it a report. rax makes its report with a physical model
//             (smash-sfx.mjs); the report here is a plain stand-in for it.
//   ricochet  a round off a surface: a hat tick and a high sine ping
//   pickup    two rising notes
//   stone*    a stone of the bowl struck by a foot (sfx.mjs stone), at three heights
const RATE = 44100, MASTER = 1.8;
const SCALE = [0, 2, 4, 7, 9];
const note = (step, root = 392) => root * 2 ** ((SCALE[((step % 5) + 5) % 5] + 12 * Math.floor(step / 5)) / 12);

// A seeded white noise, so a render is the same every time.
function white(seed) {
  let s = seed >>> 0;
  return () => ((s = (Math.imul(s, 1664525) + 1013904223) >>> 0) / 2 ** 31) - 1;
}

function noise(out, duration, { volume = 0.03, at = 0, from = 1800, to = 300, seed = 1 } = {}) {
  const n = Math.round(duration * RATE), start = Math.round(at * RATE), next = white(seed), Q = 10 ** (1 / 20);
  const rise = Math.min(0.002, duration / 4), peak = Math.max(0.0001, volume * MASTER);
  let x1 = 0, x2 = 0, y1 = 0, y2 = 0;
  for (let i = 0; i < n; i++) {
    const t = i / RATE, f = from * (to / from) ** (t / duration);
    const w = 2 * Math.PI * Math.min(f, RATE * 0.45) / RATE, alpha = Math.sin(w) / (2 * Q), cos = Math.cos(w);
    const a0 = 1 + alpha, b1 = (1 - cos) / a0, b0 = b1 / 2, a1 = -2 * cos / a0, a2 = (1 - alpha) / a0;
    const x = next(), y = b0 * x + b1 * x1 + b0 * x2 - a1 * y1 - a2 * y2;
    x2 = x1; x1 = x; y2 = y1; y1 = y;
    const gain = t < rise ? peak * t / rise : peak * (0.0001 / peak) ** ((t - rise) / (duration - rise));
    out[start + i] += y * gain;
  }
}

const WAVES = {
  sine: p => Math.sin(2 * Math.PI * p),
  triangle: p => 1 - 4 * Math.abs(((p + 0.25) % 1) - 0.5),
  square: p => (p % 1 < 0.5 ? 1 : -1),
};
function voice(out, frequency, duration, { volume = 0.04, type = 'triangle', at = 0, slide = 0, attack = 0.008 } = {}) {
  const n = Math.round(duration * RATE), start = Math.round(at * RATE), peak = volume * MASTER;
  let phase = 0;
  for (let i = 0; i < n; i++) {
    const t = i / RATE, f = slide ? frequency * slide ** (t / duration) : frequency;
    phase += f / RATE;
    const gain = t < attack ? 0.0001 * (peak / 0.0001) ** (t / attack) : peak * (0.0001 / peak) ** ((t - attack) / (duration - attack));
    out[start + i] += WAVES[type](phase) * gain;
  }
}

const blank = seconds => new Float32Array(Math.round(seconds * RATE));

export function sounds() {
  const shot = blank(0.2);
  noise(shot, 0.07, { volume: 0.065, from: 2700, to: 480, seed: 7 });
  noise(shot, 0.12, { volume: 0.09, from: 1400, to: 160, seed: 11 }); // (the report: a stand-in)
  voice(shot, 120, 0.09, { volume: 0.06, type: 'sine', slide: 0.45 });
  const ricochet = blank(0.08);
  noise(ricochet, 0.03, { volume: 0.018, from: 9000, to: 5000, seed: 3 });
  voice(ricochet, 1750, 0.05, { volume: 0.012, type: 'sine' });
  const pickup = blank(0.18);
  voice(pickup, note(4), 0.07, { volume: 0.03 });
  voice(pickup, note(7), 0.1, { volume: 0.03, at: 0.05 });
  // A soft mallet on stone (sfx.mjs stone): the note, its octave and the fifth over that, each dying sooner.
  // A title bends one sample to the notes near it, so there are three, low, middle and high (stone-song.mjs steps 4, 12, 20).
  const stones = {};
  for (const [name, step] of [['stoneLow', 4], ['stoneMid', 12], ['stoneHigh', 20]]) {
    const hz = 440 * 2 ** ((31 + 12 * Math.floor(step / 5) + SCALE[step % 5] - 69) / 12), high = step / 23;
    const low = Math.max(0, Math.min(1, (180 - hz) / 125)), level = 0.031 * (1 - 0.45 * high);
    const out = blank(2.05);
    voice(out, hz, 1.95 - 0.65 * high, { volume: level * (1 - 0.29 * low), type: 'sine', attack: 0.012 });
    voice(out, hz * 2, 0.95 - 0.34 * high, { volume: level * (0.28 + 0.55 * low), type: 'sine', attack: 0.007 });
    voice(out, hz * 3, 0.48 - 0.21 * high, { volume: level * (0.115 + 0.31 * low), type: 'sine', attack: 0.004 });
    stones[name] = out;
  }
  return { shot, ricochet, pickup, ...stones };
}

// → a 16-bit mono WAV, its loudest sample at 0.89 of full. (A title sets each sound's own volume.)
export function wav(samples) {
  let most = 0;
  for (const s of samples) most = Math.max(most, Math.abs(s));
  const data = Buffer.alloc(44 + samples.length * 2);
  data.write('RIFF', 0); data.writeUInt32LE(36 + samples.length * 2, 4); data.write('WAVEfmt ', 8);
  data.writeUInt32LE(16, 16); data.writeUInt16LE(1, 20); data.writeUInt16LE(1, 22);
  data.writeUInt32LE(RATE, 24); data.writeUInt32LE(RATE * 2, 28); data.writeUInt16LE(2, 32); data.writeUInt16LE(16, 34);
  data.write('data', 36); data.writeUInt32LE(samples.length * 2, 40);
  samples.forEach((s, i) => data.writeInt16LE(Math.round(s / (most || 1) * 0.89 * 32767), 44 + i * 2));
  return data;
}
