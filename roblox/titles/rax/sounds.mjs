import { readFileSync } from 'node:fs';
import { WaterSynth } from '../../../rax/water-sfx.mjs';
import { execFileSync } from 'node:child_process';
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
//   wheel, bearing, deck, park, scuff, clack, pop   a skateboard (skate-sfx.mjs)
//   matLoad*, matRebound*   the trampoline's cloth going down and springing back (sfx.mjs)
//   stone*    a stone of the bowl struck by a foot (sfx.mjs stone), at three heights
const RATE = 44100, MASTER = 1.8;
const SCALE = [0, 2, 4, 7, 9];
const note = (step, root = 392) => root * 2 ** ((SCALE[((step % 5) + 5) % 5] + 12 * Math.floor(step / 5)) / 12);

// A seeded white noise, so a render is the same every time.
function white(seed) {
  let s = seed >>> 0;
  return () => ((s = (Math.imul(s, 1664525) + 1013904223) >>> 0) / 2 ** 31) - 1;
}

function noise(out, duration, { volume = 0.03, at = 0, from = 1800, to = 300, seed = 1, q = 10 ** (1 / 20), attack = 0.002 } = {}) {
  const n = Math.round(duration * RATE), start = Math.round(at * RATE), next = white(seed), Q = q;
  const rise = Math.min(attack, duration / 4), peak = Math.max(0.0001, volume * MASTER);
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

// rax's own recording for the skateboard (rax/sounds/park-wheels.wav: the park's two-second wheel loop), read to samples at this rate.
function parkLoop() {
  let file;
  try { file = readFileSync(new URL('../../../rax/sounds/park-wheels.wav', import.meta.url)); } catch { return null; }
  let at = 12, rate = 48000, channels = 1, data = null;
  while (at + 8 <= file.length) {
    const id = file.toString('latin1', at, at + 4), size = file.readUInt32LE(at + 4);
    if (id === 'fmt ') { channels = file.readUInt16LE(at + 10); rate = file.readUInt32LE(at + 12); }
    if (id === 'data') data = file.subarray(at + 8, at + 8 + size);
    at += 8 + size + (size % 2);
  }
  if (!data) return null;
  const frames = Math.floor(data.length / 2 / channels), out = new Float32Array(Math.round(frames * RATE / rate));
  for (let i = 0; i < out.length; i++) {
    const f = Math.min(frames - 1, Math.floor(i * rate / RATE));
    out[i] = data.readInt16LE(f * 2 * channels) / 32768;
  }
  return out;
}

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
  // The skateboard (skate-sfx.mjs). rax runs one pink grain through a band for each wheel, a thin
  // bearing tone for each, the same grain low through a wooden band for the deck, and under them the
  // park's own two-second wheel loop. A title cannot filter, so each is rendered at one pitch and
  // looped, and the title plays it faster or slower: `wheel` is the grain through a band at 300 Hz
  // (Q 1.3), `bearing` a triangle at 220 Hz, `deck` the grain at half speed through 115 Hz (Q 4).
  const pink = seed => {
    const out = blank(2.12), next = white(seed);
    let b0 = 0, b1 = 0, b2 = 0;
    for (let i = 0; i < out.length; i++) {
      const w = next();
      b0 = 0.99765 * b0 + w * 0.099; b1 = 0.963 * b1 + w * 0.2965; b2 = 0.57 * b2 + w * 1.0527;
      out[i] = (b0 + b1 + b2 + w * 0.1848) * 0.18;
    }
    return out;
  };
  const band = (input, hz, Q) => {
    const w = 2 * Math.PI * hz / RATE, alpha = Math.sin(w) / (2 * Q), a0 = 1 + alpha, out = new Float32Array(input.length);
    let x1 = 0, x2 = 0, y1 = 0, y2 = 0;
    for (let i = 0; i < input.length; i++) {
      const x = input[i], y = (alpha * x - alpha * x2 + 2 * Math.cos(w) * y1 - (1 - alpha) * y2) / a0;
      x2 = x1; x1 = x; y2 = y1; y1 = y; out[i] = y;
    }
    return out;
  };
  const looped = input => { // (its last 0.12 s crossed into its first, so the loop has no seam)
    const cross = Math.round(0.12 * RATE), out = input.slice(0, input.length - cross);
    for (let i = 0; i < cross; i++) out[i] = input[i] * (i / cross) + input[input.length - cross + i] * (1 - i / cross);
    return out;
  };
  const wheel = looped(band(pink(23), 300, 1.3));
  const slow = pink(29), half = new Float32Array(slow.length);
  for (let i = 0; i < half.length; i++) half[i] = slow[Math.floor(i / 2)] + (slow[Math.floor(i / 2) + 1] - slow[Math.floor(i / 2)]) * (i % 2) / 2;
  const deck = looped(band(half, 115, 4));
  const bearing = new Float32Array(RATE); // (220 whole turns: it loops as it is)
  for (let i = 0; i < bearing.length; i++) bearing[i] = WAVES.triangle(220 * i / RATE) * 0.5;
  const park = parkLoop();
  const scuff = blank(0.17); // the shoe on marble, as a foot pushes
  noise(scuff, 0.16, { volume: 0.04, from: 1500, to: 280, seed: 17 });
  const clack = blank(0.12); // the trucks landing, tail then nose
  noise(clack, 0.07, { volume: 0.06, from: 3200, to: 500, seed: 5 });
  noise(clack, 0.07, { volume: 0.06, from: 3200, to: 500, seed: 9, at: 0.014 });
  voice(clack, 95, 0.09, { volume: 0.05, type: 'sine', slide: 0.6 });
  const pop = blank(0.06); // the tail's snap
  noise(pop, 0.045, { volume: 0.07, from: 4200, to: 900, seed: 13 });
  // The trampoline (sfx.mjs matLoad, matRebound). Each changes with how hard the cloth is met, so
  // each is rendered at three strengths, and a title picks the nearest and bends it the rest of the way.
  const mats = {};
  for (const [name, hit] of [['matLoad0', 0], ['matLoad1', 0.45], ['matLoad2', 0.9]]) {
    const out = blank(0.32);
    voice(out, 138 + 68 * hit, 0.25 + 0.04 * hit, { type: 'triangle', volume: 0.04 + 0.042 * hit, slide: 0.49 - 0.24 * hit, attack: 0.008 - 0.005 * hit });
    if (hit > 0) noise(out, 0.055, { from: 680 + 900 * hit, to: 190, volume: 0.024 * hit, seed: 31 });
    mats[name] = out;
  }
  for (const [name, strength] of [['matRebound0', 0.25], ['matRebound1', 0.55], ['matRebound2', 0.9]]) {
    const load = 0.6, speed = strength * 42;
    const duration = Math.min(0.32 + 0.54 * strength, 1.8 * speed / 28);
    const root = 98 + 78 * strength, depth = 0.32 + 0.32 * strength + 0.23 * load;
    const out = blank(duration + 0.02);
    // A stretched spring snaps up from the low note; its pitch swings while the bright partial settles on the octave.
    const spring = (wave, ratio, level, length) => {
      let phase = 0;
      const peak = level * MASTER, n = Math.round(length * RATE);
      for (let i = 0; i < n; i++) {
        const t = i / RATE, u = t / duration;
        const turns = (7 + 3 * strength) * t * (1 - 0.29 * u);
        const hz = root * 2 ** (depth * Math.sin(2 * Math.PI * turns) * Math.exp(-2.6 * u) - 0.78 * Math.exp(-32 * t));
        phase += hz * ratio(t) / RATE;
        const gain = t < 0.007 ? peak * t / 0.007 : t < length * 0.55 ? peak * 0.24 ** ((t - 0.007) / (length * 0.55 - 0.007))
          : peak * 0.24 * (0.0001 / (peak * 0.24)) ** ((t - length * 0.55) / (length * 0.45));
        out[i] += WAVES[wave](phase) * gain;
      }
    };
    spring('triangle', () => 1, 0.048 + 0.047 * strength, duration);
    spring('sine', t => 2 + 0.16 * Math.exp(-8 * t), 0.011 + 0.013 * load, duration * 0.68);
    mats[name] = out;
  }
  // 👹 Flying Heads (sfx.mjs headsCall, headsReel, headsWin; client.mjs bitewarn; sfx.mjs headBump, gibBurst).
  // The six calls are rax's own baked voice (rax/sounds/heads-voice.mp3, a second to a line).
  const heads = {};
  try {
    const raw = execFileSync('ffmpeg', ['-v', 'error', '-i', new URL('../../../rax/sounds/heads-voice.mp3', import.meta.url).pathname, '-f', 'f32le', '-ac', '1', '-ar', String(RATE), '-'], { maxBuffer: 1 << 26 });
    const all = new Float32Array(raw.buffer, raw.byteOffset, Math.floor(raw.length / 4));
    for (let i = 0; i < 6; i++) heads['call' + i] = all.slice(i * RATE, Math.min(all.length, Math.round((i + 0.96) * RATE)));
  } catch {}
  [660, 831, 988].forEach((f, i) => {
    const stop = blank(0.24);
    voice(stop, f, 0.22, { volume: 0.054, type: 'sine' });
    voice(stop, f * 2, 0.11, { volume: 0.018, type: 'sine', at: 0.035 });
    heads['reelStop' + i] = stop;
  });
  heads.reelTick = blank(0.03);
  voice(heads.reelTick, 1350, 0.026, { volume: 0.012, slide: 780 / 1350 });
  heads.headsWin = blank(0.5);
  [659, 831, 988, 1319].forEach((f, i) => voice(heads.headsWin, f, 0.21, { volume: 0.04, type: 'sine', at: i * 0.085 }));
  heads.bitewarn = blank(0.12);
  voice(heads.bitewarn, 420, 0.11, { volume: 0.085, slide: 1.8 });
  heads.headbump = blank(0.06);
  voice(heads.headbump, 420, 0.05, { volume: 0.12, type: 'square', slide: 160 / 420 });
  heads.headpop = blank(0.28);
  voice(heads.headpop, 220, 0.22, { volume: 0.026, type: 'sine', slide: 0.5 });
  voice(heads.headpop, 250, 0.17, { volume: 0.012, type: 'sine', slide: 330 / 250, at: 0.085 });
  // 🌊 Midlife (sfx.mjs flatline, the ring's warning chime).
  const flatline = blank(0.75);
  voice(flatline, 440, 0.34, { volume: 0.016, type: 'sine' });
  voice(flatline, 330, 0.34, { volume: 0.016, type: 'sine', at: 0.15 });
  voice(flatline, 220, 0.47, { volume: 0.016, type: 'sine', at: 0.26, slide: 0.94 });
  const ringWarn = blank(0.62);
  voice(ringWarn, 392, 0.28, { volume: 0.025, type: 'sine', attack: 0.024, slide: 1.26 });
  voice(ringWarn, 554, 0.46, { volume: 0.021, type: 'sine', at: 0.14, slide: 1.19 });
  // 🎨 The spray can (sfx.mjs spray, canRattle): a hiss of noise falling from 5600 to 3900 Hz, and the
  // pea's two clicks.
  const spray = blank(0.16);
  noise(spray, 0.16, { volume: 0.045, from: 5600, to: 3900, q: 0.85, attack: 0.004, seed: 41 });
  const canRattle = blank(0.075);
  noise(canRattle, 0.037, { volume: 0.025, from: 4300, to: 2900, q: 8, attack: 0.001, seed: 43 });
  noise(canRattle, 0.026, { volume: 0.025 * 0.55, from: 3150, to: 2500, q: 6, attack: 0.001, at: 0.043, seed: 47 });
  // 🌊 The wave's sounds (rax/sfx.mjs breaker, drain; water-sfx.mjs drainBell, WaterSynth.bed).
  // The drain's bell: 880 Hz and two partials over it, each dying sooner, struck in 2 ms.
  const drainBell = blank(1.3);
  for (let i = 0; i < drainBell.length; i++) {
    const t = i / RATE, p = 2 * Math.PI * 880 * t;
    drainBell[i] = Math.min(1, t / 0.002) * (0.58 * Math.exp(-5 * t) * Math.sin(p) + 0.23 * Math.exp(-9 * t) * Math.sin(p * 2.71) + 0.12 * Math.exp(-16 * t) * Math.sin(p * 4.17));
  }
  // The foghorn before the breaker: two reeds at 111 and 111.65 Hz, the second 34 ms late, ten partials
  // each, through a low pass that opens from 210 to 950 Hz, settles to 680 and closes to 145.
  // (rax's own times for the pass and the swell were not read: these are a quarter, a half and the end.)
  const foghorn = blank(2.6);
  {
    const parts = [1, .84, .62, .26, .34, .16, .09, .12, .04, .03], raw = new Float32Array(foghorn.length);
    for (const [hz, late] of [[111, 0], [111.65, 0.034]]) for (let i = Math.round(late * RATE); i < raw.length; i++) {
      const t = i / RATE - late;
      let v = 0;
      for (let k = 0; k < parts.length; k++) v += parts[k] * Math.sin(2 * Math.PI * hz * (k + 1) * t);
      raw[i] += v * 0.2;
    }
    const at = t => t < 0.25 ? 210 + (950 - 210) * t / 0.25 : t < 0.5 ? 950 + (680 - 950) * (t - 0.25) / 0.25 : 680 * (145 / 680) ** ((t - 0.5) / 0.5);
    let x1 = 0, x2 = 0, y1 = 0, y2 = 0;
    for (let i = 0; i < raw.length; i++) {
      const u = i / raw.length, w = 2 * Math.PI * at(u) / RATE, alpha = Math.sin(w) / (2 * 0.55), cos = Math.cos(w);
      const a0 = 1 + alpha, b1 = (1 - cos) / a0, b0 = b1 / 2, a1 = -2 * cos / a0, a2 = (1 - alpha) / a0;
      const x = raw[i], y = b0 * x + b1 * x1 + b0 * x2 - a1 * y1 - a2 * y2;
      x2 = x1; x1 = x; y2 = y1; y1 = y;
      foghorn[i] = y * Math.min(1, u / 0.08) * Math.min(1, (1 - u) / 0.2);
    }
  }
  // The water's two beds, two seconds each and looped: noise in seven octave bands from 110 Hz, each
  // at the level rax measured for it (thousandths, RMS).
  const bed = (levels, seed) => {
    const out = blank(2.12);
    levels.forEach((level, k) => {
      const next = white(seed + k * 7), raw = new Float32Array(out.length);
      for (let i = 0; i < raw.length; i++) raw[i] = next();
      const b = band(raw, 110 * 2 ** k, 1.41);
      let sum = 0;
      for (const v of b) sum += v * v;
      const gain = level / 1000 / Math.sqrt(sum / b.length);
      for (let i = 0; i < out.length; i++) out[i] += b[i] * gain;
    });
    return looped(out);
  };
  const waveBed = bed([29, 40, 38, 26, 15, 7, 3], 61), drainBed = bed([38, 20, 28, 16, 8, 6, 11], 67);
  // The shooter's ding (sfx.mjs hitDing): a sine and a thin triangle an octave over it; a kill is two, falling.
  const killDing = blank(0.3);
  for (const [hz, at] of [[330, 0], [247, 0.075]]) {
    voice(killDing, hz, 0.18, { volume: 0.06, type: 'sine', at });
    voice(killDing, hz * 2, 0.081, { volume: 0.014, type: 'triangle', at });
  }
  // 💦 A body in the water (rax/water-sfx.mjs WaterSynth, run here as it is: its measured octave
  // envelopes, bubbles and gulps, at 24 kHz): coming in from a fall, a swimmer's stroke, and a leap out.
  // One render of each, on a seeded draw; the title plays it quicker or slower as rax does.
  const water = {};
  {
    let seed = 90210;
    const synth = new WaterSynth(() => ((seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0) / 2 ** 32));
    for (const [name, kind, power] of [['splashEntry', 'entry', 0.7], ['splashStroke', 'stroke', 0.3], ['splashJump', 'jump', 0.45]]) {
      const raw = synth.render({ kind, power, depth: 1 }), out = blank(raw.length / 24000);
      for (let i = 0; i < out.length; i++) {
        const at = i * 24000 / RATE, k = Math.floor(at);
        out[i] = (raw[k] || 0) + ((raw[k + 1] || 0) - (raw[k] || 0)) * (at - k);
      }
      water[name] = out;
    }
  }
  return { ...water, drainBell, foghorn, waveBed, drainBed, killDing, spray, canRattle, shot, ricochet, pickup, ...stones, wheel, bearing, deck, ...(park ? { park } : {}), scuff, clack, pop, ...mats, ...heads, flatline, ringWarn };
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
