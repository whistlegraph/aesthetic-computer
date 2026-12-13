// 🚁 Each drone is heard where it is, and says what it is doing (2026-12-06, @jeffrey:
// "the drone should have sound we hear / when its near our ear / we need spatial humming
// from it … a speaking synthesis cute voice / so it can say what its doing").
// Its rotors: two saws a hair apart and a square an octave under, behind a low-pass that
// opens as it works, and the wash of its air; all through one panner at the drone. Pitch
// and loudness rise with its speed and its climb, and bend as it passes. Clear within a
// few metres of the ear, nothing by 30. Only the nearest six are voiced.
// Its voice: a small formant synth (a buzz through three resonances, noise for the
// consonants, a chirp between words), drawn once a line into a buffer and played through
// the same panner. No network and no recordings: `LINES` below is all it can say.
import { heard, sightBus, sightDrop, sightOpen } from './sound-sight.mjs';

// What it says: [the words, how they sound]. Sounds are ARPAbet, a `|` between words.
export const LINES = {
  letGo: ['let go', 'l l eh | g ow'], // (the l held, so it is not lost behind the chirp; the t not let out, as it is said: the gap before `g` is its stop)
  holdOn: ['hold on', 'hh ow l d | aa n'],
  goodbye: ['goodbye', 'g uh d | b ay'],
  hello: ['hello', 'hh ah l ow'],
  approach: ['coming over', 'k ah m ih ng | ow v er'],
  giving: ['take this', 't ey k | dh ih s'],
  resupply: ['more ammo', 'm ao r | ae m ow'],
  positioning: ['get ready', 'g eh t | r eh d iy'],
  rebuild: ['rebuilding', 'r iy b ih l d ih ng'],
  attack: ['shoot me', 'sh uw t | m iy'],
  won: ['you won', 'y uw | w ah n'],
  lost: ['try again', 't r ay | ah g eh n'],
  follow: ['following', 'f aa l ow ih ng'],
  fly: ['flying', 'f l ay ih ng'],
  home: ['going home', 'g ow ih ng | hh ow m'],
  hurt: ['ouch', 'aw ch'],
};

const EARSHOT = 30, VOICED = 6, SPEAKS_WITHIN = 22;
const EVERY = 3000; // one line a drone, at most, in this many ms
const WISH = 4000; // a line not said by then is not said at all
const LINGER = 3500; // a drone that left keeps its place this long, to say its last line

const finite = v => Number.isFinite(v) && Number.isFinite(Math.fround(v));
const hold = (v, lo, hi, or = lo) => finite(v) ? Math.max(lo, Math.min(hi, v)) : or;
// (A drone's own number from its name, 0 to 1: its pitch and its voice are its own.)
export const seedOf = key => { let h = 2166136261; for (const c of String(key)) h = Math.imul(h ^ c.charCodeAt(0), 16777619); return ((h >>> 0) % 1000) / 999; };

// What a drone is doing, as a key of LINES (or null: nothing to say). `d.gone`: it is no longer shown.
// A scheme's practice drone tells the run's phase (scheme-line.mjs), then how it ended; the others, whether they follow or are flown.
export function droneState(kind, d, run, result) {
  if (kind === 'practice-drone') {
    if (!run) return result === 'won' ? 'won' : result === 'failed' ? 'lost' : null;
    return run.phase === 'victory' ? 'won' : Object.hasOwn(LINES, run.phase) ? run.phase : null;
  }
  if (d?.gone) return 'home';
  return kind === 'friendly-drone' || d?.following ? 'follow' : 'fly';
}

// A line it wants to say (a change of state, or something that happened to it).
export function wish(v, line, now) { if (Object.hasOwn(LINES, line)) { v.want = line; v.wantAt = now; } }
// → the line it says now, or null. `busy`: until when another drone is talking.
export function nextLine(v, state, now, busy = 0) {
  if (state !== v.state) { v.state = state; if (state) wish(v, state, now); }
  if (!v.want) return null;
  if (now - v.wantAt > WISH) { v.want = null; return null; }
  if (now < busy || now - (v.saidAt ?? -Infinity) < EVERY) return null;
  const line = v.want;
  v.want = null; v.saidAt = now;
  return line;
}

// The rotors' numbers for one frame, every one finite and in its range.
// `speed`, `climb`: m/s; `away`: how fast it leaves the ear, m/s (toward is negative); `distance`: m.
// `small`: a body's device out behind it (device.mjs): higher, under half as loud, and nothing by 12 m.
export function humOf({ speed = 0, climb = 0, away = 0, distance = 0, big = false, small = false, hurt = 0, seed = 0, talking = false } = {}) {
  const work = hold(speed / 14, 0, 1, 0), lift = hold(climb / 5, -.6, 1, 0), torn = hold(hurt / 4, 0, 1, 0), d = hold(distance * (small ? 2.5 : 1), 0, 1e6, 1e6);
  // (Three times the true bend, so a pass at a body's pace is heard as one.)
  const bend = hold(343 / (343 + 3 * hold(away, -40, 40, 0)), .8, 1.25, 1);
  const far = hold(1 - (d / EARSHOT) ** 2, 0, 1, 0);
  const loud = (.035 + .04 * work + .025 * Math.max(0, lift)) * far * (big ? 1.25 : small ? .4 : 1) * (talking ? .5 : 1);
  return {
    pitch: hold(((big ? 118 : small ? 205 : 148) + 14 * hold(seed, 0, 1, 0)) * (1 + .32 * work + .22 * lift) * bend, 40, 600, 150),
    split: 1.013 + .03 * torn, // (a torn fan beats against the others)
    cutoff: hold(700 + 1500 * work + 500 * Math.max(0, lift), 200, 4000, 700),
    gain: hold(loud, 0, .15, 0),
    wash: hold((.012 + .03 * work) * far, 0, .06, 0),
    washAt: hold((1800 + 1400 * work) * bend, 400, 6000, 1800),
    flutter: hold(19 + 14 * work + 9 * torn, 5, 60, 19),
    depth: hold(loud * (.18 + .3 * torn), 0, .08, 0),
  };
}

// 🗣️ The voice. Formants of each vowel [F1, F2, F3] in a grown mouth; the drone's is smaller (`scale`).
const VOWELS = {
  iy: [270, 2290, 3010], ih: [390, 1990, 2550], eh: [530, 1840, 2480], ae: [660, 1720, 2410], aa: [730, 1090, 2440],
  ao: [570, 840, 2410], ah: [640, 1190, 2390], uh: [440, 1020, 2240], uw: [300, 870, 2240], er: [490, 1350, 1690],
};
const GLIDES = { ey: ['eh', 'iy'], ay: ['aa', 'ih'], ow: ['ao', 'uw'], aw: ['aa', 'uw'], oy: ['ao', 'ih'] };
// [F1, F2, F3, how loud] of the sounds that are voiced through a nearly shut mouth.
const HUMS = { l: [360, 1300, 2900, .6], r: [420, 1200, 1600, .6], w: [300, 700, 2200, .5], y: [280, 2250, 3000, .5], m: [250, 1000, 2200, .4], n: [250, 1500, 2500, .4], ng: [250, 2000, 2700, .4] };
// [the hiss's pitch, its width, how loud, voiced under it]
const HISSES = { s: [6200, 2400, .5, 0], z: [6000, 2400, .35, .4], sh: [3100, 1500, .6, 0], zh: [3100, 1500, .4, .4], f: [7000, 6000, .22, 0], v: [7000, 6000, .15, .4], th: [6500, 6000, .18, 0], dh: [6000, 6000, .12, .45] };
// [the burst's pitch, voiced]
const STOPS = { p: [900, 0], t: [4600, 0], k: [2300, 0], b: [700, 1], d: [3800, 1], g: [2000, 1] };

// A line's sounds as stretches of time: { d: seconds, f, g: formants at its start and end, v: voice, n: hiss, h: breath, p, q: pitch in semitones, chirp }.
export function segmentsOf(phones) {
  const out = [{ d: .1, chirp: 2 }], words = String(phones).split('|').map(w => w.trim().split(/\s+/).filter(Boolean)).filter(w => w.length);
  const vowel = s => VOWELS[s] || GLIDES[s];
  const last = words.flat().findLast(vowel);
  let syllable = 0;
  words.forEach((word, wi) => {
    if (wi) out.push({ d: .075, chirp: 1 });
    let first = true;
    for (const [i, s] of word.entries()) {
      if (vowel(s)) {
        const [a, b] = GLIDES[s] || [s, s], end = s === last && wi === words.length - 1 && word.lastIndexOf(s) === word.indexOf(s, word.lastIndexOf(s));
        const p = (first ? 2.5 : 0) - .6 * syllable++;
        out.push({ d: (GLIDES[s] ? .17 : .12) + (end ? .05 : 0), f: VOWELS[a], g: VOWELS[b], v: 1, p, q: end ? p - 3 : p });
        first = false;
      } else if (HUMS[s]) out.push({ d: .065, f: HUMS[s], v: HUMS[s][3] });
      else if (HISSES[s]) out.push({ d: .085, n: HISSES[s], v: HISSES[s][3] });
      else if (s === 'hh') out.push({ d: .06, h: 1 });
      else if (STOPS[s] || s === 'ch' || s === 'jh') {
        const [at, voiced] = STOPS[s] || [3100, s === 'jh' ? 1 : 0];
        out.push({ d: .04, v: voiced ? .12 : 0 });
        // (`k` and `g` burst where the vowel beside them is, low before `oh` and high before `ee`, and narrowly: at one pitch for all, `go` was heard as `do`.)
        const beside = s === 'k' || s === 'g' ? word.slice(i + 1).find(vowel) || word.slice(0, i).findLast(vowel) : null;
        const f2 = beside && VOWELS[GLIDES[beside]?.[word.indexOf(beside, i) < 0 ? 1 : 0] || beside][1];
        if (STOPS[s]) { out.push({ d: .018, n: f2 ? [Math.max(1100, Math.min(3200, 1.4 * f2)), 1200, .8, 0] : [at, 2500, .8, 0] }); if (!voiced) out.push({ d: .025, h: .7 }); }
        else out.push({ d: .07, n: voiced ? HISSES.zh : HISSES.sh, v: voiced ? .4 : 0 });
      }
    }
  });
  out.push({ d: .04 });
  // A sound with no mouth shape of its own takes the next one's (the mouth is already going there), and its pitch.
  for (let i = out.length - 1, f = null, p = 0; i >= 0; i--) {
    const s = out[i];
    if (s.f) f = s.f; else s.f = f;
    if (s.p !== undefined) p = s.p; else s.p = s.q = p;
    s.g ||= s.f;
  }
  for (let i = 0, f = VOWELS.ah; i < out.length; i++) { if (out[i].f) f = out[i].g; else out[i].f = out[i].g = f; }
  return out;
}

// → Float32Array: the sounds, spoken. Pure (its noise is counted, not rolled), so a test hears what a page does.
export function renderPhones(phones, rate = 48000, { pitch = 340, scale = 1.22, chirp = 1 } = {}) {
  const segs = segmentsOf(phones), total = segs.reduce((t, s) => t + s.d, 0), n = Math.ceil(total * rate), out = new Float32Array(n);
  const ease = seconds => 1 - Math.exp(-1 / (rate * seconds));
  const kf = ease(.014), ka = ease(.005), kp = ease(.03), tilt = ease(1 / (2 * Math.PI * 4000)), under = ease(1 / (2 * Math.PI * 60)), bright = ease(1 / (2 * Math.PI * 1000)), over = new Float32Array(n); // (`over`: the hisses and chirps, laid on the voice at their own loudness)
  const BW = [130, 150, 200];
  let si = 0, start = 0, end = segs[0].d * rate, seg = segs[0];
  let f = seg.f.slice(0, 3).map(v => v * scale), av = 0, an = 0, ah = 0, semis = seg.p, nf = 3000, nbw = 2000;
  let phase = 0, glot = 0, seedN = 22222, white = 0, chirpPhase = 0, dc = 0, dcIn = 0, dull = 0;
  const res = [0, 1, 2].map(() => ({ a: 0, b: 0, c: 0, y1: 0, y2: 0 })); // three formants in a row
  const hiss = { a: 0, b: 0, c: 0, x1: 0, x2: 0, y1: 0, y2: 0, level: 0 }; // the band a consonant's noise is heard through
  const band = (freq, bw) => {
    const w = 2 * Math.PI * Math.min(freq, rate * .42) / rate, alpha = Math.sin(w) * bw / (2 * freq), a0 = 1 + alpha;
    hiss.a = alpha / a0; hiss.b = 2 * Math.cos(w) / a0; hiss.c = -(1 - alpha) / a0;
    hiss.level = 1 / (.577 * Math.sqrt(Math.min(1, Math.PI * bw / rate))); // (as loud through a narrow band as a wide one, at any rate)
  };
  const tune = (r, freq, bw) => {
    r.c = -Math.exp(-2 * Math.PI * bw / rate);
    r.b = 2 * Math.exp(-Math.PI * bw / rate) * Math.cos(2 * Math.PI * Math.min(freq, rate * .45) / rate);
    r.a = 1 - r.b - r.c;
  };
  const run = (r, x) => { const y = r.a * x + r.b * r.y1 + r.c * r.y2; r.y2 = r.y1; r.y1 = y; return y; };
  for (let i = 0; i < n; i++) {
    while (i >= end && si < segs.length - 1) { seg = segs[++si]; start = end; end += seg.d * rate; chirpPhase = 0; }
    const u = Math.min(1, (i - start) / (end - start));
    for (let k = 0; k < 3; k++) f[k] += ((seg.f[k] + (seg.g[k] - seg.f[k]) * u) * scale - f[k]) * kf;
    av += ((seg.v || 0) - av) * ka; ah += ((seg.h || 0) - ah) * ka; an += ((seg.n ? seg.n[2] : 0) - an) * ka;
    semis += (seg.p + (seg.q - seg.p) * u - semis) * kp;
    if (seg.n) { nf = seg.n[0]; nbw = seg.n[1]; }
    if (i % 8 === 0) { for (let k = 0; k < 3; k++) tune(res[k], f[k], BW[k]); band(nf, nbw); }
    // The buzz: a saw, rounded off as a throat's is, with a little waver.
    phase += pitch * 2 ** (semis / 12) * (1 + .006 * Math.sin(2 * Math.PI * 6 * i / rate)) / rate;
    if (phase >= 1) phase -= 1;
    glot += (2 * phase - 1 - glot) * tilt;
    seedN = (Math.imul(seedN, 1103515245) + 12345) & 0x7fffffff;
    white = seedN / 0x3fffffff - 1;
    let y = run(res[2], run(res[1], run(res[0], av * glot * 1.6 + ah * white * .9)));
    // (Brightened over 1 kHz: three resonances in a row leave the upper two, which tell `ee` from `oo`, 35 dB under the first.)
    dull += (y - dull) * bright; y += 3 * (y - dull);
    const sh = hiss.a * (white - hiss.x2) + hiss.b * hiss.y1 + hiss.c * hiss.y2;
    hiss.x2 = hiss.x1; hiss.x1 = white; hiss.y2 = hiss.y1; hiss.y1 = sh;
    over[i] = .3 * an * sh * hiss.level;
    if (seg.chirp && chirp) {
      // 🐦 Between words, and before the first: a chirp going up (two for the first, the second higher).
      const turns = seg.chirp, w = (u * turns) % 1, tone = (1500 + 900 * w) * (1 + .15 * Math.floor(u * turns));
      chirpPhase += tone / rate;
      over[i] += .2 * chirp * Math.sin(Math.PI * w) ** 2 * Math.sin(2 * Math.PI * chirpPhase);
    }
    dc += (y - dcIn) - dc * under; dcIn = y; // (nothing under 60 Hz)
    out[i] = dc;
  }
  // The voice fills the room it is given (its loudest moment at .7); the hisses and chirps sit by it.
  // (Evened out first: at a pitch this high a vowel whose resonance falls between two harmonics came out a quarter as loud as its neighbour.)
  let peak = 0, env = 0, top = 0;
  const up = ease(.004), down = ease(.06);
  for (let i = 0; i < n; i++) top = Math.max(top, Math.abs(out[i]));
  for (let i = 0; i < n && top > 0; i++) {
    const m = Math.abs(out[i]) / top;
    env += (m - env) * (m > env ? up : down);
    out[i] *= 1 / Math.sqrt(Math.max(env, .05));
  }
  for (let i = 0; i < n; i++) { if (!Number.isFinite(out[i])) return new Float32Array(n); peak = Math.max(peak, Math.abs(out[i])); }
  const edge = Math.floor(rate * .005), level = peak > 1e-6 ? .7 / peak : 0;
  for (let i = 0; i < n; i++) out[i] = (out[i] * level + over[i]) * Math.min(1, i / edge, (n - 1 - i) / edge);
  return out;
}
export const renderLine = (line, rate, options) => renderPhones(LINES[line][1], rate, options);

// 🔊 The page's half: a voice a drone, by its key.
const voices = new Map(), spoken = new Map(), told = new Map(); // key → voice; line → AudioBuffer; key → what a voice let go had last said
let noise = null, talkUntil = 0, lastRun = null;

function noiseOf(a) {
  if (noise?.sampleRate === a.sampleRate) return noise;
  const length = a.sampleRate * 2, data = new Float32Array(length);
  let low = 0;
  for (let i = 0; i < length; i++) { const w = Math.random() * 2 - 1; low += .2 * (w - low); data[i] = (w * .5 + low) * .5; }
  noise = a.createBuffer(1, length, a.sampleRate);
  noise.copyToChannel(data, 0);
  return noise;
}

// (Only a finite value is ever set, as skate-sfx.mjs: one NaN in an AudioParam has silenced the Mac's speaker for every app.)
// (And only one that has moved, clearing what was asked before, as SpatialTones: WebKit keeps every ask, and a long list of them costs each frame.)
const set = (param, value, t, k = .05) => {
  if (!param || !finite(value) || !Number.isFinite(t) || Math.abs(param.value - value) < 1e-4 * Math.max(1, Math.abs(value))) return;
  param.cancelScheduledValues(t);
  param.setTargetAtTime(value, t, k);
};

function droneVoice(sfx, key, kind) {
  const a = sfx.audio, t = a.currentTime, seed = seedOf(key);
  const pan = a.createPanner(), low = a.createBiquadFilter(), gain = a.createGain(), band = a.createBiquadFilter(), wash = a.createGain(), air = a.createBufferSource();
  const flutter = a.createOscillator(), depth = a.createGain();
  Object.assign(pan, { panningModel: 'HRTF', distanceModel: 'inverse', refDistance: 1, maxDistance: 60, rolloffFactor: 1.4 });
  low.type = 'lowpass'; low.frequency.value = 700; low.Q.value = .7;
  gain.gain.value = 0; wash.gain.value = 0; depth.gain.value = 0;
  const rotors = [['sawtooth', 1], ['sawtooth', 1], ['square', .45]].map(([type, level]) => {
    const osc = a.createOscillator(), g = a.createGain();
    osc.type = type; osc.frequency.value = 150; g.gain.value = level;
    osc.connect(g).connect(low);
    osc.start(t);
    return osc;
  });
  low.connect(gain).connect(pan);
  air.buffer = noiseOf(a); air.loop = true;
  band.type = 'bandpass'; band.frequency.value = 1800; band.Q.value = .8;
  air.connect(band).connect(wash).connect(pan);
  air.start(t, seed * 1.7);
  flutter.frequency.value = 19;
  flutter.connect(depth).connect(gain.gain); // (the blades' beat, in its loudness)
  flutter.start(t);
  pan.connect(sightBus(a, key, sfx.environmentOutput())); // 👂 (hum and voice through one gain: sound-sight.mjs)
  return { key, kind, seed, pan, low, gain, band, wash, air, rotors, flutter, depth, x: 0, y: 0, z: 0, vx: 0, vy: 0, vz: 0, away: 0, d: Infinity, movedAt: 0, seenAt: 0, fans: 0 };
}

function letGo(sfx, v) {
  const t = sfx.audio?.currentTime || 0;
  for (const g of [v.gain.gain, v.wash.gain, v.depth.gain]) g.setTargetAtTime(0, t, .04);
  for (const src of [...v.rotors, v.flutter, v.air]) src.stop(t + .3);
  v.air.onended = () => { for (const node of [v.pan, v.low, v.gain, v.band, v.wash, v.depth]) node.disconnect(); };
  voices.delete(v.key); sightDrop(v.key);
  if (told.size > 64) told.clear();
  told.set(v.key, { state: v.state, saidAt: v.saidAt });
}

// A line is drawn once, at half the usual rate (some 10 ms of the page's time; nothing in it is over 10 kHz).
const SPOKEN_RATE = 24000;
function lineBuffer(a, line, reversed = false) {
  const key = reversed ? line + '/reverse' : line;
  let buffer = spoken.get(key);
  if (!buffer) {
    const data = renderLine(line, SPOKEN_RATE);
    buffer = a.createBuffer(1, data.length, SPOKEN_RATE);
    buffer.copyToChannel(reversed ? data.reverse() : data, 0);
    spoken.set(key, buffer);
  }
  return buffer;
}
export function scratchGreeting(sfx, position, velocity) {
  const a = sfx.audio, t = a.currentTime;
  if (t < (sfx.nextDockGrain || 0)) return;
  sfx.nextDockGrain = t + .018;
  const buffer = lineBuffer(a, 'hello', velocity < 0), src = a.createBufferSource(), gain = a.createGain();
  const rate = Math.max(.50, Math.min(3, .55 + Math.abs(velocity)*.34));
  const length = Math.min(.085, buffer.duration/rate), room = buffer.duration-length*rate;
  src.buffer = buffer;
  src.playbackRate.value = rate;
  gain.gain.setValueAtTime(.0001,t);
  gain.gain.exponentialRampToValueAtTime(.08,t+.008);
  gain.gain.exponentialRampToValueAtTime(.0001,t+length);
  src.connect(gain).connect(sfx.output);
  src.onended = () => { src.disconnect(); gain.disconnect(); };
  src.start(t, Math.max(0,room)*(velocity < 0 ? 1-position : position));
  src.stop(t+length);
}
// 🎶 The four lines of its way off the wrist and back are sung (2026-12-12, @jeffrey: "can we add aesthetivoxing
// to that like a bit of melody"): each word drawn by the voice above, then given a note by AesthetiVox (the WORLD
// singer of the prompt's sung glyphs, in its own worker). [the word's sounds, its note (MIDI), how long (ms)].
// In C, as the takeoff's chord is: out it climbs (G C, C E), and home it comes down (C G, G C).
export const SONGS = {
  letGo: [['l l eh', 67, 260], ['g ow', 72, 420]],
  hello: [['hh ah', 72, 250], ['l ow', 76, 450]],
  holdOn: [['hh ow l d', 72, 300], ['aa n', 67, 420]],
  goodbye: [['g uh d', 67, 260], ['b ay', 60, 480]],
};
// A song's words, each already sung (Float32Array at SPOKEN_RATE), as one line: a breath between them, its loudest moment at .6.
export function joinSung(words, rate = SPOKEN_RATE) {
  const gap = Math.round(rate * .03), out = new Float32Array(words.reduce((n, w) => n + w.length + gap, 0));
  let at = 0, peak = 0;
  for (const w of words) { out.set(w, at); at += w.length + gap; }
  for (const v of out) { if (!Number.isFinite(v)) return null; peak = Math.max(peak, Math.abs(v)); }
  if (!(peak > 1e-6)) return null;
  for (let i = 0; i < out.length; i++) out[i] *= .6 / peak;
  return out;
}
const sung = new Map(); // a line → its AudioBuffer, once sung; and each of its words alone, as `line:0`, `line:1`
let singing = false;
// Asked as the wrist comes up: the four are sung one word at a time, off the page's thread. Until a line is sung
// (or if the singer cannot be had) it is spoken, as before.
export function singWristLines(a) {
  if (singing || !a || typeof Worker === 'undefined') return;
  singing = true;
  let worker, id = 0;
  const jobs = new Map(), stop = () => { for (const job of jobs.values()) job.reject(Error('no singer')); jobs.clear(); worker?.terminate(); };
  try {
    worker = new Worker(new URL('./aesthetivox-worker.mjs', import.meta.url), { type: 'module' });
  } catch { return; }
  worker.onmessage = ({ data }) => { const job = jobs.get(data.id); jobs.delete(data.id); if (data.error) job?.reject(Error(data.error)); else job?.resolve(data.samples); };
  worker.onerror = stop;
  const sing = (key, pcm, midi, milliseconds) => new Promise((resolve, reject) => { jobs.set(++id, { resolve, reject }); worker.postMessage({ id, key, pcm, midi, milliseconds }); });
  (async () => {
    for (const [line, words] of Object.entries(SONGS)) {
      const parts = [];
      for (const [phones, midi, ms] of words) parts.push(await sing(`${line}:${phones}`, renderPhones(phones, SPOKEN_RATE, { chirp: 0 }), midi, ms));
      const keep = (key, data) => { if (!data) return; const buffer = a.createBuffer(1, data.length, SPOKEN_RATE); buffer.copyToChannel(data, 0); sung.set(key, buffer); };
      keep(line, joinSung(parts));
      parts.forEach((part, i) => keep(`${line}:${i}`, joinSung([part])));
    }
    worker.terminate();
  })().catch(stop);
}
// A fast scroll can cross both speech cues in one frame. Finish each phrase
// in order and discard old-direction speech when the user turns back.
const wristSpeech = new WeakMap();
export function speakFromWrist(sfx, line, at = null) {
  if (!sfx.ready) return;
  if (sfx.audio.currentTime < (wristSpeech.get(sfx.audio)?.notched || 0)) return; // (the wheel is singing it, a note a notch: below)
  wristSay(sfx, line, line === 'holdOn' || line === 'goodbye', sung.get(line) || lineBuffer(sfx.audio, line), at);
}
// 🎚️ A wheel's notch is a note (2026-12-12, @jeffrey: "what if each note was a notch on the scroll wheel"): the
// wrist's travel is five notches, and the first four out sing let, go, hel, lo; home, the same four sing hold, on,
// good, bye. `step`: 0 to 3, which of them; `home`: coming back. A word not yet sung is spoken. While the wheel
// sings, the lines' own cues (device.mjs) keep quiet, so nothing is said twice.
export const NOTCHES = { out: [['letGo', 0], ['letGo', 1], ['hello', 0], ['hello', 1]], home: [['holdOn', 0], ['holdOn', 1], ['goodbye', 0], ['goodbye', 1]] };
export function singNotch(sfx, step, home = false, at = null) {
  const note = NOTCHES[home ? 'home' : 'out'][step];
  if (!sfx.ready || !note) return;
  const a = sfx.audio, key = note.join(':');
  let buffer = sung.get(key) || spoken.get(key);
  if (!buffer) {
    const data = renderPhones(SONGS[note[0]][note[1]][0], SPOKEN_RATE, { chirp: 0 });
    buffer = a.createBuffer(1, data.length, SPOKEN_RATE);
    buffer.copyToChannel(data, 0);
    spoken.set(key, buffer);
  }
  wristSay(sfx, key, home, buffer, at);
  wristSpeech.get(a).notched = a.currentTime + 1.5;
}
// 🔉 It is a small voice out of the drone itself (2026-12-13, @jeffrey: "the voice from wrist drone is way too loud it should be spatial … quieter"): half as loud as it was, and heard from where the drone is (`at`, view.mjs deviceAt), falling off with distance. With the ear at the drone, or no place known, it is in the head.
export const WRIST_VOICE = Object.freeze({ gain: .08, near: 1.2, rolloff: 1.4 });
function wristSay(sfx, line, returning, buffer, at = null) {
  const a = sfx.audio, now = a.currentTime;
  let speech = wristSpeech.get(a);
  if (!speech) wristSpeech.set(a, speech = { sources: new Set(), end: 0 });
  if (speech.returning !== returning) {
    for (const src of speech.sources) src.stop();
    speech.sources.clear();
    speech.end = now;
  } else if (speech.last === line && now < speech.end + .5) return;
  speech.returning = returning;
  speech.last = line;
  const start = Math.max(now, speech.end), src = a.createBufferSource(), gain = a.createGain();
  src.buffer = buffer;
  gain.gain.value = WRIST_VOICE.gain;
  const L = a.listener, ear = { x: L.positionX?.value, y: L.positionY?.value, z: L.positionZ?.value }, real = (p) => !!p && [p.x, p.y, p.z].every(Number.isFinite);
  const pan = real(at) && real(ear) && Math.hypot(at.x - ear.x, at.y - ear.y, at.z - ear.z) >= .5 && a.createPanner ? a.createPanner() : null;
  if (pan) {
    Object.assign(pan, { panningModel: 'HRTF', distanceModel: 'inverse', refDistance: WRIST_VOICE.near, maxDistance: 60, rolloffFactor: WRIST_VOICE.rolloff });
    if (pan.positionX) { pan.positionX.value = at.x; pan.positionY.value = at.y; pan.positionZ.value = at.z; } else pan.setPosition?.(at.x, at.y, at.z);
    src.connect(gain).connect(pan).connect(sfx.output);
  } else src.connect(gain).connect(sfx.output);
  speech.sources.add(src);
  src.onended = () => { speech.sources.delete(src); src.disconnect(); gain.disconnect(); pan?.disconnect(); };
  src.start(start);
  speech.end = start + src.buffer.duration + .045;
}

// (The rest are drawn one at a time between frames once a drone is first heard, so none is drawn in the frame it is said.)
let warming = false;
function warm(a) {
  if (warming) return;
  warming = true;
  const rest = Object.keys(LINES);
  const next = () => { const line = rest.shift(); if (!line) return; try { lineBuffer(a, line); } catch { return; } setTimeout(next, 120); };
  setTimeout(next, 500);
}

function say(sfx, v, line, now) {
  const a = sfx.audio, buffer = lineBuffer(a, line);
  // (One drawing of a line for all of them: a bigger drone plays it slower and lower, a small one quicker, each a little its own.)
  const rate = hold((v.kind === 'practice-drone' ? .88 : .97) + .15 * v.seed, .7, 1.3, 1);
  const src = a.createBufferSource(), g = a.createGain();
  src.buffer = buffer; src.playbackRate.value = rate; g.gain.value = .5;
  src.connect(g).connect(v.pan);
  src.onended = () => { src.disconnect(); g.disconnect(); };
  src.start(a.currentTime);
  v.talkUntil = talkUntil = now + buffer.duration / rate * 1000 + 250; // (never two at once)
  said = { key: v.key, line, at: now };
}
let said = null;
// (For a test or the console: who is voiced, and the last line said.)
export const droneSoundState = () => ({ voices: [...voices.values()].map(v => ({ key: v.key, kind: v.kind, d: v.d, state: v.state, gone: !!v.gone })), said, talkUntil });

// Once a frame. `scene`: { eyes: the drones looking on (client.mjs `drones`), heads: the shown head rows (a scheme's drones among them),
// training, results: the snapshot's run and how runs ended, now } — or null when nothing should sound (every voice is let go).
export function droneSound(sfx, scene) {
  if (!sfx.ready || !sfx.audio?.createPanner) return;
  const a = sfx.audio, t = a.currentTime, L = a.listener;
  const ear = scene && L.positionX ? { x: L.positionX.value, y: L.positionY.value, z: L.positionZ.value } : null; // (SpatialTones keeps the ear at the eye)
  if (!ear || ![ear.x, ear.y, ear.z].every(finite)) { for (const v of [...voices.values()]) letGo(sfx, v); return; }
  const now = finite(scene.now) ? scene.now : performance.now();
  const shown = [];
  for (const d of scene.eyes?.values?.() || []) if (now - d.at < 1500) shown.push({ key: 'eye:' + d.id, kind: 'eye', x: d.x, y: d.y, z: d.z, following: !!d.following, fans: d.lostFans || 0 });
  // 🛸 A body's device (client.mjs `devices`): its hum only. It says nothing and is not named to the ear's picture: it is its wearer's, not a stranger.
  for (const d of scene.devices || []) shown.push({ key: 'device:' + d.seat, kind: 'device', x: d.x, y: d.y, z: d.z, fans: 0 });
  for (const [id, x, y, z, , kind, , , , , , , lostFans] of scene.heads || [])
    if (kind === 'practice-drone' || kind === 'friendly-drone') shown.push({ key: 'head:' + id, kind, x, y, z, fans: lostFans || 0 });
  const near = shown.filter(d => [d.x, d.y, d.z].every(finite)).map(d => ({ ...d, d: Math.hypot(d.x - ear.x, d.y - ear.y, d.z - ear.z) }))
    .filter(d => d.d < EARSHOT + 2).sort((p, q) => p.d - q.d).slice(0, VOICED);
  const run = scene.training || null;
  if (run) lastRun = run;
  const result = !run && lastRun ? scene.results?.[lastRun.seat]?.result : null;
  const live = new Set(near.map(d => d.key)), there = new Set(shown.map(d => d.key));
  for (const d of near) {
    let v = voices.get(d.key);
    const fresh = !v;
    if (fresh) {
      voices.set(d.key, v = droneVoice(sfx, d.key, d.kind));
      warm(a);
      Object.assign(v, { x: d.x, y: d.y, z: d.z, d: d.d, movedAt: now, fans: d.fans });
      // (One already about when it is first heard does not announce itself; a scheme's drone, new to its phase, does:
      // but not again for coming back into earshot, or for the page having been away.)
      const was = told.get(d.key);
      if (was) { v.state = was.state; v.saidAt = was.saidAt; }
      else if (d.kind !== 'practice-drone') v.state = droneState(d.kind, d, run, result);
    }
    v.kind = d.kind; v.gone = false; v.seenAt = now;
    // How fast it goes, from where it was (eased; its place arrives in steps, so only a step is measured).
    const moved = Math.hypot(d.x - v.x, d.y - v.y, d.z - v.z), dt = (now - v.movedAt) / 1000;
    if (moved > 1e-4 && dt > .004) {
      if (moved < 12) { v.vx += ((d.x - v.x) / dt - v.vx) * .3; v.vy += ((d.y - v.y) / dt - v.vy) * .3; v.vz += ((d.z - v.z) / dt - v.vz) * .3; } // (a warp is not a speed)
      v.x = d.x; v.y = d.y; v.z = d.z; v.movedAt = now;
    } else if (dt > .35) { v.vx *= .8; v.vy *= .8; v.vz *= .8; }
    // (How fast the gap opens, with the ear's own going in it: the bend as it passes.)
    const gap = (now - (v.dAt ?? now)) / 1000;
    if (gap > .004 && !fresh) v.away += (hold((d.d - v.d) / gap, -40, 40, 0) - v.away) * .15;
    v.d = d.d; v.dAt = now;
    if (d.fans > v.fans) wish(v, 'hurt', now);
    v.fans = d.fans;
    // 🛡️ (Inside the ear a sound has no side: HRTF there gives WebKit nothing to stand on, as sfx.mjs SpatialTones guards.)
    if (d.d < .3 && v.pan.panningModel === 'HRTF') v.pan.panningModel = 'equalpower';
    else if (d.d > .5 && v.pan.panningModel === 'equalpower') v.pan.panningModel = 'HRTF';
    if (fresh && v.pan.positionX) { v.pan.positionX.value = d.x; v.pan.positionY.value = d.y; v.pan.positionZ.value = d.z; }
    else if (v.pan.positionX) { set(v.pan.positionX, d.x, t); set(v.pan.positionY, d.y, t); set(v.pan.positionZ, d.z, t); }
    else v.pan.setPosition?.(d.x, d.y, d.z);
    const h = humOf({ speed: Math.hypot(v.vx, v.vy * .5, v.vz), climb: v.vy, away: v.away, distance: d.d, big: d.kind === 'practice-drone', small: d.kind === 'device', hurt: d.fans, seed: v.seed, talking: now < (v.talkUntil || 0) });
    set(v.rotors[0].frequency, h.pitch, t, .08); set(v.rotors[1].frequency, h.pitch * h.split, t, .08); set(v.rotors[2].frequency, h.pitch / 2, t, .08);
    set(v.low.frequency, h.cutoff, t, .12);
    set(v.gain.gain, h.gain, t, .1); set(v.depth.gain, h.depth, t, .1); set(v.flutter.frequency, h.flutter, t, .1);
    set(v.wash.gain, h.wash, t, .1); set(v.band.frequency, h.washAt, t, .12);
    if (d.kind === 'device') continue;
    const line = nextLine(v, droneState(d.kind, d, run, result), now, talkUntil);
    if (line && d.d < SPEAKS_WITHIN) say(sfx, v, line, now);
    if (sightOpen()) heard(d.key, 'drone', d, now < (v.talkUntil || 0) ? 1 : Math.min(1, .2 + h.gain * 5), { word: now < (v.talkUntil || 0) ? 'drone speaking' : '', can: true }); // 👂
  }
  // One no longer voiced: out of earshot or past the six, it is let go; gone from the room, it stays a moment where it was, silent but for a last line.
  for (const v of [...voices.values()]) {
    if (live.has(v.key)) continue;
    const gone = !there.has(v.key);
    if (v.kind === 'device' || (now >= (v.talkUntil || 0) && (!gone || now - v.seenAt > LINGER))) { letGo(sfx, v); continue; } // (never cut off mid-word)
    for (const g of [v.gain.gain, v.wash.gain, v.depth.gain]) set(g, 0, t, .08);
    if (!gone) continue;
    v.gone = true;
    const line = nextLine(v, droneState(v.kind, v, run, result), now, talkUntil);
    if (line && v.d < SPEAKS_WITHIN) say(sfx, v, line, now);
  }
}
