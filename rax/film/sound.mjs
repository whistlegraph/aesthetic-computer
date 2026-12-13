#!/usr/bin/env node
// 🔊 A take's sound, heard from where the camera was. Nothing is laid over a
// film: every sound comes from something in the world and is heard from the
// lens, frame by frame, as the camera page logged them (stage.mjs writes
// <take>.blocking.json: the camera's pose and where everyone stood).
//
//   🗣️ lines: each actor's voice (voices.mjs) from their mouth, from when
//      the director's line() said it (<take>.sound.json).
//   📻 radio: RAX RADIO as it was on air while the take was shot (shoot.mjs
//      records the station), from the wrist of whoever carries it, through a
//      wrist speaker's small cone, ducked under the dialogue.
//   💥 cues: a splash where the director called one, and a jump wherever an actor jumped.
//   🌬️ air: a little all the time, and wind as the drone flies fast.
//
// A source is quieter with distance, softer with distance (the air takes the
// top first), left or right of the lens as it stands, and late by the time
// sound takes to cross the gap (so it bends in pitch as the drone dives past).
// A voice comes from the front of a face and goes the way the face looks:
// quieter and duller off to the side and behind (a talker's directivity).
// Each of the lens's two ears hears it at its own moment, the far one later
// and duller in the head's shadow.
//
//   node rax/film/sound.mjs out/dive-1080x1920-….mp4     mix a take again
import { readFileSync, writeFileSync, existsSync, rmSync } from 'node:fs';
import { execFileSync, spawnSync } from 'node:child_process';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { wristBlipHz } from '../sfx.mjs';
import { VOICES } from './voices.mjs';

export const STATION = 'https://rax.ac/rax-radio.mp3';
const SCREAM = resolve(dirname(fileURLToPath(import.meta.url)), '../scream.mp3'); // (rax's fall scream, sfx.mjs)
// A film's station: one of the wrist's (rax-radio, kpbj, r8dio, as rax.ac serves them) or any stream's address.
export const stationURL = (station) => (!station ? STATION : /^https?:/.test(station) ? station : `https://rax.ac/${station}.mp3`);
const SR = 48000, SOUND_SPEED = 343, BLOCK = 128;
const FFMPEG = existsSync('/opt/homebrew/bin/ffmpeg') ? '/opt/homebrew/bin/ffmpeg' : 'ffmpeg';
const FFPROBE = existsSync('/opt/homebrew/bin/ffprobe') ? '/opt/homebrew/bin/ffprobe' : 'ffprobe';

// How each kind of source falls off: level at `ref` metres, and the power of the fall
// (1 is the inverse-distance law; under 1, the way films keep dialogue readable).
const VOICE = { ref: 1.2, power: 0.6, level: 1 };
const RADIO = { ref: 1, power: 0.9, level: 0.95 };
const SPLASH = { ref: 1.5, power: 0.8, level: 1.1 };
const HUP = { ref: 1.2, power: 0.6, level: 0.9 }, SCUFF = { ref: 1, power: 0.7, level: 0.8 };

// 🎚️ Decode any audio to mono floats at SR.
function decode(file, { start = 0, seconds = null } = {}) {
  const args = ['-v', 'error', ...(start > 0 ? ['-ss', String(start)] : []), '-i', file, ...(seconds ? ['-t', String(seconds)] : []), '-ac', '1', '-ar', String(SR), '-f', 'f32le', 'pipe:1'];
  const raw = execFileSync(FFMPEG, args, { maxBuffer: 1 << 30 });
  return new Float32Array(raw.buffer, raw.byteOffset, raw.byteLength / 4).slice();
}
const rms = (x) => { let s = 0; for (const v of x) s += v * v; return Math.sqrt(s / Math.max(1, x.length)); };
const toRms = (x, target) => { const k = target / Math.max(1e-6, rms(x)); for (let i = 0; i < x.length; i++) x[i] *= k; return x; };

// RBJ biquads, run in place.
function biquad(x, type, f, q = Math.SQRT1_2) {
  const w = (2 * Math.PI * f) / SR, c = Math.cos(w), a = Math.sin(w) / (2 * q);
  const [b0, b1, b2] = type === 'lowpass' ? [(1 - c) / 2, 1 - c, (1 - c) / 2] : type === 'bandpass' ? [a, 0, -a] : [(1 + c) / 2, -(1 + c), (1 + c) / 2];
  const a0 = 1 + a, a1 = -2 * c, a2 = 1 - a;
  let x1 = 0, x2 = 0, y1 = 0, y2 = 0;
  for (let i = 0; i < x.length; i++) {
    const y = (b0 * x[i] + b1 * x1 + b2 * x2 - a1 * y1 - a2 * y2) / a0;
    x2 = x1; x1 = x[i]; y2 = y1; y1 = y; x[i] = y;
  }
  return x;
}
// A seeded noise, so a mix comes out the same each time.
function noise(seed) {
  let s = seed >>> 0;
  return () => { s = (s + 0x6d2b79f5) >>> 0; let t = s; t = Math.imul(t ^ (t >>> 15), t | 1); t ^= t + Math.imul(t ^ (t >>> 7), t | 61); return (((t ^ (t >>> 14)) >>> 0) / 4294967296) * 2 - 1; };
}

// 🎬 The blocking, asked for at any second: the camera's pose and each handle's [x, y, z, yaw, pitch], between frames.
export function timeline(frames) {
  const rows = frames.filter((f) => f.camera);
  if (!rows.length) throw Error('the blocking has no camera in it');
  const find = (t) => {
    let lo = 0, hi = rows.length - 1;
    if (t <= rows[0].t) return [rows[0], rows[0], 0];
    if (t >= rows[hi].t) return [rows[hi], rows[hi], 0];
    while (hi - lo > 1) { const mid = (lo + hi) >> 1; if (rows[mid].t <= t) lo = mid; else hi = mid; }
    return [rows[lo], rows[hi], (t - rows[lo].t) / Math.max(1e-6, rows[hi].t - rows[lo].t)];
  };
  const mix = (a, b, k) => a.map((v, i) => v + (b[i] - v) * k);
  const yawMix = (a, b, k) => a + ((((b - a) % 360) + 540) % 360 - 180) * k;
  return {
    end: rows.at(-1).t,
    water(t) { const [a, b, k] = find(t); return (a.water || 0) * (1 - k) + (b.water || 0) * k; },
    camera(t) {
      const [a, b, k] = find(t);
      if (a.cut !== b.cut) return k < 1 ? a.camera : b.camera;
      const c = mix(a.camera, b.camera, k);
      c[3] = yawMix(a.camera[3], b.camera[3], k);
      return c;
    },
    cameraSpeed(t) {
      const [a, b] = find(t), dt = b.t - a.t;
      if (dt <= 0 || a.cut !== b.cut) return 0;
      const speed = Math.hypot(...a.camera.slice(0, 3).map((v, i) => b.camera[i]-v)) / dt;
      return speed <= 60 ? speed : 0; // Older takes have no cut markers.
    },
    wrist(handle, t) {
      const [a, b, k] = find(t), p = a.wrists?.[handle], q = b.wrists?.[handle];
      if (p && q && a.cut === b.cut) return mix(p, q, k);
      return (k < 1 ? p : q) || wrist(this.who(handle, t));
    },
    who(handle, t) {
      const [a, b, k] = find(t), p = a.at[handle], q = b.at[handle] || p;
      if (!p) return null;
      const r = mix(p, q, k); r[3] = yawMix(p[3], q[3], k); return r;
    },
  };
}
// Where a body's sounds come from: the mouth, and the wrist (as client.mjs's radioWrist places it).
// The blocking keeps each body's eye and its look ([x, y, z, yaw, pitch], degrees; pitch only since 2026-12-11): the mouth is
// 8 cm under the eyes and 9 cm out in front of them, the way the face is turned, as world.mjs direction() turns a look.
export const facing = (p) => {
  if (!p) return null;
  const y = (p[3] * Math.PI) / 180, q = ((p[4] || 0) * Math.PI) / 180;
  return [Math.sin(y) * Math.cos(q), Math.sin(q), Math.cos(y) * Math.cos(q)];
};
export const mouth = (p) => { const f = facing(p); return f && [p[0] + 0.09 * f[0], p[1] - 0.08 + 0.05 * f[1], p[2] + 0.09 * f[2]]; };

// 🗣️ A talker is loudest ahead and quieter round the side and behind: about 2.5 dB down at 90° and 6.5 dB behind, overall
// (Chu & Warnock 2002, NRC, talkers measured all round), and the top goes first (4–8 kHz falls 10 dB or more behind: Monson,
// Hunter & Story 2012). `toward` is 1 with the face square on to the lens, 0 with its back to it; gives a gain and the top's corner (Hz).
export function talker(toward) {
  const off = Math.max(0, Math.min(1, 1 - toward));
  return { gain: 10 ** ((-6.5 * off ** 1.3) / 20), corner: 3000 * 6 ** (1 - off) };
}
// 👂 The lens hears with a head's two ears: a sound from one side reaches the far ear later, by Woodworth's (r / c)(θ + sin θ)
// (r 8.75 cm, so 0.66 ms at the most), and duller, in the head's shadow. `across` is the sine of the bearing, + to the lens's left.
export const HEAD = 0.0875;
export const earLag = (across) => { const th = Math.asin(Math.max(-1, Math.min(1, across))); return (HEAD / SOUND_SPEED) * (th + Math.sin(th)); };
const wrist = (p) => p && [p[0] + 0.28 * Math.cos((p[3] * Math.PI) / 180), p[1] - 0.55, p[2] - 0.28 * Math.sin((p[3] * Math.PI) / 180)];

// 📍 One source into the stereo mix: `signal` starts at `start` seconds on the take; `place(t)` says where it is, and `aim(t)`
// (a voice's) the way it faces.
export function place(out, signal, start, where, { ref, power, level }, camera, gainAt = () => 1, aim = null) {
  const [L, R] = out, n = L.length, rate = SR, shade = 1 - Math.exp((-2 * Math.PI * 1500) / rate);
  const ears = [{ lp: 0, sh: 0, out: 0 }, { lp: 0, sh: 0, out: 0 }];
  for (let b = 0; b < n; b += BLOCK) {
    const t = (b + BLOCK / 2) / rate, at = where(t);
    if (!at) continue;
    const c = camera(t), dx = at[0] - c[0], dy = at[1] - c[1], dz = at[2] - c[2];
    const d = Math.max(0.3, Math.hypot(dx, dy, dz));
    // Bearing against the lens: + is to the camera's left (the vocabulary's sides: "their left is +").
    const rel = ((Math.atan2(dx, dz) * 180) / Math.PI - c[3]) * (Math.PI / 180);
    const across = Math.sin(rel) * Math.min(1, Math.hypot(dx, dz) / d), rear = (1 - Math.cos(rel)) / 2;
    // Which way a voice goes: its face against the way to the lens (the lens is at -dx, -dy, -dz from it).
    // (A voice the lens is right behind, its own when it looks out of that body's eyes, film camera `eye`, is heard as a body hears itself: by ears at the side of the head.)
    const f = aim?.(t), voice = f ? talker(d < 0.35 ? 0.5 : (1 - (f[0] * dx + f[1] * dy + f[2] * dz) / d) / 2) : null;
    const pan = -0.75 * across, g = level * Math.min(1, (ref / d) ** power) * (1 - 0.25 * rear) * (voice ? voice.gain : 1) * gainAt(t);
    const gains = [g * Math.cos(((pan + 1) * Math.PI) / 4), g * Math.sin(((pan + 1) * Math.PI) / 4)];
    // Air takes the top first; behind the lens, a little more; a face turned away, more again (two corners in a row, as one).
    const thin = (17000 / (1 + d / 14)) * (1 - 0.35 * rear), fc = voice ? 1 / (1 / thin + 1 / voice.corner) : thin, a = 1 - Math.exp((-2 * Math.PI * fc) / rate);
    const late = d / SOUND_SPEED, lag = earLag(across);
    const lates = [late + Math.max(0, -lag), late + Math.max(0, lag)], shadow = [0.65 * Math.max(0, -across), 0.65 * Math.max(0, across)];
    for (let i = b; i < Math.min(n, b + BLOCK); i++) {
      for (let e = 0; e < 2; e++) {
        const s = (i / rate - start - lates[e]) * rate, j = Math.floor(s);
        if (j < 0 || j + 1 >= signal.length) continue;
        const v = signal[j] + (signal[j + 1] - signal[j]) * (s - j), ear = ears[e];
        ear.lp += a * (v - ear.lp);
        ear.sh += shade * (ear.lp - ear.sh);
        ear.out += 0.5 * ((ear.lp + shadow[e] * (ear.sh - ear.lp)) * gains[e] - ear.out); // (a short slew, so a gain step never clicks)
        (e ? R : L)[i] += ear.out;
      }
    }
  }
}

// 💥 A body going into water from a height: a crash of white water, a thump under it, and spray settling.
function splash(seed = 7) {
  const n = Math.round(SR * 2.2), x = new Float32Array(n), rnd = noise(seed);
  let lp = 0, hp = 0, prev = 0;
  for (let i = 0; i < n; i++) {
    const t = i / SR, fc = 900 + 6500 * Math.exp(-t / 0.18), a = 1 - Math.exp((-2 * Math.PI * fc) / SR);
    const crash = Math.min(1, t / 0.004) * Math.exp(-t / 0.26), w = rnd();
    lp += a * (w - lp);
    const spray = Math.exp(-t / 0.9) * (t > 0.05 ? 1 : 0);
    hp = 0.92 * (hp + w - prev); prev = w;
    const thump = Math.sin(2 * Math.PI * (38 + 30 * Math.exp(-t / 0.05)) * t) * Math.exp(-t / 0.13);
    x[i] = 0.9 * crash * lp + 0.55 * thump + 0.07 * spray * hp * (0.6 + 0.4 * Math.sin(t * 37));
  }
  return x;
}

// 🐇 A jump, as rax hears a body leave the ground (sfx.mjs hop): a short voiced "hup", a saw going up a third of an octave in under a tenth of a
// second through the formants of a closed, round vowel, from the mouth; and from the feet, the scuff of the push off the ground.
export function hup(seed = 3) {
  const n = Math.round(SR * 0.14), saw = new Float32Array(n), out = new Float32Array(n), f0 = 250 * (0.97 + 0.06 * ((seed * 0.618) % 1));
  let phase = 0;
  for (let i = 0; i < n; i++) { phase += (f0 * 1.55 ** Math.min(1, i / SR / 0.085)) / SR; saw[i] = 2 * (phase % 1) - 1; }
  for (const [hz, q, level] of [[520, 5, 1], [980, 7, 0.55], [2400, 9, 0.18]]) {
    const band = biquad(saw.slice(), 'bandpass', hz * 1.12, q);
    for (let i = 0; i < n; i++) out[i] += band[i] * level;
  }
  for (let i = 0; i < n; i++) { const t = i / SR; out[i] *= t < 0.01 ? t / 0.01 : Math.exp(-(t - 0.01) / 0.025); }
  return toRms(out, 0.07);
}
export function scuff(seed = 5) {
  const n = Math.round(SR * 0.09), x = new Float32Array(n), rnd = noise(seed);
  for (let i = 0; i < n; i++) { const t = i / SR; x[i] = rnd() * Math.min(1, t / 0.003) * Math.exp(-t / 0.025); }
  return toRms(biquad(biquad(x, 'lowpass', 2200), 'highpass', 300), 0.05);
}

// 🌬️ Air: a whisper all the time, and wind with the drone's speed.
function air(out, blocking) {
  const [L, R] = out, n = L.length, rl = noise(11), rr = noise(23);
  let ll = 0, lr = 0, speed = 0;
  const a = 1 - Math.exp((-2 * Math.PI * 520) / SR);
  for (let b = 0; b < n; b += BLOCK) {
    const t = b / SR, v = blocking.cameraSpeed(t);
    speed += (v - speed) * .015;
    const wind = Math.min(1, Math.max(0, (speed - 4) / 25)) ** 1.3;
    const g = (0.008 + 0.065 * wind) * (1 - blocking.water(t));
    for (let i = b; i < Math.min(n, b + BLOCK); i++) {
      const gust = 1 + 0.35 * Math.sin((i / SR) * 2.3) * Math.sin((i / SR) * 0.7 + 1);
      ll += a * (rl() - ll); lr += a * (rr() - lr);
      L[i] += ll * g * gust; R[i] += lr * g * gust;
    }
  }
}

// The dialogue's envelope: 1 while anyone speaks, eased in and out, for ducking the radio under it.
function talking(cues) {
  const lines = cues.filter((c) => c.kind === 'line');
  return (t) => {
    let k = 0;
    for (const c of lines) {
      const into = (t - c.t) / 0.12, out = (c.t + c.seconds - t) / 0.45 + 1;
      k = Math.max(k, Math.max(0, Math.min(1, into, out)));
    }
    return k;
  };
}

// ⏱️ The room's clock through the take (the director's 'rate' cues): how fast it runs at take time t.
function clockOf(cues) {
  const steps = cues.filter((c) => c.kind === 'rate').sort((a, b) => a.t - b.t);
  return (t) => { let r = 1; for (const s of steps) { if (s.t > t) break; r = s.rate; } return r; };
}
// A recording played on the room's clock from take time `start`, `from` seconds into it: slowed, it
// sounds lower, as tape does.
function onClock(signal, from, start, n, rate) {
  const out = new Float32Array(n);
  let at = from * SR;
  for (let i = Math.max(0, Math.round(start * SR)); i < n; i++) {
    const j = Math.floor(at);
    if (j >= 0 && j + 1 < signal.length) out[i] = signal[j] + (signal[j + 1] - signal[j]) * (at - j);
    at += rate(i / SR);
  }
  return out;
}

export async function mixTake(mp4, { log = console.log } = {}) {
  const base = mp4.replace(/\.mp4$/, ''), dir = dirname(mp4);
  const sheet = JSON.parse(readFileSync(`${base}.sound.json`, 'utf8'));
  const frames = JSON.parse(readFileSync(join(dir, sheet.blocking), 'utf8'));
  const seconds = Number(execFileSync(FFPROBE, ['-v', 'error', '-select_streams', 'v:0', '-show_entries', 'format=duration', '-of', 'csv=p=0', mp4]).toString().trim());
  const n = Math.round(seconds * SR), out = [new Float32Array(n), new Float32Array(n)];
  const blocking = timeline(frames), camera = (t) => blocking.camera(t);
  const clock = clockOf(sheet.cues), slowed = sheet.cues.some((c) => c.kind === 'rate' && c.rate < 1);

  // 🗣️ Lines, each from the speaker's mouth.
  for (const c of sheet.cues.filter((c) => c.kind === 'line')) {
    const voice = biquad(toRms(decode(join(VOICES, `${c.key}.mp3`)), 0.1), 'highpass', 90);
    place(out, voice, c.t, (t) => mouth(blocking.who(c.who, t)), VOICE, camera, undefined, (t) => facing(blocking.who(c.who, t)));
  }
  // 📻 The radio, from the carrier's wrist: a small speaker (no lows, no air), pushed a little, ducked under talk.
  if (sheet.radio) {
    // (`rolled`: how long before the recording stopped the roll was; older sheets kept `offset`, from its first bytes.)
    const file = join(dir, sheet.radio.file);
    let radio = decode(file);
    const offset = sheet.radio.rolled != null ? radio.length / SR - sheet.radio.rolled : Math.max(0, sheet.radio.offset || 0);
    radio = biquad(biquad(biquad(radio, 'highpass', 210, 0.8), 'highpass', 210, 0.6), 'lowpass', 6800);
    toRms(radio, 0.12);
    for (let i = 0; i < radio.length; i++) radio[i] = Math.tanh(radio[i] * 1.8) / 1.8;
    const talk = talking(sheet.cues);
    if (slowed) radio = onClock(radio, offset, 0, n, clock); // (in slow motion the wrist plays slow too)
    const levels = sheet.cues.filter(c => c.kind === 'radio-level' && c.who === sheet.radio.who);
    const volume = t => levels.length ? (levels.findLast(c => c.t <= t)?.level || 0) : 1;
    const taps = sheet.cues.filter(c => c.kind === 'tap' && c.who === sheet.radio.who && c.button.startsWith('volume-'));
    const tapDip = t => taps.reduce((gain, c) => {
      const age = t - c.t;
      return Math.min(gain, 1 - .45 * Math.max(0, Math.min(1, (age+.012)/.012, (.15-age)/.08)));
    }, 1);
    place(out, radio, slowed ? 0 : -offset, t => blocking.wrist(sheet.radio.who, t), RADIO, camera, t => volume(t) * tapDip(t) * (1 - 0.5 * talk(t)));
    log(`radio: ${(radio.length / SR).toFixed(1)} s off the station, from @${sheet.radio.who}'s wrist (${offset.toFixed(2)} s in at the roll${offset < 0 ? ': it starts late' : ''})`);
  }
  // 😱 A scream: rax's own (scream.mp3), from the mouth, sliding down in pitch as the fall goes on
  // (as sfx.mjs bends it). A submerged cry lasts from impact until the next breath.
  for (const c of sheet.cues.filter((c) => c.kind === 'scream')) {
    const impact = sheet.cues.find((e) => e.kind === 'splash' && e.who === c.who && e.t > c.t)?.t ?? c.t + 3.5;
    const through = sheet.cues.some(e => e.kind === 'underwaterCry' && e.who === c.who && Math.abs(e.t - impact) < 0.05);
    const end = through ? sheet.cues.find(e => e.kind === 'breath' && e.who === c.who && e.t >= impact)?.t ?? impact + 1.5 : impact;
    const raw = toRms(decode(SCREAM), 0.17), n = Math.round((end - c.t) * SR), out1 = new Float32Array(n);
    const onset = raw.findIndex(sample => Math.abs(sample) > .025);
    let at = Math.max(0, onset - SR*.01);
    for (let i = 0; i < n; i++) {
      if (at + 1 >= raw.length) {
        if (!through) break;
        at = raw.length * 0.45;
      }
      const k = i / n, j = Math.floor(at);
      out1[i] = (raw[j] + (raw[j + 1] - raw[j]) * (at - j)) * Math.min(1, (n - i) / (0.04 * SR));
      at += (1.1 - 0.25 * k) * Math.max(.82, clock(c.t + i / SR)); // (a little high at the edge, lower as the water comes up; slowed with the room)
    }
    place(out, out1, c.t, (t) => mouth(blocking.who(c.who, t)), VOICE, camera, undefined, (t) => facing(blocking.who(c.who, t)));
  }
  // 💥 Cues. A jump: its "hup" from the jumper's mouth the way they face, the push off from their feet (eyes less 1.65 m).
  sheet.cues.filter((c) => c.kind === 'jump').forEach((c, i) => {
    place(out, hup(3 + i), c.t, (t) => mouth(blocking.who(c.who, t)), HUP, camera, undefined, (t) => facing(blocking.who(c.who, t)));
    const at = blocking.who(c.who, c.t);
    if (at) place(out, scuff(5 + i), c.t + 0.01, () => [at[0], at[1] - 1.65, at[2]], SCUFF, camera);
  });
  for (const c of sheet.cues.filter((c) => c.kind === 'splash')) {
    const at = blocking.who(c.who, c.t);
    if (at) place(out, splash(), c.t, () => [at[0], at[1] - 1.2, at[2]], SPLASH, camera);
  }
  for (const c of sheet.cues.filter(c => c.kind === 'slide')) {
    const at = blocking.who(c.who,c.t), jump = sheet.cues.find(e => e.who === c.who && e.kind === 'jump' && e.t >= c.t);
    const length = Math.max(.10, (jump?.t ?? c.t+.30)-c.t), grain = noise(at?.[0] > 0 ? 29 : 61);
    const grit = new Float32Array(Math.ceil(length*SR));
    let low = 0;
    for (let i=0; i<grit.length; i++) {
      const t=i/SR, progress=t/length;
      low += (1-Math.exp(-2*Math.PI*(930-760*progress)/SR))*(grain()-low);
      grit[i] = .35 * low * Math.min(1,t/.018,(length-t)/.035) * (.8+.2*Math.cos(t*39));
    }
    place(out, grit, c.t, t => { const p=blocking.who(c.who,t); return p && [p[0],p[1]-1.26,p[2]]; }, SCUFF, camera);
  }
  // 🛹 Wheels: urethane on the court from 'wheels' to the rider's 'wheels-off', a rumble as loud as the board is fast over the ground
  // (in a pipe air he goes straight up, so the wheels fall quiet in the air of their own accord).
  for (const c of sheet.cues.filter(c => c.kind === 'wheels')) {
    const end = sheet.cues.find(e => e.kind === 'wheels-off' && e.who === c.who && e.t > c.t)?.t ?? seconds;
    const length = Math.max(0, end - c.t), x = new Float32Array(Math.ceil(length * SR)), grain = noise(41);
    const speedAt = (t) => { const a = blocking.who(c.who, t), b = blocking.who(c.who, t + 0.05); return a && b ? Math.hypot(b[0] - a[0], b[2] - a[2]) / 0.05 : 0; };
    let low = 0, speed = 0;
    for (let i = 0; i < x.length; i++) {
      const t = i / SR;
      if (i % BLOCK === 0) speed += (speedAt(c.t + t) - speed) * 0.35;
      const v = Math.min(1, speed / 18), fc = 140 + 520 * v;
      low += (1 - Math.exp(-2 * Math.PI * fc / SR)) * (grain() - low);
      const joints = 1 + 0.5 * Math.max(0, Math.sin(t * (6 + 22 * v))) ** 24; // (the seams in the paving, faster as he goes)
      x[i] = low * v ** 1.4 * joints * Math.min(1, t / 0.05, (length - t) / 0.08);
    }
    place(out, toRms(x, 0.022), c.t, t => { const p = blocking.who(c.who, t); return p && [p[0], p[1] - 1.6, p[2]]; }, SCUFF, camera);
  }
  // 🪵 The pop: the tail slapped on the coping, and the board caught under the feet as the flip comes round.
  for (const c of sheet.cues.filter(c => c.kind === 'pop')) {
    const x = new Float32Array(Math.round(SR * 0.6)), rnd = noise(17);
    for (const [at, level, hz] of [[0, 1, 1900], [0.38, 0.7, 1500]]) {
      const click = new Float32Array(Math.round(SR * 0.08));
      for (let i = 0; i < click.length; i++) { const t = i / SR; click[i] = rnd() * Math.min(1, t / 0.0008) * Math.exp(-t / 0.012) + 0.6 * Math.sin(2 * Math.PI * 190 * t) * Math.exp(-t / 0.02); }
      biquad(click, 'bandpass', hz, 1.6);
      const start = Math.round(at * SR);
      for (let i = 0; i < click.length && start + i < x.length; i++) x[start + i] += click[i] * level;
    }
    place(out, toRms(x, 0.05), c.t, t => { const p = blocking.who(c.who, t); return p && [p[0], p[1] - 1.5, p[2]]; }, SPLASH, camera);
  }
  // 🌊 The sea, from a 'sea' cue on: a low wash rising and falling with the swell, in both ears, muffled when the camera is under.
  for (const c of sheet.cues.filter(c => c.kind === 'sea')) {
    const [L, R] = out, rl = noise(71), rr = noise(83);
    let ll = 0, lr = 0;
    for (let b = Math.round(c.t * SR); b < L.length; b += BLOCK) {
      const t = b / SR, under = blocking.water(t), a = 1 - Math.exp(-2 * Math.PI * (420 - 300 * under) / SR);
      for (let i = b; i < Math.min(L.length, b + BLOCK); i++) {
        const u = i / SR, swell = 0.55 + 0.45 * Math.sin(u * 0.9) * Math.sin(u * 0.37 + 2), g = 0.075 * swell * Math.min(1, (u - c.t) / 0.6);
        ll += a * (rl() - ll); lr += a * (rr() - lr);
        L[i] += ll * g; R[i] += lr * g;
      }
    }
  }
  // 🌊 A breaker: the swell rising, curling and spilling over the bowl, out of the sea round it.
  for (const c of sheet.cues.filter(c => c.kind === 'breaker')) {
    const n = Math.round(SR * 4.5), x = new Float32Array(n), rnd = noise(53);
    let lp = 0, hp = 0, prev = 0;
    for (let i = 0; i < n; i++) {
      const t = i / SR, swell = t < 1.1 ? (t / 1.1) ** 2 : Math.exp(-(t - 1.1) / 1.2), w = rnd();
      const fc = 300 + 2600 * swell; lp += (1 - Math.exp(-2 * Math.PI * fc / SR)) * (w - lp);
      hp = 0.9 * (hp + w - prev); prev = w;
      const fizz = t > 1.0 ? Math.exp(-(t - 1.0) / 1.6) * (0.7 + 0.3 * Math.sin(t * 23)) : 0;
      x[i] = lp * swell + 0.12 * hp * fizz;
    }
    place(out, toRms(x, 0.035), c.t, () => [0, 1, 0], { ref: 8, power: 0.5, level: 0.7 }, camera);
  }
  for (const c of sheet.cues.filter(c => c.kind === 'tap')) {
    const level = c.level ?? sheet.cues.find(e => e.kind === 'radio-level' && e.who === c.who && e.t >= c.t-.005 && e.t < c.t+.35)?.level ?? 0;
    const hz = c.button.startsWith('volume-') ? wristBlipHz(c.volume ?? 100*level) : c.button === 'radio' ? 523.25 : level ? 784 : 392;
    const click = new Float32Array(Math.round(.14 * SR));
    for (let i = 0; i < click.length; i++) {
      const t = i/SR, phase = 2*Math.PI*hz*t;
      click[i] = .22 * Math.min(1,t/.005) * Math.exp(-24*t) * (Math.sin(phase) + .22*Math.sin(2*phase));
    }
    place(out, click, c.t, t => blocking.wrist(c.who,t), RADIO, camera);
  }
  air(out, blocking);
  // Two low-pass stages darken the room as the lens sinks. Crossfade the surface
  // itself, so a head bob or a cut across the waterline never clicks.
  if (frames.some(f => f.water > 0)) {
    const first = [0, 0], second = [0, 0];
    let wet = 0;
    for (let b = 0; b < n; b += BLOCK) {
      const target = blocking.water(b / SR);
      for (let i = b; i < Math.min(n, b + BLOCK); i++) {
        wet += (target - wet) * 0.0006;
        const corner = 1800 - 1100 * wet + 160 * Math.sin(i / SR * 5);
        const k = 1 - Math.exp(-2 * Math.PI * corner / SR);
        for (let ch = 0; ch < 2; ch++) {
          const dry = out[ch][i];
          first[ch] += k * (dry - first[ch]);
          second[ch] += k * (first[ch] - second[ch]);
          out[ch][i] = dry * (1 - wet) + 0.7 * wet * second[ch];
        }
      }
    }
  }
  for (const cue of sheet.cues.filter(c => c.kind === 'rax-theme')) {
    // A short D–A–C–D ident. Each mallet strike rings into the next letter.
    for (const [beat, hz] of [[0, 293.665], [.32, 440], [.64, 523.251], [.98, 587.33]]) {
      const start = Math.round((cue.t + beat) * SR);
      for (let i = 0; i < 1.45 * SR && start + i < n; i++) {
        const t = i / SR, phase = 2 * Math.PI * hz * t;
        const note = .115 * (1 - Math.exp(-t * 175)) * Math.exp(-3.6 * t)
          * (Math.sin(phase) + .28 * Math.sin(2 * phase) + .22 * Math.sin(phase / 2));
        out[0][start + i] += note;
        out[1][start + i] += note * .92;
        if (start + i + 5100 < n) out[1][start + i + 5100] += note * .16;
      }
    }
  }
  // In and out with the picture's own fades: a breath in at the roll, out over the last second.
  for (let i = 0; i < n; i++) {
    const t = i / SR, k = Math.min(1, t / 0.3, (seconds - t) / 1.0);
    out[0][i] *= Math.max(0, k); out[1][i] *= Math.max(0, k);
  }
  const raw = `${base}.mix.f32`, inter = new Float32Array(n * 2);
  for (let i = 0; i < n; i++) { inter[2 * i] = out[0][i]; inter[2 * i + 1] = out[1][i]; }
  writeFileSync(raw, Buffer.from(inter.buffer));
  // Loudness for Shorts (−14 LUFS, −1.5 dBTP), measured first so the second pass is one gain.
  const rawIn = ['-f', 'f32le', '-ar', String(SR), '-ac', '2', '-i', raw];
  const probe = spawnSync(FFMPEG, ['-hide_banner', '-nostats', ...rawIn, '-af', 'loudnorm=I=-14:TP=-1.5:LRA=14:print_format=json', '-f', 'null', '-'], { encoding: 'utf8', maxBuffer: 1 << 24 });
  const m = JSON.parse(/\{[^{}]*"input_i"[^{}]*\}/.exec(probe.stderr || '')?.[0] || '{}');
  if (probe.status !== 0 || m.input_i == null || m.input_tp == null) throw Error('Could not measure take loudness');
  // A fixed gain preserves quiet passages. FFmpeg loudnorm silently switches to
  // dynamic mode if its target loudness would exceed its peak or range target.
  const gainDb = Math.min(-14 - Number(m.input_i), -1.5 - Number(m.input_tp));
  const norm = 'volume=' + (Number.isFinite(gainDb) ? gainDb : 0) + 'dB';
  const mixed = `${base}.mixed.mp4`;
  execFileSync(FFMPEG, ['-y', '-v', 'error', '-i', mp4, ...rawIn, '-map', '0:v', '-map', '1:a', '-c:v', 'copy', '-af', `${norm},aresample=48000`, '-c:a', 'aac', '-b:a', '256k', '-shortest', '-movflags', '+faststart', mixed]);
  rmSync(raw);
  execFileSync('mv', [mixed, mp4]);
  log(`sound → ${mp4} (${sheet.cues.length} cues${sheet.radio ? ', the radio' : ''})`);
  return mp4;
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const mp4 = process.argv[2];
  if (!mp4) { console.error('usage: sound.mjs <take.mp4>'); process.exit(2); }
  await mixTake(resolve(mp4));
}
