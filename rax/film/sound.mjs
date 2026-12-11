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
//   💥 cues: a splash where the director called one.
//   🌬️ air: a little all the time, and wind as the drone flies fast.
//
// A source is quieter with distance, softer with distance (the air takes the
// top first), left or right of the lens as it stands, and late by the time
// sound takes to cross the gap (so it bends in pitch as the drone dives past).
//
//   node rax/film/sound.mjs out/dive-1080x1920-….mp4     mix a take again
import { readFileSync, writeFileSync, existsSync, rmSync } from 'node:fs';
import { execFileSync, spawnSync } from 'node:child_process';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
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
  const [b0, b1, b2] = type === 'lowpass' ? [(1 - c) / 2, 1 - c, (1 - c) / 2] : [(1 + c) / 2, -(1 + c), (1 + c) / 2];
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

// 🎬 The blocking, asked for at any second: the camera's pose and each handle's [x, y, z, yaw], between frames.
function timeline(frames) {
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
    camera(t) { const [a, b, k] = find(t), c = mix(a.camera, b.camera, k); c[3] = yawMix(a.camera[3], b.camera[3], k); return c; },
    who(handle, t) {
      const [a, b, k] = find(t), p = a.at[handle], q = b.at[handle] || p;
      if (!p) return null;
      const r = mix(p, q, k); r[3] = yawMix(p[3], q[3], k); return r;
    },
  };
}
// Where a body's sounds come from: the mouth, and the wrist (as client.mjs's radioWrist places it).
const mouth = (p) => p && [p[0], p[1] - 0.08, p[2]];
const wrist = (p) => p && [p[0] + 0.28 * Math.cos((p[3] * Math.PI) / 180), p[1] - 0.55, p[2] - 0.28 * Math.sin((p[3] * Math.PI) / 180)];

// 📍 One source into the stereo mix: `signal` starts at `start` seconds on the take; `place(t)` says where it is.
function place(out, signal, start, where, { ref, power, level }, camera, gainAt = () => 1) {
  const [L, R] = out, n = L.length, rate = SR;
  let lp = 0, lpL = 0, lpR = 0;
  for (let b = 0; b < n; b += BLOCK) {
    const t = (b + BLOCK / 2) / rate, at = where(t);
    if (!at) continue;
    const c = camera(t), dx = at[0] - c[0], dy = at[1] - c[1], dz = at[2] - c[2];
    const d = Math.max(0.3, Math.hypot(dx, dy, dz));
    // Bearing against the lens: + is to the camera's left (the vocabulary's sides: "their left is +").
    const rel = ((Math.atan2(dx, dz) * 180) / Math.PI - c[3]) * (Math.PI / 180);
    const across = Math.sin(rel) * Math.min(1, Math.hypot(dx, dz) / d), rear = (1 - Math.cos(rel)) / 2;
    const pan = -0.75 * across, g = level * Math.min(1, (ref / d) ** power) * (1 - 0.25 * rear) * gainAt(t);
    const gl = g * Math.cos(((pan + 1) * Math.PI) / 4), gr = g * Math.sin(((pan + 1) * Math.PI) / 4);
    // Air takes the top first; behind the lens, a little more.
    const fc = (17000 / (1 + d / 14)) * (1 - 0.35 * rear), a = 1 - Math.exp((-2 * Math.PI * fc) / rate);
    const late = d / SOUND_SPEED;
    for (let i = b; i < Math.min(n, b + BLOCK); i++) {
      const s = (i / rate - start - late) * rate, j = Math.floor(s);
      if (j < 0 || j + 1 >= signal.length) continue;
      const v = signal[j] + (signal[j + 1] - signal[j]) * (s - j);
      lp += a * (v - lp);
      lpL += 0.5 * (lp * gl - lpL); lpR += 0.5 * (lp * gr - lpR); // (a short slew, so a gain step never clicks)
      L[i] += lpL; R[i] += lpR;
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

// 🌬️ Air: a whisper all the time, and wind with the drone's speed.
function air(out, camera, seconds) {
  const [L, R] = out, n = L.length, rl = noise(11), rr = noise(23);
  let ll = 0, lr = 0, speed = 0, prev = camera(0);
  const a = 1 - Math.exp((-2 * Math.PI * 520) / SR);
  for (let b = 0; b < n; b += BLOCK) {
    const t = b / SR, c = camera(t), v = Math.hypot(c[0] - prev[0], c[1] - prev[1], c[2] - prev[2]) / (BLOCK / SR);
    prev = c;
    speed += (Math.min(60, v) - speed) * 0.02; // (about a fifth of a second to follow)
    const wind = Math.min(1, Math.max(0, (speed - 4) / 22)) ** 1.3;
    const g = 0.006 + 0.32 * wind;
    for (let i = b; i < Math.min(n, b + BLOCK); i++) {
      const gust = 1 + 0.35 * Math.sin((i / SR) * 2.3) * Math.sin((i / SR) * 0.7 + 1);
      ll += a * (rl() - ll); lr += a * (rr() - lr);
      L[i] += ll * g * gust * 3; R[i] += lr * g * gust * 3;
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
    place(out, voice, c.t, (t) => mouth(blocking.who(c.who, t)), VOICE, camera);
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
    place(out, radio, slowed ? 0 : -offset, (t) => wrist(blocking.who(sheet.radio.who, t)), RADIO, camera, (t) => 1 - 0.5 * talk(t));
    log(`radio: ${(radio.length / SR).toFixed(1)} s off the station, from @${sheet.radio.who}'s wrist (${offset.toFixed(2)} s in at the roll${offset < 0 ? ': it starts late' : ''})`);
  }
  // 😱 A scream: rax's own (scream.mp3), from the mouth, sliding down in pitch as the fall goes on
  // (as sfx.mjs bends it), cut off at that body's next splash.
  for (const c of sheet.cues.filter((c) => c.kind === 'scream')) {
    const end = sheet.cues.find((e) => e.kind === 'splash' && e.who === c.who && e.t > c.t)?.t ?? c.t + 3.5;
    const raw = toRms(decode(SCREAM), 0.14), n = Math.round((end - c.t) * SR), out1 = new Float32Array(n);
    let at = 0;
    for (let i = 0; i < n && at + 1 < raw.length; i++) {
      const k = i / n, j = Math.floor(at);
      out1[i] = (raw[j] + (raw[j + 1] - raw[j]) * (at - j)) * Math.min(1, (n - i) / (0.04 * SR));
      at += (1.1 - 0.25 * k) * clock(c.t + i / SR); // (a little high at the edge, lower as the water comes up; slowed with the room)
    }
    place(out, out1, c.t, (t) => mouth(blocking.who(c.who, t)), VOICE, camera);
  }
  // 💥 Cues.
  for (const c of sheet.cues.filter((c) => c.kind === 'splash')) {
    const at = blocking.who(c.who, c.t);
    if (at) place(out, splash(), c.t, () => [at[0], at[1] - 1.2, at[2]], SPLASH, camera);
  }
  air(out, camera, seconds);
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
  const norm = m.input_i ? `loudnorm=I=-14:TP=-1.5:LRA=14:measured_I=${m.input_i}:measured_TP=${m.input_tp}:measured_LRA=${m.input_lra}:measured_thresh=${m.input_thresh}:offset=${m.target_offset}:linear=true` : 'loudnorm=I=-14:TP=-1.5:LRA=14';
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
