import { readFileSync } from 'node:fs';
import { WaterSynth, clockBeep } from '../../../rax/water-sfx.mjs';
import { bodyOf, strike, pulse } from '../../../rax/smash-sfx.mjs';
import { execFileSync } from 'node:child_process';
import { obbyScore } from '../../../rax/stone-glyphs.mjs';
import { ObbySpeakers, coneLevels } from '../../../rax/obby-speakers.mjs';
import { called } from './calls.mjs';
import { rocketPulse } from '../../../rax/rocket-wave.mjs';
// rax's sounds, rendered to samples for a Roblox title, which cannot make a
// sound from nothing. Each is built as rax/sfx.mjs builds it in the browser:
// `noise` is white noise through a low-pass that sweeps down, `voice` is one
// oscillator that slides. The numbers are sfx.mjs's own.
//
//   shot      the SMG's round (sfx.mjs shot, with `arp`): the crack, and under
//             it a report. rax makes its report with a physical model
//             (smash-sfx.mjs); the report here is a plain stand-in for it.
//   ricochet  a round off a surface: a hat tick and a high sine ping, and the thing itself by rax's own
//             smash-sfx.mjs (a steel slug on a concrete plate). rax draws the ping's pitch anew each
//             time; here it is rendered at five pitches (ricochet, ricochet0 … ricochet3)
//   pickup    two rising notes
//   wheel, bearing, deck, park, scuff, clack, pop   a skateboard (skate-sfx.mjs)
//   matLoad*, matRebound*   the trampoline's cloth going down and springing back (sfx.mjs)
//   stone0 … stone23   a stone of the bowl struck by a foot (sfx.mjs stone): one for each step of
//             stone-song.mjs, so none is bent and each dies away in its own time
//   bell*     the five bells on the rail (sfx.mjs windBell): struck by the wind, and by a hand
//   waveDing*, hitDing*, releaseDing, clockBeep*   rax's other bells (sfx.mjs, water-sfx.mjs)
//   obby*     the obby's stone and pads (sfx.mjs obby, padStrike, obbyTones): see `obby` below
//   obbySing*, obbyVowel*, obbyHarm*   the obby's sung words, held vowels and harmony (obby-speakers.mjs): see `obbyVoice` below
//   flap1 … flap4, flutter, flutterPush, obbyPrize   the butterfly-wing bag (sfx.mjs flap, flutter, obby 'prize'): see `wings` below
//   raxball*  Raxball's stone and ball (sfx.mjs soccer): see `raxball` below
//   rox*      Rocket Fight's launcher, burst, count and win (sfx.mjs rocketLaunch, rocketBlast; client.mjs): see `rox` below
//   vox-*     the trick announcer's sung lines, Pruttivox (trick-calls.mjs, ball-calls.mjs): made by calls.mjs, and read here as it left them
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
  sawtooth: p => 2 * (p % 1) - 1,
};
// (`sweep`: the seconds the slide takes, the whole note unless said; the pitch then stays. `hold`: until
// this many seconds in the note stands at its full level, and dies away from there. sfx.mjs voice.)
function voice(out, frequency, duration, { volume = 0.04, type = 'triangle', at = 0, slide = 0, sweep = duration, attack = 0.008, hold = 0 } = {}) {
  const n = Math.round(duration * RATE), start = Math.round(at * RATE), peak = volume * MASTER;
  const fall = hold ? Math.max(hold, attack) : attack;
  let phase = 0;
  for (let i = 0; i < n; i++) {
    const t = i / RATE, f = slide ? frequency * slide ** (Math.min(t, sweep) / sweep) : frequency;
    phase += f / RATE;
    const gain = t < attack ? 0.0001 * (peak / 0.0001) ** (t / attack) : t < fall ? peak : peak * (0.0001 / peak) ** ((t - fall) / (duration - fall));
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

// 🦋 The obby's sounds (rax/sfx.mjs:3078 obby, 3063 padStrike, 3537 obbyTones), as rax makes them while its sung
// bank (sounds/imab-pop.mp3) is not loaded: the struck note, never the voice. A pad's note is its place in the
// hook (stone-glyphs.mjs:100), six pitches in all, so each is rendered once for a pitch and named by its MIDI
// note. Every part is at a level of 1, and the title plays it at rax's level for the strength and the impact.
//
//   obbyPress        the stone pressed: falling noise and a low sine (sfx.mjs:3083)
//   obbyRise<midi>   a pad coming up: a tick of noise and its note, 0.18 s (sfx.mjs:3098)
//   obbyNote<midi>   a landing's note, 0.33 s, and the partial just over its octave (sfx.mjs:3099)
//   obbySummit       the same on the last pad, held 0.9 s, over a sine a fourth below (sfx.mjs:3089)
//   obbyCrown        that sine a fourth below by itself, for a summit whose word is sung (sfx.mjs:3089, 3094)
//   obbyTap0 … 2     the shoe: 36 ms of noise, for an impact weight of 0.34, 0.67 and 1 (sfx.mjs:3072)
//   obbyBody<midi>   the plate flexing: a sine from 0.68 of the note, falling (sfx.mjs:3073)
//   obbyRing<midi>   the rim ringing: three sines at 2, 3.76 and 6.23 of the note (sfx.mjs:3074)
//   obbyHoldSine, obbyHoldTri   the tone of a pad stood on (sfx.mjs:3537), a loop of whole cycles at 262.5 Hz,
//                    which the title plays quicker or slower to the pad's own pitch
export function obby() {
  const out = {}, hzOf = midi => 440 * 2 ** ((midi - 69) / 12);
  const press = out.obbyPress = blank(0.3);
  noise(press, 0.29, { volume: 0.093, from: 1250, to: 155, seed: 131 });
  voice(press, 112, 0.26, { volume: 0.14, type: 'sine', slide: 0.42 });
  for (const midi of [...new Set(obbyScore().melody)].sort((a, b) => a - b)) {
    const hz = hzOf(midi);
    const rise = out['obbyRise' + midi] = blank(0.2);
    noise(rise, 0.065, { volume: 0.018 / 0.042, from: 1200, to: 230, seed: 137 });
    voice(rise, hz, 0.18, { volume: 1, type: 'sine', attack: 0.004 });
    const note = out['obbyNote' + midi] = blank(0.35);
    voice(note, hz, 0.33, { volume: 1, type: 'sine', attack: 0.004 });
    voice(note, hz * 2.01, 0.23, { volume: 0.043 / 0.123, type: 'sine', attack: 0.002 });
    const body = out['obbyBody' + midi] = blank(0.17);
    voice(body, hz * 0.68, 0.154, { volume: 1, type: 'sine', attack: 0.001, slide: 0.52, sweep: 0.056 });
    const ring = out['obbyRing' + midi] = blank(0.74);
    for (const [ratio, tail, level] of [[2, 0.72, 0.086], [3.76, 0.47, 0.063], [6.23, 0.24, 0.043]])
      voice(ring, hz * ratio, tail, { volume: level / 0.086, type: 'sine', attack: 0.001, hold: 0.009 });
  }
  // (The summit is the hook's last note. Its fourth below is at 0.064 of the strength, and the note at 0.123 of it times the pads' own gain, 0.82: sfx.mjs:24.)
  const top = hzOf(obbyScore().melody.at(-1)), summit = out.obbySummit = blank(1.2);
  voice(summit, top, 0.9, { volume: 1, type: 'sine', attack: 0.004 });
  voice(summit, top * 2.01, 0.23, { volume: 0.043 / 0.123, type: 'sine', attack: 0.002 });
  voice(summit, top * 0.75, 1.1, { volume: 0.064 / (0.123 * 0.82), type: 'sine', at: 0.075 });
  const crown = out.obbyCrown = blank(1.2);
  voice(crown, top * 0.75, 1.1, { volume: 1, type: 'sine', at: 0.075 });
  [0.34, 0.67, 1].forEach((weight, i) => {
    const tap = out['obbyTap' + i] = blank(0.04);
    noise(tap, 0.036, { volume: 1, from: 1900 + 4100 * weight, to: 560, seed: 139 + i });
  });
  for (const [name, type] of [['obbyHoldSine', 'sine'], ['obbyHoldTri', 'triangle']]) {
    const loop = out[name] = new Float32Array(168 * 263);
    for (let i = 0; i < loop.length; i++) loop[i] = MASTER * WAVES[type](i / 168);
  }
  return out;
}

// 🎹 The walkway's piano and the pad that voices it (rax/walkway-piano.mjs, pieces/midi-pad.mjs). rax plays the
// piano with AC's General MIDI samples, fetched for the room's voice; until a voice's samples arrive a note is
// AC's plain tone (lib/gm.mjs playLoadingTone): one turn of a sine with its second and third partials at 0.3 and
// 0.1, over 1.4, looped at the note's pitch, up in 3 ms, down to 0.12 of its level in 0.3 s and held there.
// Only that tone is here: no sampled voice is.
//
//   pianoTone        the tone's wave with rax's master: whole turns at 262.5 Hz for a second, so it loops as it
//                    is. The title plays it quicker or slower to the key's pitch and shapes it (PIANO_TONE)
//   padTick1 … 9     a key of the pad pressed: the ring's note for its digit, 35 ms (sfx.mjs ringMove; midi-pad.mjs
//                    tick). A 0 and a `-` are eyeClick, which is ringMove(0); a `+` is padTick1
//   ringOpen, ringBack   the eye going in to a screen and coming out of it (sfx.mjs ringOpen, ringBack; client.mjs pressLock)
//
// PIANO_TONE: the loop's pitch; the envelope (lib/gm.mjs:393); the most the wave reaches, for a level of 1; the gain
// a sampled note is played through (sfx.mjs sampleOutput, 0.35) and the bridge's own volume (notepat-gm-bridge.mjs, 0.65).
const toneWave = p => (Math.sin(p) + 0.3 * Math.sin(2 * p) + 0.1 * Math.sin(3 * p)) / 1.4;
export const PIANO_TONE = { hz: 262.5, attack: 0.003, decay: 0.3, sustain: 0.12, gain: 0.35, volume: 0.65,
  peak: Math.max(...Array.from({ length: 168 }, (_, i) => Math.abs(toneWave(2 * Math.PI * i / 168)))) };
export function piano() {
  const out = {};
  const tone = out.pianoTone = new Float32Array(168 * 263);
  for (let i = 0; i < tone.length; i++) tone[i] = MASTER * toneWave(2 * Math.PI * i / 168);
  for (let digit = 1; digit <= 9; digit++) {
    const tick = out['padTick' + digit] = blank(0.04);
    voice(tick, note(digit), 0.035, { volume: 0.012, type: 'sine' });
  }
  const open = out.ringOpen = blank(0.18);
  voice(open, note(0), 0.08, { volume: 0.03 });
  voice(open, note(2), 0.12, { volume: 0.03, at: 0.05 });
  const back = out.ringBack = blank(0.09);
  voice(back, note(3), 0.08, { volume: 0.025, slide: 0.7 });
  return out;
}

// 😱 The voice of a body that falls, and of one the sea has (rax/sfx.mjs:1275 fallScream, 1050 seaHum). rax holds
// each as a live voice and bends it as the body goes, so each is a loop of whole cycles at one pitch and a level of
// 1 (with rax's master), and the title (client/Scream.luau) plays it quicker or slower and sets its level, as
// obbyHold* is played.
//
//   scream    one sine (sfx.mjs:1287), at 441 Hz: a second of 441 whole turns
//   humTone   the hum's three sines at 1, 2 and 3 times its note, at levels of 1, 0.34 and 0.14 (sfx.mjs:1063),
//             at 110 Hz, where the hum comes to rest: a second of 110 whole turns
//   humAir    the breath under the hum: white noise through a band at 460 Hz, Q 0.78 (sfx.mjs:1073), its last
//             0.12 s crossed into its first. Played quicker, its band is higher, as rax moves the band
export function scream() {
  const out = {};
  const cry = out.scream = new Float32Array(RATE);
  for (let i = 0; i < cry.length; i++) cry[i] = MASTER * Math.sin(2 * Math.PI * 441 * i / RATE);
  const tone = out.humTone = new Float32Array(RATE);
  for (let i = 0; i < tone.length; i++) {
    const p = 2 * Math.PI * 110 * i / RATE;
    tone[i] = MASTER * (Math.sin(p) + 0.34 * Math.sin(2 * p) + 0.14 * Math.sin(3 * p));
  }
  const raw = blank(2.12), next = white(151), cross = Math.round(0.12 * RATE);
  const w = 2 * Math.PI * 460 / RATE, alpha = Math.sin(w) / (2 * 0.78), a0 = 1 + alpha;
  let x1 = 0, x2 = 0, y1 = 0, y2 = 0;
  for (let i = 0; i < raw.length; i++) {
    const x = next(), y = (alpha * x - alpha * x2 + 2 * Math.cos(w) * y1 - (1 - alpha) * y2) / a0;
    x2 = x1; x1 = x; y2 = y1; y1 = y; raw[i] = MASTER * y;
  }
  const air = out.humAir = raw.slice(0, raw.length - cross);
  for (let i = 0; i < cross; i++) air[i] = raw[i] * (i / cross) + raw[raw.length - cross + i] * (1 - i / cross);
  return out;
}

// 🎤 The obby's sung bank (rax/sounds/imab-pop.mp3: twenty seconds, a second to a syllable), cut as rax cuts it
// when a run begins (rax/obby-speakers.mjs:129 note, :383 play). rax's own singer is run here as it is, on a
// stand-in for the browser's audio, so every cut is its own: the word's end (:155), where the vowel is held
// (:115 heldLoop, :63 vowelLoop, :104 sungPeriod) and the two backing parts and the thin octave over them (:26
// vowelWave, :144-153), made from the vowel kept at the end of each second.
//
//   obbySing0 … 19    a pad's word, from the start of its second to the word's end (0.45 to 0.94 s): what a
//                     landing plays. rax's one playhead circles inside it and goes on to the last consonant
//                     at the lift; a title cannot loop a part of a sound to the sample, so the part is apart:
//   obbyVowel0 … 19   the held vowel: rax's own loop (one to four turns of the note), laid end to end for a
//                     second, so it loops as it is. Played at `speed`, it is at the pad's own pitch (:158)
//   obbyHarm0 … 19    the harmony: one turn of the chord's common fundamental (:144), laid end to end for a
//                     second. Played at `harmonySpeed` (:158)
//
// Each is at rax's level of 1 with its master, as every sample here. `keys` are each pad's times and speeds,
// and `levels` how far its speaker's cone is out, sixty times a second of its word (:187 coneLevels), which
// obby.mjs writes into shared/ObbyCourse.luau.
let sung;
export function obbyVoice() {
  if (sung) return sung;
  sung = { sounds: {}, keys: [], levels: [] };
  try {
    const raw = execFileSync('ffmpeg', ['-v', 'error', '-i', new URL('../../../rax/sounds/imab-pop.mp3', import.meta.url).pathname, '-f', 'f32le', '-ac', '1', '-ar', String(RATE), '-'], { maxBuffer: 1 << 26 });
    const all = new Float32Array(raw.buffer.slice(raw.byteOffset, raw.byteOffset + Math.floor(raw.length / 4) * 4));
    const count = obbyScore().marks.length;
    if (Math.abs(all.length / RATE - count) > 0.05) throw Error('the bank is not a second a syllable'); // (obby-speakers.mjs:252)
    const param = () => ({ value: 0, cancelScheduledValues() {}, setValueAtTime() {}, setTargetAtTime() {} });
    const node = () => ({ connect: to => to, disconnect() {} });
    const audio = {
      currentTime: 0, sampleRate: RATE, createGain: () => ({ ...node(), gain: param() }),
      createBiquadFilter: () => ({ ...node(), frequency: param(), Q: param() }),
      createBuffer(channels, length, sampleRate) {
        const pcm = new Float32Array(length);
        return { sampleRate, duration: length / sampleRate, getChannelData: () => pcm };
      },
      createBufferSource: () => ({ ...node(), playbackRate: param(), start() {}, stop() {} }),
    };
    const singer = new ObbySpeakers({ audio, ready: true, speakerTime: () => 0, positionedOutput: () => ({ ...node(), positionX: param(), positionY: param(), positionZ: param() }) }, 1);
    singer.bank = { duration: all.length / RATE, sampleRate: RATE, numberOfChannels: 1, getChannelData: () => all };
    const cone = coneLevels(singer.bank);
    const laid = (turn, out = new Float32Array(Math.ceil(RATE / turn.length) * turn.length)) => {
      for (let i = 0; i < out.length; i++) out[i] = MASTER * turn[i % turn.length];
      return out;
    };
    for (let i = 0; i < count; i++) {
      singer.play(i + 1, { x: 0, y: 0, z: 0 }, 1);
      const key = singer.notes[i], word = key.buffer.getChannelData(0);
      const from = Math.round(key.loopStart * RATE), to = Math.round(key.loopEnd * RATE);
      sung.sounds['obbySing' + i] = word.slice(0, Math.round(key.end * RATE)).map(v => v * MASTER);
      sung.sounds['obbyVowel' + i] = laid(word.subarray(from, to));
      sung.sounds['obbyHarm' + i] = laid(key.harmony.getChannelData(0));
      sung.keys.push({ end: key.end, loopStart: key.loopStart, loopEnd: key.loopEnd, speed: key.speed, harmonySpeed: key.harmonySpeed, level: key.level });
      sung.levels.push(Array.from(cone.subarray(i * 60, (i + 1) * 60)));
    }
  } catch { sung = { sounds: {}, keys: [], levels: [] }; }
  return sung;
}
export const obbySing = () => obbyVoice().sounds;

// 🦋 The butterfly-wing bag (rax/wings.mjs; client/Wings.luau plays them).
//   flap1 … flap4   a flap of the wings: a soft whoosh down through the air and a low push under it, each flap
//                   of a run a little lower and softer, the fourth and fifth alike (sfx.mjs:2462 flap)
//   flutter, flutterPush   fluttering: soft noise through a band at 900 Hz (Q 1.2), its loudness beaten at 17 Hz
//                   by 0.009 (sfx.mjs:2468 flutter). rax's level under the beat goes from 0.012 to 0.032 with the
//                   flutter's push; these are the two ends, each a loop of nine whole beats, and the title fades
//                   from the one to the other
//   obbyPrize       the stone spitting the bag: a puff opening upward and two sines climbing (sfx.mjs:3079 obby 'prize')
export function wings() {
  const out = {};
  for (let k = 0; k < 4; k++) {
    const flap = out['flap' + (k + 1)] = blank(0.23);
    noise(flap, 0.22, { volume: 0.026 - k * 0.004, from: 1500 - k * 150, to: 260, seed: 173 + k });
    voice(flap, 150 - k * 12, 0.16, { type: 'sine', slide: 0.6, volume: 0.022 - k * 0.003 });
  }
  for (const [name, level, seed] of [['flutter', 0.012, 179], ['flutterPush', 0.032, 181]]) {
    const n = Math.round(9 / 17 * RATE), loop = out[name] = new Float32Array(n), next = white(seed), raw = Float32Array.from({ length: n }, next);
    const w = 2 * Math.PI * 900 / RATE, alpha = Math.sin(w) / (2 * 1.2), a0 = 1 + alpha, a1 = -2 * Math.cos(w) / a0, a2 = (1 - alpha) / a0, b0 = alpha / a0;
    let x1 = 0, x2 = 0, y1 = 0, y2 = 0;
    // (Twice round the noise: the first turn only fills the filter, so the loop's end runs into its start.)
    for (let i = 0; i < 2 * n; i++) {
      const x = raw[i % n], y = b0 * x - b0 * x2 - a1 * y1 - a2 * y2;
      x2 = x1; x1 = x; y2 = y1; y1 = y;
      if (i >= n) loop[i - n] = y * (level + 0.009 * Math.sin(2 * Math.PI * 17 * (i - n) / RATE)) * MASTER;
    }
  }
  const prize = out.obbyPrize = blank(0.53);
  noise(prize, 0.12, { volume: 0.084, from: 480, to: 3100, seed: 191 });
  voice(prize, 215, 0.21, { type: 'sine', volume: 0.15, slide: 3.64, sweep: 0.105 });
  voice(prize, 1046, 0.44, { type: 'sine', volume: 0.066, slide: 1.5, sweep: 0.15, at: 0.085 });
  return out;
}

export function sounds() {
  const shot = blank(0.2);
  noise(shot, 0.07, { volume: 0.065, from: 2700, to: 480, seed: 7 });
  noise(shot, 0.12, { volume: 0.09, from: 1400, to: 160, seed: 11 }); // (the report: a stand-in)
  voice(shot, 120, 0.09, { volume: 0.06, type: 'sine', slide: 0.45 });
  // A round off a surface (sfx.mjs ricochet, with a place): the tick, the ping at 1550 Hz and up to 400 more,
  // and the blow itself as smash-sfx.mjs makes it and sfx.mjs plays it (SmashSfx.hit: four modes at
  // most, its master a tenth): a steel slug of 9 mm on a concrete plate at 32 m/s. Each mode is a sine that
  // dies by its own time and is cut at six of them; the click is noise as long as the touch (2 ms at the
  // least), with nothing under a quarter of the touch's own pitch.
  const blow = strike({ body: bodyOf({ material: 'steel', shape: 'block', size: [0.009, 0.009, 0.016], seed: 3 }),
    struck: bodyOf({ material: 'concrete', shape: 'plate', size: [0.6, 0.6, 0.05], thick: 0.05, seed: 5 }), on: 'concrete', speed: 32 });
  const ricochets = {};
  for (const [name, more, seed] of [['ricochet', 200, 3], ['ricochet0', 0, 53], ['ricochet1', 100, 59], ['ricochet2', 300, 71], ['ricochet3', 400, 73]]) {
    const out = blank(0.08), master = 0.1 * MASTER;
    noise(out, 0.03, { volume: 0.018, from: 9000, to: 5000, seed });
    voice(out, 1550 + more, 0.05, { volume: 0.012, type: 'sine' });
    for (const m of blow.modes.slice(0, 4)) {
      if (m.level < 0.004 || m.f > RATE * 0.45) break;
      const n = Math.min(out.length, Math.round(Math.min(2.5, 6 * m.tau) * RATE));
      for (let i = 0; i < n; i++) out[i] += Math.sin(2 * Math.PI * m.f * i / RATE) * m.level * master * Math.exp(-i / RATE / m.tau);
    }
    if (blow.click.level > 0.004) {
      const lasts = Math.max(0.002, blow.click.seconds), next = white(seed + 1), peak = blow.click.level * master;
      const w = 2 * Math.PI * Math.min(9000, 0.25 / blow.touch) / RATE, alpha = Math.sin(w) / (2 * 10 ** (1 / 20)), cos = Math.cos(w), a0 = 1 + alpha;
      let x1 = 0, x2 = 0, y1 = 0, y2 = 0;
      for (let i = 0; i < Math.round((lasts + 0.01) * RATE); i++) {
        const x = next(), y = ((1 + cos) / 2 * (x + x2) - (1 + cos) * x1 + 2 * cos * y1 - (1 - alpha) * y2) / a0;
        x2 = x1; x1 = x; y2 = y1; y1 = y;
        out[i] += y * peak * (1e-4 / peak) ** Math.min(1, i / RATE / lasts);
      }
    }
    ricochets[name] = out;
  }
  const pickup = blank(0.18);
  voice(pickup, note(4), 0.07, { volume: 0.03 });
  voice(pickup, note(7), 0.1, { volume: 0.03, at: 0.05 });
  // A soft mallet on stone (sfx.mjs stone): the note, its octave and the fifth over that, each dying sooner.
  // One for each of the 24 steps (stone-song.mjs stoneMidi), each at a level of 1: a title plays a stone's
  // own sample as it is, at the level of the strike.
  const stones = {};
  for (let step = 0; step < 24; step++) {
    const hz = 440 * 2 ** ((31 + 12 * Math.floor(step / 5) + SCALE[step % 5] - 69) / 12), high = step / 23;
    const low = Math.max(0, Math.min(1, (180 - hz) / 125));
    const out = blank(1.95 - 0.65 * high + 0.02);
    voice(out, hz, 1.95 - 0.65 * high, { volume: 1 - 0.29 * low, type: 'sine', attack: 0.012 });
    voice(out, hz * 2, 0.95 - 0.34 * high, { volume: 0.28 + 0.55 * low, type: 'sine', attack: 0.007 });
    voice(out, hz * 3, 0.48 - 0.21 * high, { volume: 0.115 + 0.31 * low, type: 'sine', attack: 0.004 });
    stones['stone' + step] = out;
  }
  // 🎐 The five bells on the rail (sfx.mjs windBell), G A B D E, each at a level of 1. Struck by the wind
  // (bell0 … bell4): a slowly beating pair under the short, inharmonic attack of the rim. Rung by a hand
  // it is shorter, and its rim is brighter the harder it is struck, so the pair (bellHand*) and the rim
  // (bellRim*) are apart, for a title to set the rim's level; and a hand can ring the octave under or
  // over (bell-grip.mjs), which are rendered too (Low, High), so none is bent.
  const bells = {};
  for (let n = 0; n < 5; n++) {
    const hz = note(n), wind = blank(3.27);
    voice(wind, hz, 3.25, { type: 'sine', volume: 1, attack: 0.006 });
    voice(wind, hz * 1.003, 2.1, { type: 'sine', volume: 0.37, attack: 0.008 });
    voice(wind, hz * 2.71, 0.66, { type: 'sine', volume: 0.24, attack: 0.003 });
    bells['bell' + n] = wind;
    for (const [octave, name] of [[-1, 'Low'], [0, ''], [1, 'High']]) {
      const pair = blank(2.42), rim = blank(0.52), at = note(n + 5 * octave);
      voice(pair, at, 2.4, { type: 'sine', volume: 1, attack: 0.006 });
      voice(pair, at * 1.003, 1.6, { type: 'sine', volume: 0.37, attack: 0.008 });
      voice(rim, at * 2.71, 0.5, { type: 'sine', volume: 1, attack: 0.003 });
      bells['bellHand' + name + n] = pair;
      bells['bellRim' + name + n] = rim;
    }
  }
  // 🔔 rax's other bells.
  // A wave of a game begun, or a room of the zombies cleared (sfx.mjs waveDing): lower each wave. (The first four.)
  for (let count = 0; count < 4; count++) {
    const out = blank(0.25), pitch = note(3 - count);
    voice(out, pitch, 0.23, { type: 'sine', volume: 0.075 });
    voice(out, pitch * 2, 0.08, { type: 'sine', volume: 0.025 });
    bells['waveDing' + count] = out;
  }
  // A hit of one's own landing (sfx.mjs hitDing, dingNotes): lower the more it took: under 25, 50, 75, and over.
  [587, 494, 415, 349].forEach((f, i) => {
    const out = blank(0.2);
    voice(out, f, 0.18, { type: 'sine', volume: 0.06 });
    voice(out, f * 2, 0.18 * 0.45, { type: 'triangle', volume: 0.014 });
    bells['hitDing' + i] = out;
  });
  // News of a release (sfx.mjs releaseDing): one strike with a bright attack.
  bells.releaseDing = blank(0.7);
  voice(bells.releaseDing, 880, 0.68, { type: 'sine', volume: 0.055, attack: 0.003 });
  voice(bells.releaseDing, 2222, 0.23, { type: 'sine', volume: 0.016, attack: 0.002 });
  // The pool clock's speaker (water-sfx.mjs clockBeep, run here as it is, at 24 kHz): a second, every
  // fifth second, each of the last five (two beeps), and the last of all (three).
  for (const [name, left] of [['clockBeep', 7], ['clockBeepFifth', 10], ['clockBeepLast', 3], ['clockBeepEnd', 1]]) {
    const raw = clockBeep(left), out = blank(raw.length / 24000);
    for (let i = 0; i < out.length; i++) {
      const at = i * 24000 / RATE, k = Math.floor(at);
      out[i] = (raw[k] || 0) + ((raw[k + 1] || 0) - (raw[k] || 0)) * (at - k);
    }
    bells[name] = out;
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
    voice(out, 138 + 68 * hit, 0.25 + 0.04 * hit, { type: 'triangle', volume: 0.04 + 0.042 * hit, slide: 0.49 - 0.24 * hit, attack: 0.008 - 0.005 * hit, sweep: 0.16, hold: 0.065 });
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
  voice(heads.reelTick, 1350, 0.026, { volume: 0.012, slide: 780 / 1350, attack: 0.002 });
  heads.headsWin = blank(0.5);
  [659, 831, 988, 1319].forEach((f, i) => voice(heads.headsWin, f, 0.21, { volume: 0.04, type: 'sine', at: i * 0.085 }));
  heads.bitewarn = blank(0.12);
  voice(heads.bitewarn, 420, 0.11, { volume: 0.085, slide: 1.8 });
  heads.headbump = blank(0.06);
  voice(heads.headbump, 420, 0.05, { volume: 0.12, type: 'square', slide: 160 / 420 });
  heads.headpop = blank(0.28);
  voice(heads.headpop, 220, 0.22, { volume: 0.026, type: 'sine', slide: 0.5 });
  voice(heads.headpop, 250, 0.17, { volume: 0.012, type: 'sine', slide: 330 / 250, at: 0.085 });
  // 🌊 Midlife (sfx.mjs vitals 'flatline': the monitor's note held for a beat, then tumbling down; midlifeChime: two
  // little bubbles just before the ring closes, each scooping up in its first 65 and 75 ms).
  const flatline = blank(0.75);
  voice(flatline, 440, 0.34, { volume: 0.016, type: 'sine', attack: 0.028, hold: 0.18 });
  voice(flatline, 330, 0.32, { volume: 0.018, type: 'sine', attack: 0.032, at: 0.15 });
  voice(flatline, 220, 0.47, { volume: 0.021, type: 'sine', attack: 0.038, at: 0.26, slide: 0.94 });
  const ringWarn = blank(0.62);
  voice(ringWarn, 392, 0.28, { volume: 0.025, type: 'sine', attack: 0.024, slide: 1.26, sweep: 0.065 });
  voice(ringWarn, 554, 0.46, { volume: 0.021, type: 'sine', attack: 0.032, at: 0.14, slide: 1.19, sweep: 0.075 });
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
  // 🔒 The safety's click (sfx.mjs:2804 safetyClick): a hat of noise falling from 3100 Hz to 950.
  const safetyClick = blank(0.02);
  noise(safetyClick, 0.016, { volume: 0.065, from: 3100, to: 950, seed: 83 });
  // A spent gun thrown (sfx.mjs:2898 toss): a quarter second of rising air and a tone sliding up from 300 Hz.
  const toss = blank(0.26);
  noise(toss, 0.25, { volume: 0.025, from: 400, to: 2400, seed: 89 });
  voice(toss, 300, 0.2, { slide: 1.6, volume: 0.015 });
  // 💥 It goes off (sfx.mjs:2514 blast): falling noise, and the shock itself as smash-sfx.mjs makes it
  // (pulse: 0.4 kg heard from 8 m, nothing under 65 Hz, its master a tenth).
  const blast = blank(0.36);
  noise(blast, 0.35, { volume: 0.05, from: 2400, to: 120, seed: 97 });
  {
    const p = pulse(0.4, 8, RATE).samples, w = 2 * Math.PI * 65 / RATE, alpha = Math.sin(w) / (2 * Math.SQRT1_2), cos = Math.cos(w), a0 = 1 + alpha;
    let x1 = 0, x2 = 0, y1 = 0, y2 = 0;
    for (let i = 0; i < Math.min(blast.length, p.length + Math.round(0.05 * RATE)); i++) {
      const x = p[i] || 0, y = ((1 + cos) / 2 * (x + x2) - (1 + cos) * x1 + 2 * cos * y1 - (1 - alpha) * y2) / a0;
      x2 = x1; x1 = x; y2 = y1; y1 = y;
      blast[i] += y * 0.1 * MASTER;
    }
  }
  // The shooter's ding (sfx.mjs hitDing, dingNotes): a sine and a thin triangle an octave over it; a kill is two, falling.
  const killDing = blank(0.31);
  for (const [hz, at, lasts] of [[330, 0, 0.14], [247, 0.075, 0.22]]) {
    voice(killDing, hz, lasts, { volume: 0.06, type: 'sine', at });
    voice(killDing, hz * 2, lasts * 0.45, { volume: 0.014, type: 'triangle', at });
  }
  // A body ended by a round, heard by the whole room, and the note over it when the round met the head
  // (sfx.mjs frag, headshot: their own numbers).
  const frag = blank(0.3);
  voice(frag, 165, 0.27, { type: 'sine', volume: 0.021, attack: 0.024, slide: 2 / 3, sweep: 0.13 });
  const headshot = blank(0.33);
  voice(headshot, 660, 0.16, { type: 'sine', volume: 0.022, attack: 0.016 });
  voice(headshot, 495, 0.25, { type: 'sine', volume: 0.018, attack: 0.022, slide: 0.89, at: 0.055 });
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
  // 🚶 The body's own sounds, and the camera's (sfx.mjs, as client.mjs asks for them). One render of each; rax draws
  // the jump's pitch anew within 4% each time, and that is not here.
  //   jump        a sine from 190 Hz up to 2.7 times that in 0.12 s, and a puff (sfx.mjs:2440)
  //   doubleJump  a soft puff and two rising notes that settle a fifth apart (sfx.mjs:2455)
  //   land0 … 2   a low note falling and a scuff, harder by the fall: at none, half and all of it (sfx.mjs:2493)
  //   crouchDown, crouchUp   knees down, knees up (sfx.mjs:2428)
  //   footLeft, footRight    a footfall at half a run's travel, the left foot's note under the right's (sfx.mjs:1959);
  //               the title plays it louder by the pace. Not here: the wet accent on the off beat
  //   eyeClick    into the body's own eye: the ring's first note, 35 ms (sfx.mjs:3479 ringMove(0), client.mjs:8305)
  //   focusTone   the lens closing: a sine at 410 Hz rising by 1.12; the title plays it up to 870 Hz (sfx.mjs:1782)
  const jump = blank(0.2);
  voice(jump, 190, 0.17, { volume: 0.08, type: 'sine', slide: 2.7, sweep: 0.12 });
  noise(jump, 0.03, { volume: 0.02, from: 2600, to: 900, seed: 101 });
  const doubleJump = blank(0.3);
  noise(doubleJump, 0.105, { volume: 0.024, from: 950, to: 4500, seed: 103 });
  voice(doubleJump, 330, 0.18, { volume: 0.043, slide: 523 / 330, sweep: 0.055, attack: 0.005, hold: 0.048 });
  voice(doubleJump, 659, 0.24, { type: 'sine', volume: 0.032, at: 0.052, slide: 784 / 659, sweep: 0.035, hold: 0.038 });
  const lands = {};
  for (const [n, hard] of [[0, 0], [1, 0.5], [2, 1]]) {
    const out = lands[`land${n}`] = blank(0.12);
    voice(out, 118, 0.11, { slide: 0.45, volume: 0.02 + 0.02 * hard });
    noise(out, 0.07, { from: 900 + 700 * hard, to: 220, volume: 0.01 + 0.012 * hard, seed: 107 + n });
  }
  const crouchDown = blank(0.1), crouchUp = blank(0.08);
  noise(crouchDown, 0.09, { volume: 0.03, from: 900, to: 220, seed: 113 });
  voice(crouchDown, 120, 0.07, { volume: 0.02, type: 'sine', slide: 0.6 });
  noise(crouchUp, 0.07, { volume: 0.02, from: 260, to: 800, seed: 127 });
  voice(crouchUp, 90, 0.07, { volume: 0.02, type: 'sine', slide: 1.5 });
  const feet = {};
  for (const [name, pitch, seed] of [['footLeft', 165, 131], ['footRight', 184, 137]]) {
    const out = feet[name] = blank(0.1), travel = 0.5;
    voice(out, pitch, 0.092, { type: 'triangle', slide: 0.62, volume: 0.018 + 0.011 * travel });
    noise(out, 0.04 + 0.035 * travel, { from: 920 + 740 * travel, to: 250, volume: 0.012 + 0.008 * travel, seed });
  }
  const eyeClick = blank(0.04);
  voice(eyeClick, note(0), 0.035, { volume: 0.012, type: 'sine' });
  const focusTone = blank(0.11);
  voice(focusTone, 410, 0.10, { type: 'sine', volume: 0.014, slide: 1.12 });
  // 🎯 The lock's sounds (client/Lock.luau; rax/client.mjs asks for them as a lock is taken, moved and let go).
  //   lockOn, lockOff   lock-on's mode: a click, and two square notes climbing, 440 Hz then 660, or falling (sfx.mjs:2798 capsLock)
  //   ringOpen    a lock's first target: the ring's first note and its third, 50 ms on (sfx.mjs:3405)
  //   ringBack    a lock let go: the ring's fourth note, falling to 0.7 of itself (sfx.mjs:3492)
  // (A lock moved on is the ring's note, sfx.mjs:3479 ringMove: `eyeClick`, which the title plays higher by the step.)
  const locks = {};
  for (const [name, first, second, seed] of [['lockOn', 440, 660, 163], ['lockOff', 660, 440, 167]]) {
    const out = locks[name] = blank(0.18);
    noise(out, 0.014, { volume: 0.05, from: 3400, to: 1200, seed });
    voice(out, first, 0.07, { volume: 0.035, type: 'square' });
    voice(out, second, 0.1, { volume: 0.035, type: 'square', at: 0.065 });
  }
  const ringOpen = blank(0.18), ringBack = blank(0.09);
  voice(ringOpen, note(0), 0.08, { volume: 0.03 });
  voice(ringOpen, note(2), 0.12, { volume: 0.03, at: 0.05 });
  voice(ringBack, note(3), 0.08, { volume: 0.025, slide: 0.7 });
  return { ...called(), ...wings(), jump, doubleJump, ...lands, crouchDown, crouchUp, ...feet, eyeClick, focusTone, ...locks, ringOpen, ringBack, ...water, drainBell, foghorn, waveBed, drainBed, killDing, frag, headshot, safetyClick, toss, blast, spray, canRattle, shot, ...ricochets, pickup, ...stones, ...bells, wheel, bearing, deck, ...(park ? { park } : {}), scuff, clack, pop, ...mats, ...heads, flatline, ringWarn, ...obby(), ...raxball(), ...rox(), ...obbySing(), ...scream(), ...piano() };
}

// ⚽ Raxball's sounds (rax/sfx.mjs:3106 soccer), each as rax makes it:
//   raxballOpen      the lid drawing back: falling noise and a low sine (sfx.mjs:3122)
//   raxballPop       the ball out of the stone: air, a low swell and the struck rim's four partials dying away (sfx.mjs:3125)
//   raxballKick0 … 2 a foot on the ball, at none, half and all of a hard shot's 13 m/s: the strike, the air and the
//                    shell, and over 0.38 of it a high ring (sfx.mjs:3108). rax makes it anew for every speed
//   raxballNet       the ball into the stone: one falling note (sfx.mjs:3132)
//   raxballGoal      the lid shut on it: a low thump (sfx.mjs:3134)
//   raxballWin       a scorer's four rising notes, which rax plays over the thump (sfx.mjs:3136)
export function raxball() {
  const out = {};
  const open = out.raxballOpen = blank(0.3);
  noise(open, 0.24, { volume: 0.085, from: 680, to: 140, seed: 211 });
  voice(open, 105, 0.29, { volume: 0.13, slide: 0.48, type: 'sine' });
  const pop = out.raxballPop = blank(1.9);
  noise(pop, 0.38, { volume: 0.11, from: 3600, to: 330, seed: 223 });
  voice(pop, 136, 0.19, { volume: 0.17, slide: 0.42, type: 'sine' });
  voice(pop, 73.42, 1.25, { volume: 0.14, attack: 0.055, hold: 0.16, type: 'triangle' });
  for (const [hz, volume, duration] of [[146.8, 0.09, 1.7], [220.3, 0.054, 1.32], [343, 0.041, 1.85], [557, 0.027, 0.92]])
    voice(pop, hz, duration, { volume, slide: 0.983, type: 'sine', attack: 0.009 });
  for (const [i, hit] of [0, 0.5, 1].entries()) {
    const kick = out['raxballKick' + i] = blank(0.27);
    noise(kick, 0.046, { volume: 0.064 + 0.115 * hit, from: 2300 + 4400 * hit, to: 420, seed: 227 + i });
    voice(kick, 173 + 68 * hit, 0.16 + 0.085 * hit, { volume: 0.11 + 0.137 * hit, sweep: 0.065, slide: 0.39, attack: 0.002, hold: 0.017, type: 'sine' });
    voice(kick, 363 + 104 * hit, 0.12, { volume: 0.036 + 0.048 * hit, attack: 0.002, slide: 0.59, sweep: 0.043 });
    if (hit > 0.38) voice(kick, 835 + 250 * hit, 0.16, { volume: 0.045 * (hit - 0.38), at: 0.009, attack: 0.004, slide: 0.82, type: 'sine' });
  }
  const net = out.raxballNet = blank(0.3);
  voice(net, 450, 0.28, { volume: 0.095, slide: 0.16 });
  const goal = out.raxballGoal = blank(0.13);
  voice(goal, 98, 0.12, { volume: 0.13, slide: 0.48 });
  const win = out.raxballWin = blank(0.72);
  [523.25, 659.25, 784, 1046.5].forEach((hz, i) => voice(win, hz, 0.4, { at: 0.04 + i * 0.085, volume: 0.052, type: 'sine' }));
  return out;
}

// 🚀 Rocket Fight (rax/sfx.mjs:2521 rocketLaunch, :2626 rocketBlast, :2580 rocketResonance; client.mjs:5779 the count,
// :5954 the win). None has an id until it is uploaded, and a screen is silent for one that has none.
//   roxLaunch   the click and the motor at the tube: a falling thump, a crack, a hiss going up, a sawtooth climbing
//   roxBlast    the burst: the shock as smash-sfx.mjs makes it (1.2 kg heard from 5 m, its master a tenth), the
//               resonating shell under it (its middle voice: rax also plays two softer ones to either side, which
//               move in the room), the crack, the falling sine, two rumbles, and four late returns
//   roxCount    a beat of the count: 523 Hz · roxGo: its last, an octave up and longer
//   roxWin      the winner's four rising notes
export function rox() {
  const out = {};
  const launch = out.roxLaunch = blank(0.54);
  voice(launch, 138, 0.28, { slide: 0.33, volume: 0.13, attack: 0.003 });
  noise(launch, 0.095, { from: 6300, to: 710, volume: 0.12, seed: 307 });
  noise(launch, 0.48, { from: 520, to: 3900, volume: 0.066, at: 0.035, seed: 311 });
  voice(launch, 390, 0.41, { type: 'sawtooth', slide: 2.48, volume: 0.019, attack: 0.05, at: 0.03 });
  const blast = out.roxBlast = blank(0.94);
  {
    const p = pulse(1.2, 5, RATE).samples;
    for (let i = 0; i < Math.min(blast.length, p.length); i++) blast[i] += p[i] * 0.1 * MASTER;
    // (rocketResonance: a shell that rings 0.84 s, its pitch falling from 223 Hz to 69 and bent by the pressure wave.)
    const n = Math.min(blast.length, Math.ceil(0.84 * RATE));
    let phase = 0;
    for (let i = 0; i < n; i++) {
      const t = i / RATE, wave = rocketPulse(t), tail = 1 - i / n;
      phase += 2 * Math.PI * (69 + 154 * Math.exp(-7 * t)) * (1 + 0.24 * wave * tail) / RATE;
      const ring = Math.sin(phase * 2 + 1.6 * wave) + 0.5 * Math.sin(phase * 3 + 0.6 * wave);
      blast[i] += Math.min(1, t / 0.032) * tail * tail * (0.78 + 0.22 * wave) * (Math.sin(phase) + 0.54 * ring) * 0.071 * MASTER;
    }
  }
  noise(blast, 0.12, { from: 8100, to: 620, volume: 0.13, seed: 313 });
  voice(blast, 168, 0.54, { type: 'sine', slide: 0.24, sweep: 0.23, volume: 0.19, attack: 0.004, hold: 0.055 });
  noise(blast, 0.86, { from: 1670, to: 80, volume: 0.145, at: 0.023, seed: 317 });
  noise(blast, 0.75, { from: 670, to: 92, volume: 0.064, at: 0.16, seed: 331 });
  for (let i = 0; i < 4; i++) noise(blast, 0.065, { from: 5900 - i * 640, to: 1900, volume: 0.024, at: 0.23 + 0.074 * i + 0.023 * (i % 2), seed: 337 + i });
  const count = out.roxCount = blank(0.16);
  voice(count, 523, 0.15, { type: 'sine', volume: 0.09 });
  const go = out.roxGo = blank(0.44);
  voice(go, 1046, 0.43, { type: 'sine', volume: 0.09 });
  const win = out.roxWin = blank(0.63);
  [659, 784, 988, 1318].forEach((hz, i) => voice(win, hz, 0.38, { at: i * 0.08, volume: 0.063 }));
  return out;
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
