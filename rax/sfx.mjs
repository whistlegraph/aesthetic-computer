import { takeoffCards, hzOf } from './device.mjs';
import { stonesFor, heldPads, padHz, padVolume, speakerDepth, stoneAt } from './obby.mjs';
import { ObbySpeakers, harmonyTime } from './obby-speakers.mjs';
import { FlowerMusic } from './flower-music.mjs';
import { CALL_SECONDS, ROCKET_CALLS } from './rocket-calls.mjs';
import { FIELD_CALLS, FIELD_SECONDS } from './field-calls.mjs';
import { rocketPulse } from './rocket-wave.mjs';
import { showsRox, ROCKET_SPEED } from './raxette.mjs';
import { SpatialMixer, finiteAudioValue, validPoint, position } from './spatial-audio.mjs';
import { WaterSynth, ringDrain, strike, clockBeep } from './water-sfx.mjs';
import { AudioHealth, LEASE_END_SECONDS, LEASE_FADE_SECONDS, signalProbe } from './audio-health.mjs';
import { WALK } from './bowl-walk.mjs';
import { TRAMP_BOWL, inTrampBowl, trampCrossing } from './tramp-bowl.mjs';
import { stoneMidi } from './stone-song.mjs';
import { shower } from './meteors.mjs';
import { SHIP_SEA, APPROACH, breaker, DRAIN_AT, WASH_END, drainStrength, drainSurface, DRAIN_RADIUS, incomingWave, oilWave, poolBeat } from './bowl-ship.mjs';
import { seaDub, SINK_BPM, DROWNING_BPM } from './gait.mjs';
import { CFG, sinkPhase, slabEdge } from './world.mjs';
import { BOWL_TRAMPOLINE } from './trampoline.mjs';
import { bodyForm, emitter, returnMotion } from './sea-return.mjs';
// One master gain over every voice and noise, so the world sits level with
// the prompt's own sounds (2026-11-03). Tune here, not per sound.
const MASTER = 1.8;
const PAD_GAIN = .82; // Whistlegraph speakers and their fallback instrument only.
// Water layers overlap for seconds at a time. Trim the sources so other
// sounds sharing the environmental bus keep their level.
const SURF_GAIN = .5, BREAKER_GAIN = .4, DRAIN_GAIN = .2;
// Each ten-percent step raises the watch's confirmation by two semitones.
export const wristBlipHz = volume => 523.25 * 2 ** (Math.min(100, Math.max(0, volume)) / 60);
const GORE_VOICES = 20; // 🩸 gore's sounds at once, at most (goreOut)
// Small synth cues, no samples. Everything sits on one pentatonic scale so
// ring moves, picks and build progress play as a melody rather than beeps.

const SCALE = [0, 2, 4, 7, 9];
const note = (step, root = 392) =>
  root * 2 ** ((SCALE[((step % 5) + 5) % 5] + 12 * Math.floor(step / 5)) / 12);
const RETURN_NOTES = [220, 330, 440];

// 💥 The world's own physics of what breaks, lands and goes off (smash.mjs), voiced as it happens
// (smash-sfx.mjs): a blast is its shock as a microphone takes it, a shot is a gram of the same.
// A page on an older server can still play the sounds below without it.
let Smash = null;
import { speakFromWrist, scratchGreeting, singWristLines, singNotch, NOTCHES, SONGS } from './drone-sfx.mjs';
import { PHONES } from './phones.mjs';
import { bearCall } from './bear-voice.mjs';
import { heard, sightBus, sightDrop, sightMix, sightOpen } from './sound-sight.mjs'; // 👂 (what sounds says where it is, while a drone's lens is held)
import('./smash-sfx.mjs').then((m) => { Smash = m; }).catch(() => {});

// MenuBandAmbientAir puts Deep at 0.15 and Warm at 0.45 on its logarithmic cutoff dial.
const cabinHz = position => 60 * 100 ** position;
const CABIN_DEEP = cabinHz(0.15), CABIN_MIDDLE = cabinHz(0.30), CABIN_FAST = cabinHz(0.38);
// Web Audio low-pass Q is in dB. Two coincident one-pole stages have Q = 0.5.
const CABIN_Q = 20 * Math.log10(0.5);

// Levels and filter bands for the rooftop weather and distant traffic.
export const AMBIENT_RANGE = {
  gain: [0, 0.03], wind: [120, 2400], whistle: [260, 2600], q: [0.3, 16],
  city: [60, 260], rush: [CABIN_DEEP, CABIN_FAST], rain: [2500, 7000], drone: [38, 90], tension: [0, 1],
};
const fin = (v, or = 0) => (typeof v === 'number' && v - v === 0 ? v : or);
const hold = (v, [lo, hi], or = lo) => Math.max(lo, Math.min(hi, fin(v, or)));
const unit = (v, or = 0) => hold(v, [0, 1], or);

// The slab ends at the coping. The deck continues to the handrail.
// Both the shoe warning and the exposed wind track that outer circle.
export function edgeProximity(roof, x, z, sideBowl = false) {
  let distance = roof.ship ? WALK.railAt - Math.hypot(x,z) : slabEdge(roof,x,z);
  if (roof.ship && sideBowl) distance = Math.max(distance, TRAMP_BOWL.outer - Math.hypot(x-TRAMP_BOWL.x,z-TRAMP_BOWL.z));
  return distance >= 0 ? unit(1 - distance / 1.8) : 0;
}

// At this speed gravity has pulled a player down just over five metres.
// Normal jumps and even a full double jump to the pad below stay quiet.
const YELP_SPEED = 17;
// Zero starts the voice at the lip. At splashdown waterCry takes over.
export function fallDepth(p, drop, ship = false, sideBowl = false) {
  if (!p?.alive) return null;
  if (ship && p.seaTicks) return sinkPhase(p) || null;
  if (p.swimming) return null;
  if (!ship) return p.y < -2.6 && p.vy < -8 ? unit(-p.y / drop) : null;
  if (p.onGround || p.skyEntry || p.climb || p.boat || p.leapt || p.wings) return null;
  if (sideBowl && (inTrampBowl(p.x,p.z) || trampCrossing(p,p.y-CFG.eyeHeight))) return null;
  if (Math.hypot(p.x, p.z) <= WALK.outer) {
    if (p.obbyGrip || p.trampoline || p.trampolineBeat || p.balloon || p.bike || !(p.vy <= -YELP_SPEED)) return null;
    return unit((-p.vy-YELP_SPEED)/20);
  }
  // A passing trough can leave a swimmer briefly airborne below the deck.
  if (p.y < WALK.y && p.vy >= -8) return null;
  return unit((WALK.y + CFG.eyeHeight - p.y) / (WALK.y - SHIP_SEA.level));
}
// 🔔 The hit ding's notes (Sfx.hitDing), the CPMA way: the more a hit took, the lower it rings. Under 25, under 50, under 75, and 75 on (an instagib round is 100); a kill is two, lower still, a fourth apart. Only finite numbers come out, whatever goes in.
export const DING_STEPS = [[25, 587], [50, 494], [75, 415], [Infinity, 349]];
export const DING_KILL = [330, 247];
export const DING_GAP = 0.06;
export function dingNotes(dmg, kill = false) {
  if (kill) return [{ f: DING_KILL[0], at: 0, lasts: 0.14 }, { f: DING_KILL[1], at: 0.075, lasts: 0.22 }];
  const d = fin(dmg, 34);
  return [{ f: DING_STEPS.find(([under]) => d < under)[1], at: 0, lasts: 0.18 }];
}
// 💓 How the body's own heart is heard from where the ear is (2026-12-10, @jeffrey: "can we make the user heartbeat spatial so its not as audible in 3rd person from drone view etc"). `body`: the chest; `ear`: the listener. Within HEART_IN of the chest the ear is in the body: full and in the middle of the head, as before (`place` null). Further out it sounds from the chest through the room's panner (positionedOutput: inverse from 2 m, rolloff 1.4, so about .4 at a third-person boom of 4 m and .15 at 10 m) and fades out between HEART_FADE and HEART_FAR, silent past that. `gain` is that whole falloff (what the panner takes off times the fade), for what the heart does to the mix; `fade` is the part the voices are scaled by, the panner taking the rest. Either point not finite: heard as in the body, as it was. Only finite numbers come out.
export const HEART_IN = 1.2, HEART_FADE = 16, HEART_FAR = 25;
export function heartHeard(body, ear) {
  if (!validPoint(body) || !validPoint(ear)) return { gain: 1, fade: 1, place: null, d: 0 };
  const d = Math.hypot(body.x - ear.x, body.y - ear.y, body.z - ear.z);
  if (!Number.isFinite(d) || d < HEART_IN) return { gain: 1, fade: 1, place: null, d: fin(d) };
  if (d >= HEART_FAR) return { gain: 0, fade: 0, place: null, d };
  const fade = 1 - ease((d - HEART_FADE) / (HEART_FAR - HEART_FADE)), roll = d <= 2 ? 1 : 2 / (2 + 1.4 * (d - 2));
  return { gain: unit(fade * roll), fade: unit(fade), place: { x: body.x, y: body.y, z: body.z }, d };
}
const ease = (v) => { const x = unit(v); return x * x * (3 - 2 * x); };
export function ambientMix(s = {}) {
  const R = AMBIENT_RANGE, T = fin(s.time) % 100000, drift = 0.5 * Math.sin(T / 23) + 0.3 * Math.sin(T / 37 + 1.7) + 0.2 * Math.sin(T / 61 + 4.1);
  const wind = hold(s.wind, [0, 40]), gust = Math.max(wind, hold(s.gust, [0, 50], wind)), height = hold(s.height, [0, 200]);
  const open = unit(s.exposure, 0.5), day = unit(s.day), rain = unit(s.rain), snow = unit(s.snow);
  const blow = ease(wind / 14), gusty = unit((gust - wind) / 8), muffle = 1 - 0.4 * snow;
  // 🌬️ The wind: a broad band that opens and swells with it, louder in the open; a gusty day wanders more.
  const gustPulse = 0.5 + 0.5 * Math.sin(T * 1.35 + 1.8 * Math.sin(T * 0.37));
  const windGain = (0.003 + 0.02 * blow * (0.35 + 0.65 * open)) * (1 - 0.38 * gusty * gustPulse);
  const windFreq = (200 + 45 * wind + 500 * open * blow) * muffle * (1 + 0.12 * drift);
  // 🎐 Its whistle over an open edge: a narrow, pitched band that climbs with the speed of the air (an Aeolian tone), only where the ear is high and exposed.
  const whistleGain = 0.007 * unit(s.rail, 1) * ease((wind - 3) / 10) * ease((open - 0.35) / 0.5) * (0.7 + 0.3 * drift);
  const whistleFreq = (380 + 75 * wind) * (1 + 0.05 * drift), whistleQ = 4 + 10 * open;
  // 🏙️ The city under it: a low rumble of traffic, busier by day, fading as the ear climbs.
  const passing = 0.5 + 0.5 * Math.cos(T * 0.55 + Math.sin(T * 0.23));
  // At sea the same two noise bands carry the rolling low end of a
  // swell and a much shorter, brighter wash as the crest passes.
  const afloat=Number.isFinite(s.surf), swell=unit(s.surf);
  const cityGain = afloat ? SURF_GAIN*(.005+.021*swell) : (0.003 + 0.005 * passing) * (0.45 + 0.55 * day) * (1 - ease(height / 40)) * (1 - 0.5 * open * blow);
  // The diffuse rush underneath the player's directional movement air.
  const going = unit(hold(s.speed, [0, 200]) / 14), falling = unit(hold(s.fall, [0, 200]) / 25), rushed = Math.max(going * going, falling);
  const rushGain = 0.012 * rushed, rushFreq = CABIN_DEEP + (CABIN_FAST - CABIN_DEEP) * rushed;
  // 🌧️ Rain on the roofs, a high hiss, nearer in the open; snow is quieter and duller.
  const patter = (0.5 + 0.5 * Math.sin(T * 10.1 + Math.sin(T * 4.7))) ** 2;
  const rainGain = (0.008 + 0.009 * patter) * Math.max(rain, 0.35 * snow) * (0.4 + 0.6 * open), rainFreq = 4200 - 1200 * snow;
  // 😬 Danger: heads near (more of them, nearer), a wave waiting, health low. Each 0..1; together they are one tension, and the bed darkens and a low rub comes up under it.
  const nearest = hold(s.near, [0, 1e6], 1e6), heads = hold(s.heads, [0, 1000]);
  const close = ease(1 - nearest / 30) * unit(0.55 + 0.15 * heads);
  const hurt = s.health === undefined || s.health === null ? 0 : ease((60 - hold(s.health, [0, 100], 100)) / 50);
  const waiting = unit(s.waiting) * 0.45;
  const tension = 1 - (1 - close) * (1 - hurt) * (1 - waiting);
  // Low bands of traffic and roof vibration drift with the air.
  const droneFreq = (46 + 10 * day) * (1 - 0.06 * tension) * (1 + 0.004 * drift);
  const droneGain = (0.0035 + 0.002 * (1 - day)) * (1 + 0.3 * tension) * (0.85 + 0.15 * drift);
  return {
    tension: hold(tension, R.tension),
    wind: { gain: hold(windGain+SURF_GAIN*.012*swell, R.gain), freq: hold(windFreq+420*swell, R.wind), q: hold(0.6 + 0.5 * gusty, R.q) },
    whistle: { gain: hold(whistleGain, R.gain), freq: hold(whistleFreq, R.whistle), q: hold(whistleQ, R.q), pan: hold(s.side, [-0.8, 0.8], 0) },
    city: { gain: hold(cityGain, R.gain), freq: hold(afloat ? 115+140*swell : 110 + 60 * day, R.city) },
    rush: { gain: hold(rushGain, R.gain), freq: hold(rushFreq, R.rush) },
    rain: { gain: hold(rainGain+SURF_GAIN*.006*swell*swell, R.gain), freq: hold(rainFreq-1400*swell, R.rain) },
    drone: { gain: hold(afloat ? 0 : droneGain, R.gain), freq: hold(droneFreq, R.drone) },
    rub: { gain: hold(0.006 * tension * tension, R.gain), freq: hold(droneFreq / Math.SQRT2, [26, 70]) },
  };
}

// Delay one render block so both ears can turn down together ahead of a peak.
// The previous block starts at a safe gain and ends safe for the next block.
export class StereoLimiter {
  constructor(rate) {
    this.rate = rate;
    this.gain = this.limit = 1;
  }
  process(input, output) {
    const n = output[0].length;
    if (this.left?.length !== n) {
      this.left = new Float32Array(n);
      this.right = new Float32Array(n);
    }
    const l = input[0], r = input[1] || l;
    let peak = 0, invalid = 0;
    for (let i = 0; l && i < n; i++) {
      const a = l[i], b = r[i];
      if (Number.isFinite(a)) peak = Math.max(peak, Math.abs(a)); else invalid++;
      if (Number.isFinite(b)) peak = Math.max(peak, Math.abs(b)); else invalid++;
    }
    const needed = peak <= 0.6 ? 1 : (0.6 + 0.2 * Math.tanh((peak - 0.6) / 0.2)) / peak;
    const target = Math.min(this.limit, needed);
    const end = target < this.gain ? target : target + (this.gain - target) * Math.exp(-n / (0.08 * this.rate));
    for (let i = 0; i < n; i++) {
      const gain = this.gain + (end - this.gain) * (i / n);
      output[0][i] = this.left[i] * gain;
      output[1][i] = this.right[i] * gain;
      this.left[i] = l && Number.isFinite(l[i]) ? l[i] : 0;
      this.right[i] = r && Number.isFinite(r[i]) ? r[i] : 0;
    }
    this.gain = end;
    this.limit = needed;
    return invalid;
  }
}

// The game mixer is the sole source. Four seconds of local stereo stay on
// the audio thread; only the excerpt requested at death crosses to the page.
export class ReplaySoundRing {
  constructor(rate) {
    this.channels = [new Float32Array(rate * 4), new Float32Array(rate * 4)];
    this.size = this.channels[0].length;
  }
  write(input, frame) {
    if (!input[0]?.length) return;
    const at = frame % this.size;
    for (let i = 0; i < 2; i++) {
      const ch = input[i] || input[0], out = this.channels[i];
      if (at + ch.length <= this.size) out.set(ch, at);
      else {
        const n = this.size - at;
        out.set(ch.subarray(0, n), at); out.set(ch.subarray(n), 0);
      }
    }
  }
  read(start, end) {
    const n = Math.min(this.size, Math.max(0, end - start)), at = ((start % this.size) + this.size) % this.size;
    return this.channels.map(ch => {
      const copy = new Float32Array(n), first = Math.min(n, this.size - at);
      copy.set(ch.subarray(at, at + first)); copy.set(ch.subarray(0, n - first), first);
      return copy;
    });
  }
}

async function protectOutput(audio, input, volume, report, game, clipReady, swapped = () => {}) {
  let node;
  // 🩹 A worklet processor that throws goes silent for good while the context still says `running`; heal() never sees it (2026-12-02, rax silent in the Mac app while AC played). A fresh node takes its place on the same mix.
  const fresh = () => {
    const n = new AudioWorkletNode(audio, 'rax-limiter', { numberOfInputs: 2, outputChannelCount: [2], channelCount: 2, channelCountMode: 'explicit' });
    input.connect(n);
    game.connect(n, 0, 1);
    n.connect(volume);
    n.port.onmessage = e => typeof e.data === 'number' ? report(e.data) : clipReady(e.data);
    n.replaceLimiter = why => {
      if (node !== n) return;
      const next = fresh();
      node = next;
      for (const source of [input, game]) try { source.disconnect(n); } catch {}
      n.disconnect();
      n.port.postMessage({ dispose:true });
      n.port.close();
      swapped(next, why);
    };
    n.onprocessorerror = () => n.replaceLimiter('limiter processor failed');
    return n;
  };
  if (audio.audioWorklet && typeof AudioWorkletNode !== 'undefined') {
    const code = `const Limiter = ${StereoLimiter.toString()}; const Ring = ${ReplaySoundRing.toString()};
    registerProcessor('rax-limiter', class extends AudioWorkletProcessor {
      constructor() { super(); this.limiter = new Limiter(sampleRate); this.bad = 0; this.reportAt = 0;
        this.ring = new Ring(sampleRate);
        this.port.onmessage = e => {
          if (e.data.dispose) this.done = true;
          else this.clip = e.data;
        };
      }
      process(ins, outs) {
        if (this.done) return false;
        this.ring.write(ins[1], currentFrame);
        if (this.clip && currentFrame >= this.clip.end) {
          const { id, start, end } = this.clip;
          const channels = this.ring.read(start, end);
          this.port.postMessage({ id, channels }, channels.map(c => c.buffer));
          this.clip = null;
        }
        this.bad += this.limiter.process(ins[0], outs[0]);
        if (this.bad && currentTime >= this.reportAt) {
          this.port.postMessage(this.bad); this.bad = 0; this.reportAt = currentTime + 1;
        }
        return true;
      }
    });`;
    // 🧵 The source goes in as a data: address, never a blob: one (2026-12-31, the Mac app's page frozen for good a few seconds after rax opened). WebKit's worklet thread stops to ask the main thread whose blob it is; the main thread was starting another context and waiting on the speaker's lock, and the speaker was waiting on this worklet.
    const url = 'data:text/javascript;charset=utf-8,' + encodeURIComponent(code);
    try {
      await audio.audioWorklet.addModule(url);
      node = fresh();
    } catch { /* Older and restricted browsers use the same DSP below. */ }
  }
  if (!node) {
    const ring = new ReplaySoundRing(audio.sampleRate);
    const inputs = audio.createChannelMerger(4);
    for (const [source, offset] of [[input, 0], [game, 2]]) {
      const split = audio.createChannelSplitter(2);
      source.connect(split); split.connect(inputs, 0, offset); split.connect(inputs, 1, offset + 1);
    }
    let clip;
    const fallback = () => {
      const limiter = new StereoLimiter(audio.sampleRate);
      const n = audio.createScriptProcessor(512, 4, 2);
      n.requestClip = request => { clip = request; };
      inputs.connect(n);
      n.onaudioprocess = ({ inputBuffer, outputBuffer }) => {
        const frame = Math.round(audio.currentTime * audio.sampleRate);
        ring.write([inputBuffer.getChannelData(2), inputBuffer.getChannelData(3)], frame);
        if (clip && frame >= clip.end) {
          clipReady({ id: clip.id, channels: ring.read(clip.start, clip.end) }); clip = null;
        }
        const bad = limiter.process([inputBuffer.getChannelData(0), inputBuffer.getChannelData(1)],
          [outputBuffer.getChannelData(0), outputBuffer.getChannelData(1)]);
        if (bad) report(bad);
      };
      n.connect(volume);
      n.replaceLimiter = why => {
        if (node !== n) return;
        node = fallback();
        inputs.disconnect(n);
        n.disconnect();
        n.onaudioprocess = null;
        swapped(node,why);
      };
      return n;
    };
    node = fallback();
  }
  volume.connect(audio.destination);
  return node;
}

// A pooled panner can outlive thousands of notes. Disconnect each finished
// input promptly, even if its owner also uses onended to retire a voice.
function retire(source, ...nodes) {
  source.addEventListener?.('ended', () => {
    source.disconnect();
    for (const node of nodes) node.disconnect();
  }, {once:true});
}

function holdGain(param, time) {
  if (param.cancelAndHoldAtTime) param.cancelAndHoldAtTime(time);
  else {
    const current = param.value;
    param.cancelScheduledValues(time);
    param.setValueAtTime(current, time);
  }
}

export const wristStations = [
  { id: 'ac', label: 'RAX RADIO', url: new URL('./radio-sync/rax-radio', import.meta.url).href },
  { id: 'kpbj', label: 'KPBJ', url: new URL('./radio-sync/kpbj', import.meta.url).href },
  { id: 'r8dio', label: 'r8Dio', url: new URL('./radio-sync/r8dio', import.meta.url).href },
];

// A wrist tuning to its own station never borrows the nearby tower's picture.
export function radioPreview(radios, selected, tower) {
  const radio = radios?.get(selected ? 'wrist' : 'tower');
  return radio?.playing && radio.volume > 0 && radio.channel === (selected || tower) ? radio : null;
}

// Context time of the sample reaching the speakers now, before the limiter.
function speakerTime(audio, limiterFrames, now) {
  const stamp = audio.getOutputTimestamp?.();
  const rendered = stamp?.performanceTime > 0 && now - stamp.performanceTime < 1000
    ? stamp.contextTime + (now - stamp.performanceTime) / 1000
    : audio.currentTime - (audio.outputLatency || 0) - (audio.baseLatency || 0);
  return rendered - limiterFrames / audio.sampleRate;
}

// Keep adjacent blocks touching while gently correcting small clock differences.
export function radioTiming(audio, utc, clock, next, duration, limiterFrames, now = performance.now()) {
  const target = speakerTime(audio, limiterFrames, now) + (utc - clock) / 1000;
  if (!Number.isFinite(target) || target > audio.currentTime + 12) return null;
  const earliest = Math.max(audio.currentTime + .005, next);
  if (next >= audio.currentTime + .005 && Math.abs(next - target) < .025) {
    const rate = Math.max(.99, Math.min(1.01, duration / (target + duration - next)));
    return { start: next, skip: 0, rate };
  }
  const start = Math.max(earliest, target), skip = start - target;
  return skip < duration ? { start, skip, rate: 1 } : null;
}

export class Sfx {
  constructor({ audible = () => true, clock = Date.now, musicClock = clock } = {}) {
    this.audio = null;
    this.health = new AudioHealth();
    this.audible = audible;
    this.clock = clock;
    this.musicClock = musicClock;
    this.parts = new Map();
    this.scheduledSpeech = new Set();
    // (Quieter, 2026-12-19, @jeffrey: "a bit quieter too to be less disturbing for obby players": sung on the melody an octave up, the voice carries further than the low take did.)
    this.obbySpeakers = new ObbySpeakers(this,.36*MASTER*PAD_GAIN,1.1);
    this.flowerMusic = new FlowerMusic(this);
  }
  // The entire speaker mix passes through here, including radio and replays.
  // Keep the clip recorder upstream and the limiter downstream.
  blueprint(on) {
    this.underPaper = on;
    if (!this.paperDry) return;
    const now = this.audio.currentTime;
    this.paperDry.gain.setTargetAtTime(on ? 0 : 1, now, .035);
    this.paperWet.gain.setTargetAtTime(on ? .46 : 0, now, .035);
  }
  paperMix(a, input) {
    const sum = a.createGain(), low = a.createBiquadFilter();
    low.type = 'lowpass';
    low.frequency.value = 680;
    low.Q.value = -3;
    this.paperDry = a.createGain();
    this.paperWet = a.createGain();
    this.paperDry.gain.value = this.underPaper ? 0 : 1;
    this.paperWet.gain.value = this.underPaper ? .46 : 0;
    input.connect(this.paperDry).connect(sum);
    input.connect(low).connect(this.paperWet).connect(sum);
    return sum;
  }
  // The mixer starts disconnected. Only the protected stereo path reaches the speakers.
  wake() {
    if (!this.audible()) return Promise.resolve();
    try {
      if (!this.audio) {
        const a = this.audio = new AudioContext();
        this.output = a.createGain();
        this.output.gain.value = 1;
        const volume = this.masterVolume = a.createGain();
        let level;
        try { level = window.parent !== window && window.parent.acGetVolume ? window.parent.acGetVolume() : localStorage.getItem('ac-volume'); } catch {}
        volume.gain.value = level == null ? 1 : unit(Number(level), 1);
        addEventListener('message', e => {
          if (e.origin === location.origin && e.data?.type === 'ac:volume' && Number.isFinite(e.data.value))
            volume.gain.setTargetAtTime(unit(e.data.value), a.currentTime, 0.01);
        });
        this.monitor = a.createGain();
        // Broadcast is monitor-only. Keep its pulse gain separate from the recorded room mix.
        this.pulseMusic = a.createGain();
        this.pulseMusic.connect(this.monitor);
        this.pulseAir = a.createGain();
        this.pulseAir.connect(this.output);
        this.pulseHeart = a.createGain();
        this.pulseHeart.connect(this.output);
        this.mix = a.createGain();
        this.mix.gain.value = 0;
        this.wetFilter = a.createBiquadFilter();
        // Switching from stereo splashes to the mono hum resets the filter
        // and clicks. Keep both channels warm throughout the dive.
        this.wetFilter.channelCount = 2;
        this.wetFilter.channelCountMode = 'explicit';
        this.wetFilter.type = 'lowpass';
        this.wetFilter.frequency.value = 760;
        this.wetFilter.Q.value = 0.55;
        this.wetGain = a.createGain();
        this.wetGain.gain.value = 0;
        this.dryGain = a.createGain();
        this.output.connect(this.dryGain).connect(this.monitor);
        this.output.connect(this.wetFilter).connect(this.wetGain).connect(this.monitor);
        this.monitor.connect(this.mix);
        // Scheduled words must survive a slow frame fading the simulation.
        // Keep the paper filter, limiter, master volume and explicit quiet().
        this.speakerMix = a.createGain();
        this.mix.connect(this.speakerMix);
        this.protected = protectOutput(a, this.paperMix(a, this.speakerMix), volume, count => {
          this.stopped = (this.stopped || 0) + count;
          this.spatial.protect();
          this.health.count('invalidSamples', count);
          this.health.fault('invalid');
        },
          this.output, ({ id, channels }) => {
            if (this.pendingClip?.id !== id) return;
            const buffer = a.createBuffer(2, channels[0].length, a.sampleRate);
            channels.forEach((ch, i) => buffer.copyToChannel(ch, i));
            this.pendingClip.buffer = buffer;
            this.pendingClip = null;
          }, (node, why) => {
            this.limiter = node;
            if (why === 'limiter processor failed') {
              this.health.count('processorErrors');
              this.health.fault('processor');
            }
            this.recovered(why);
          })
          .then(node => { this.limiter = node; })
          .catch(error => { this.health.fault('output'); console.warn('RAX audio output unavailable', error); });
        this.heal();
        // Warm one band or profile per idle slice. A first contact can still
        // request any missing bands immediately.
        const water = this.waterSynth ??= new WaterSynth();
        water.warm();
      }
      if (this.audio.state !== 'running') return this.audio.resume().catch(() => {});
    } catch {
      this.health.state ||= 'starting';
      this.health.path ||= 'pending';
      this.health.fault('output');
    }
    return Promise.resolve();
  }
  captureClip(before, after) {
    const a = this.audio;
    if (!this.limiter || a?.state !== 'running') return null;
    const id = (this.clipId || 0) + 1;
    this.clipId = id;
    const clip = this.pendingClip = { id, before };
    const request = { id, start: Math.round((a.currentTime - before) * a.sampleRate),
      end: Math.round((a.currentTime + after) * a.sampleRate) };
    if (this.limiter.port) this.limiter.port.postMessage(request);
    else this.limiter.requestClip(request);
    return clip;
  }
  playClip(clip, seconds, rate, key) {
    const a = this.audio, offset = clip.before + seconds;
    if (!this.audible() || !this.ready || offset < 0 || offset >= clip.buffer.duration) { this.stopClip(); return false; }
    if (Math.abs(rate) < .015) { this.stopClip(); return true; }
    const playing = this.clipPlay;
    if (playing?.key === key && Math.sign(playing.rate) === Math.sign(rate)) {
      const heard = playing.offset + (a.currentTime - playing.at) * playing.rate;
      if (Math.abs(heard - offset) < .075) {
        playing.source.playbackRate.value = Math.abs(rate);
        Object.assign(playing, { offset: heard, at: a.currentTime, rate });
        return true;
      }
    }
    this.stopClip();
    if (rate < 0 && !clip.reversed) {
      const b = clip.buffer;
      clip.reversed = a.createBuffer(b.numberOfChannels, b.length, b.sampleRate);
      for (let ch = 0; ch < b.numberOfChannels; ch++) {
        const dest = clip.reversed.getChannelData(ch);
        dest.set(b.getChannelData(ch)); dest.reverse();
      }
    }
    const source = a.createBufferSource();
    source.buffer = rate < 0 ? clip.reversed : clip.buffer;
    source.playbackRate.value = Math.abs(rate);
    source.connect(this.mix);
    source.start(0, rate < 0 ? Math.max(0, clip.buffer.duration - offset - 1 / clip.buffer.sampleRate) : offset);
    this.monitor.gain.setTargetAtTime(.18, a.currentTime, .025);
    this.clipPlay = { key, source, offset, at: a.currentTime, rate };
    return true;
  }
  stopClip() {
    if (!this.clipPlay) return;
    this.clipPlay.source.stop(); this.clipPlay.source.disconnect(); this.clipPlay = null;
    this.monitor.gain.setTargetAtTime(1, this.audio.currentTime, .015);
  }
  // The audio clock releases the entire mix even if JS stops delivering frames.
  frame() {
    if (!this.ready || !this.output) return;
    const t = this.audio.currentTime;
    if (t < this.nextFrame) return;
    this.nextFrame = t + 0.12;
    this.mixer?.sweep();
    if (!this.masterVolume || this.masterVolume.gain.value >= .0001) this.health.lease(t);
    const g = (this.mix || this.output).gain;
    holdGain(g, t);
    g.linearRampToValueAtTime(1, t + 0.015);
    g.setValueAtTime(1, t + LEASE_FADE_SECONDS);
    g.linearRampToValueAtTime(0, t + LEASE_END_SECONDS);
  }
  quiet() {
    this.stopFieldCall();
    this.stopRocketCalls();
    this.rocketFlight([]);
    this.obbySpeakers.clear();
    this.flowerMusic.clear();
    for (const voice of this.scheduledSpeech) voice.stop();
    this.health.reset();
    this.health.state = 'parked';
    this.boardRev();
    this.wheelMotor();
    this.stopRadio();
    this.stopRadio('tower');
    this.stopRadio('episode-wrist');
    this.stopClip();
    if (!this.output) return;
    const t = this.audio.currentTime, g = (this.mix || this.output).gain;
    holdGain(g, t);
    g.linearRampToValueAtTime(0, t + 0.02);
    this.nextFrame = 0;
    this.stopScream();
  }
  heal() {
    const a = this.audio;
    let retryAt = 0;
    const again = () => {
      if (this.audible() && a.state !== 'running' && a.state !== 'closed' && !document.hidden) {
        retryAt = performance.now()+2000;
        a.resume().catch(() => {});
      }
    };
    a.addEventListener('statechange', () => {
      if (this.health.lastLease != null && this.audible() && a.state !== 'running' && !this.restarting)
        this.health.fault(a.state);
      setTimeout(again, 120);
    });
    a.addEventListener('error', () => this.health.fault('device'));
    for (const type of ['focus', 'pageshow', 'pointerdown', 'keydown']) addEventListener(type, again, true);
    document.addEventListener('visibilitychange', () => { if (document.hidden) this.quiet(); else again(); });
    addEventListener('pagehide', () => this.quiet());
    navigator.mediaDevices?.addEventListener?.('devicechange', () => setTimeout(again, 300));
    // 🧊 A context can say `running` with its clock stopped (a WebKit audio-thread timeout, coreaudiod ClientTimeout, 2026-12-02): resume() is a no-op then, so a suspend first restarts the render.
    let input, output;
    try {
      input = signalProbe(a, this.output);
      output = signalProbe(a, this.masterVolume);
    } catch {} // Clock and device checks still work without analyser nodes.
    const watch = () => {
      const now = performance.now(), t = a.currentTime;
      // An initial interruption can happen before the first frame lease.
      if (a.state !== 'running' && !this.restarting && now >= retryAt) again();
      const state = !this.audible() || document.hidden ? 'parked' :
        this.masterVolume.gain.value < .0001 ? 'muted' :
        this.health.lastLease == null ? 'starting' : a.state;
      const live = state === 'running' && t - this.health.lastLease < LEASE_FADE_SECONDS;
      let stats, dry, heard;
      try {
        stats = a.playbackStats;
        if (live) { dry = input?.(); heard = output?.(); }
      } catch {}
      this.mixer?.observe(live, now, stats);
      const problem = this.health.poll({ now, time:t, state, stats,
        path: this.limiter?.port ? 'worklet' : this.limiter ? 'script' : 'pending',
        input:dry, output:heard, bed:live && t - this.bedAt < .4 });
      if (problem === 'silent-output' && this.limiter?.replaceLimiter) {
        this.limiter.replaceLimiter('silent output');
      } else if ((problem === 'clock' || problem === 'silent-mix') && !this.restarting) {
        this.restarting = true;
        a.suspend().then(() => {
          if (this.audible() && !document.hidden) return a.resume().then(() => this.recovered(problem));
        }).catch(() => {}).finally(() => { this.restarting = false; });
      }
    };
    setInterval(watch, 250);
    // (`raxAudio()` in the console or through acin_app: is the mixer alive, and what has it had to fix.)
    try { window.raxAudio = () => ({ state: a.state, time: a.currentTime, limiter: this.limiter?.constructor?.name || null, stopped: this.stopped || 0, health:this.health.summary(), spatial:this.mixer?.snapshot(), recoveries: this.recoveries || [] }); } catch {}
  }
  recovered(why) {
    (this.recoveries ||= []).push({ why, at: new Date().toISOString() });
    if (this.recoveries.length > 20) this.recoveries.shift();
    console.warn('RAX audio recovered:', why);
  }
  get spatial() {
    if (this.mixer?.audio !== this.audio) this.mixer = new SpatialMixer(this.audio, this.health);
    return this.mixer;
  }
  // Callers of this path start finite sounds and never disconnect the bus.
  effectOutput(at, end, refDistance = 2, output = this.output, rolloff = 1.4, cheap = false) {
    if (!at) return output;
    const pan = this.spatial.effect(at, output, end, refDistance, rolloff, cheap);
    if (pan && sightOpen()) heard(null, 'sound', at, .6, { node: pan !== output ? pan : null, end });
    return pan;
  }
  get ready() {
    return this.audio?.state === 'running' && this.audible();
  }
  // Finite pulses let the motor coast to silence when a driver backs out
  // or the tab goes away. Chime only when the server confirms a lap.
  rcMotor(car, now) {
    if (!car || !this.ready) { this.rcSound = null; return; }
    const last = this.rcSound;
    const speed = Math.hypot(car.vx,car.vz);
    let next = 0;
    if (last && last.id === car.id) {
      next = last.next;
      if (car.laps > last.laps) {
        [660,880,1320].forEach((f,i)=>this.voice(f,.34,{volume:.035,at:i*.085}));
      }
      if (car.air && !last.air && car.vy>3) this.voice(260,.18,{slide:2.2,volume:.016});
    }
    if (speed > .9 && now >= next) {
      const hz = 78 + 8*speed + (car.boost?58:0) + (car.air?44:0);
      this.voice(hz,.19,{attack:.052,hold:.084,slide:1.035,volume:.005+.00036*speed});
      next = now+78;
    }
    this.rcSound = {id:car.id,laps:car.laps,air:car.air,next};
  }
  // (`pan`: -1 the left ear, 1 the right.)
  voice(frequency, duration, { volume = 0.04, type = 'triangle', at = 0, slide = 0, sweep = duration, attack = .008, pan = 0, place = null, hold = 0, bus } = {}) {
    if (!this.ready) return;
    // 🐌 (`rate`: a replay's slow motion, client.mjs replaySounds. A sound made while it is under 1 is that much lower, longer and later, as a tape played slow.)
    const slow = this.rate || 1;
    if (slow !== 1) { frequency *= slow; duration /= slow; at /= slow; }
    volume *= MASTER;
    const a = this.audio,
      t = a.currentTime + at;
    const output = this.effectOutput(place, t + duration + .02, 2, bus);
    if (!output) return;
    const o = a.createOscillator(),
      g = a.createGain();
    o.type = type;
    o.frequency.setValueAtTime(frequency, t);
    if (slide) o.frequency.exponentialRampToValueAtTime(frequency * slide, t + sweep / slow);
    g.gain.setValueAtTime(0.0001, t);
    g.gain.exponentialRampToValueAtTime(volume, t + attack);
    if (hold) g.gain.setValueAtTime(volume, t + hold / slow);
    g.gain.exponentialRampToValueAtTime(0.0001, t + duration);
    if (pan && a.createStereoPanner) { const p = a.createStereoPanner(); p.pan.value = Math.max(-1, Math.min(1, pan)); o.connect(g).connect(p).connect(output); }
    else o.connect(g).connect(output);
    retire(o, g);
    o.start(t);
    o.stop(t + duration + 0.02);
    return o;
  }
  // 🎙️ Aesel heard its name (voice-ask.mjs; 2026-12-14, @jeffrey: "it should play a chord / little series of tones whenever it hears aesel"): a major seventh rolled upward, then the ask taken (a fifth up) or let go (a step down). Fixed notes only, so nothing here can be other than finite.
  aeselHeard() {
    [523.25, 659.25, 783.99, 987.77].forEach((hz, i) => {
      this.voice(hz, 0.5 - i * 0.06, { volume: 0.03, type: 'triangle', at: i * 0.06 });
      this.voice(hz * 2, 0.22, { volume: 0.008, type: 'sine', at: i * 0.06 });
    });
  }
  aeselTaken() {
    this.voice(783.99, 0.14, { volume: 0.03, type: 'triangle' });
    this.voice(1174.66, 0.3, { volume: 0.03, type: 'triangle', at: 0.09 });
  }
  aeselLetGo() {
    this.voice(523.25, 0.12, { volume: 0.025, type: 'triangle' });
    this.voice(466.16, 0.22, { volume: 0.025, type: 'triangle', at: 0.1 });
  }
  // 💤 Voice listening ended itself (voice-ask.mjs IDLE_MS): the heard chord's notes, softly, falling.
  aeselSleep() {
    [987.77, 783.99, 659.25, 523.25].forEach((hz, i) => this.voice(hz, 0.3, { volume: 0.015, type: 'sine', at: i * 0.09 }));
  }
  // The downstroke starts at the feet and sinks into the rubber. A press
  // from standing bends quietly, a returning body also strikes the cloth.
  matLoad(impact = 0) {
    const hit = Math.min(1, impact / BOWL_TRAMPOLINE.maxLaunch);
    this.voice(138 + 68 * hit, .25 + .04 * hit, {
      type: 'triangle', volume: .04 + .042 * hit, slide: .49 - .24 * hit,
      attack: .008 - .005 * hit, sweep: .16, hold: .065,
    });
    if (hit > 0) this.noise(.055, { from: 680 + 900 * hit, to: 190, volume: .024 * hit });
  }
  matRebound(speed, load = 0) {
    if (!this.ready || !(speed > 0)) return;
    const a = this.audio, now = a.currentTime;
    const strength = Math.min(1, speed / BOWL_TRAMPOLINE.maxLaunch);
    // Finish before the next impact, even on a little hop at the rim.
    const duration = Math.min(.32 + .54 * strength, 1.8 * speed / CFG.gravity);
    const root = 98 + 78 * strength, depth = .32 + .32 * strength + .23 * load;
    const pitch = new Float32Array(128), ring = new Float32Array(pitch.length);
    for (let i = 0; i < pitch.length; i++) {
      const u = i / (pitch.length - 1), t = u * duration;
      // A stretched spring snaps up from the low note. Its pitch swings
      // slow and narrow while the bright partial settles onto the octave.
      const turns = (7 + 3 * strength) * t * (1 - .29 * u);
      const wobble = Math.sin(2 * Math.PI * turns) * Math.exp(-2.6 * u);
      pitch[i] = root * 2 ** (depth * wobble - .78 * Math.exp(-32 * t));
      ring[i] = pitch[i] * (2 + .16 * Math.exp(-8 * t));
    }
    const sound = (type, curve, level, length) => {
      const spring = a.createOscillator(), envelope = a.createGain();
      spring.type = type;
      spring.frequency.setValueCurveAtTime(curve, now, duration);
      const peak = level * MASTER;
      envelope.gain.setValueAtTime(0, now);
      envelope.gain.linearRampToValueAtTime(peak, now + .007);
      envelope.gain.exponentialRampToValueAtTime(peak * .24, now + length * .55);
      envelope.gain.exponentialRampToValueAtTime(.0001, now + length);
      spring.connect(envelope).connect(this.output);
      spring.start(now);
      spring.stop(now + length);
    };
    sound('triangle', pitch, .048 + .047 * strength, duration);
    sound('sine', ring, .011 + .013 * load, duration * .68);
  }
  environmentOutput() {
    if (!this.environment) {
      this.environment = this.audio.createGain();
      this.environment.connect(this.pulseAir);
    }
    return this.environment;
  }
  duckEnvironment() {
    if (!this.ready) return;
    const t = this.audio.currentTime, gain = this.environmentOutput().gain;
    if (gain.cancelAndHoldAtTime) gain.cancelAndHoldAtTime(t);
    else {
      const current = gain.value;
      gain.cancelScheduledValues(t);
      gain.setValueAtTime(current, t);
    }
    gain.setTargetAtTime(0.22, t, 0.008);
    gain.setTargetAtTime(1, t + 0.20, 0.32);
  }
  // Cabin air builds with speed. A turn shifts its upper bass toward the trailing ear.
  // 🌀 A spin is heard in it (2026-12-12, @jeffrey: "and be more sonified / so we hear the air"): `spin`, 0 … 1 of the spin's top rate, opens the air up and makes it loud, and `phase`, the body's turn in radians, carries it round the head once a turn, with a beat as each shoulder comes by.
  air(move = 0, turn = 0, fall = 0, spin = 0, phase = 0) {
    if (!this.ready) return;
    const a = this.audio, t = a.currentTime;
    if (!this.airVoice) {
      const rate = a.sampleRate, buffer = a.createBuffer(1, rate * 4, rate), data = buffer.getChannelData(0);
      let brown = 0, dc = 0, low = 0, mid = 0;
      const scale = 44100 / rate;
      for (let i = 0; i < data.length; i++) {
        const white = Math.random() * 2 - 1;
        brown += 0.004 * scale * (white - brown);
        dc += 0.0007 * scale * (brown - dc);
        low += 0.017 * scale * (white - low);
        mid += 0.085 * scale * (white - mid);
        data[i] = Math.tanh((brown - dc) * 7.8 + low * 2.5 + mid * 0.35);
      }
      const fade = Math.floor(rate * 0.1), end = data.length - fade;
      for (let i = 0; i < fade; i++) data[i] = data[end + i] + (data[i] - data[end + i]) * i / fade;
      const src = a.createBufferSource(), cabin = a.createBiquadFilter(), bodyGain = a.createGain();
      const gust = a.createBiquadFilter(), gustGain = a.createGain(), pan = a.createStereoPanner ? a.createStereoPanner() : a.createGain();
      src.buffer = buffer; src.loop = true; src.loopEnd = end / rate;
      cabin.type = 'lowpass'; cabin.frequency.value = CABIN_DEEP; cabin.Q.value = CABIN_Q;
      gust.type = 'highpass'; gust.frequency.value = CABIN_DEEP; gust.Q.value = CABIN_Q;
      bodyGain.gain.value = gustGain.gain.value = 0;
      src.connect(cabin);
      cabin.connect(bodyGain).connect(this.environmentOutput());
      cabin.connect(gust).connect(gustGain).connect(pan).connect(this.environmentOutput());
      src.start();
      this.airVoice = { cabin, bodyGain, gustGain, pan };
    }
    const v = this.airVoice, m = unit(move), f = unit(fall), turned = hold(turn, [-1, 1]), k = Math.abs(turned);
    const s = unit(spin), whirl = Math.sqrt(s);
    const cruising = Math.max(m, f, 0.6 * k, whirl);
    v.cabin.frequency.setTargetAtTime(CABIN_DEEP + (CABIN_MIDDLE - CABIN_DEEP) * cruising + (CABIN_FAST - CABIN_MIDDLE) * Math.max(f, 0.8 * s), t, 0.10);
    v.bodyGain.gain.setTargetAtTime((0.012 + 0.05 * m + 0.11 * f + 0.07 * whirl) * MASTER, t, 0.1);
    v.gustGain.gain.setTargetAtTime((0.09 * k + 0.03 * f + whirl * (0.16 + 0.1 * Math.cos(2 * phase))) * MASTER, t, s ? 0.015 : 0.07);
    v.pan.pan?.setTargetAtTime(s ? Math.sin(phase) * 0.9 : -turned * 0.8, t, s ? 0.012 : 0.06);
  }
  // A single noise loop supplies the weather, traffic and roof vibration.
  ambient(state = {}) {
    if (!this.ready) return;
    const a = this.audio, t = a.currentTime;
    if (this.bedAt !== undefined && t - this.bedAt < 0.08) return;
    this.bedAt = t;
    if (!this.bed) {
      const rate = a.sampleRate, length = Math.floor(rate * 6), buffer = a.createBuffer(1, length, rate), data = buffer.getChannelData(0);
      let b0 = 0, b1 = 0, b2 = 0; // (pink, near enough: Paul Kellet's three poles, so it has lows for the wind and highs for the rain)
      for (let i = 0; i < length; i++) {
        const w = Math.random() * 2 - 1;
        b0 = 0.99765 * b0 + w * 0.099; b1 = 0.963 * b1 + w * 0.2965; b2 = 0.57 * b2 + w * 1.0526;
        data[i] = (b0 + b1 + b2 + w * 0.1848) * 0.22;
      }
      const fade = Math.floor(rate * 0.5); // (the loop's ends eased into one another: no seam to be heard every six seconds)
      for (let i = 0; i < fade; i++) { const m = i / fade; data[i] = data[i] * m + data[length - fade + i] * (1 - m); }
      const bus = a.createGain(); bus.gain.value = 0; bus.connect(this.environmentOutput());
      const src = a.createBufferSource(); src.buffer = buffer; src.loop = true; src.loopEnd = (length - fade) / rate;
      const band = (type, freq, q, to = bus) => { const f = a.createBiquadFilter(), g = a.createGain(); f.type = type; f.frequency.value = freq; f.Q.value = q; g.gain.value = 0; src.connect(f).connect(g).connect(to); return { f, g }; };
      const pan = a.createStereoPanner ? a.createStereoPanner() : a.createGain(); pan.connect(bus);
      const layers = { wind: band('bandpass', 300, 0.7), whistle: band('bandpass', 800, 8, pan), city: band('lowpass', 130, 0.4), rush: band('lowpass', CABIN_DEEP, CABIN_Q), rain: band('highpass', 4000, 0.5) };
      layers.drone = band('bandpass', 50, 0.85);
      layers.rub = band('bandpass', 35, 0.9);
      src.start();
      this.bed = { bus, pan, layers };
    }
    const b = this.bed, mix = ambientMix(state);
    // 🛡️ (A parameter is only ever handed a finite number, and one that has moved: what was queued is cleared first, so nothing piles up.)
    const glide = (param, value, k, eps) => { if (!param || !(value - value === 0) || Math.abs(param.value - value) < eps) return; param.cancelScheduledValues(t); param.setTargetAtTime(value, t, k); };
    for (const name of Object.keys(b.layers)) {
      const m = mix[name], l = b.layers[name];
      glide(l.g.gain, m.gain * MASTER, name === 'rain' ? 0.065 : name === 'wind' || name === 'rush' ? 0.25 : 1.2, 0.0002);
      glide(l.f.frequency, m.freq, name === 'rush' ? 0.2 : 1.5, 2);
      if (m.q !== undefined) glide(l.f.Q, m.q, 1.5, 0.05);
    }
    if (b.pan.pan) glide(b.pan.pan, mix.whistle.pan, 1.5, 0.02);
    // (The lease: the bus goes to its level and, unless it is asked again within a second and a half, back to nothing.)
    const bus = b.bus.gain;
    bus.cancelScheduledValues(t);
    bus.setTargetAtTime(1, t, 0.5);
    bus.setTargetAtTime(0, t + 1.5, 0.5);
  }
  // 🔫 The trigger's squeeze, held as one voice while a gun is in hand on a pad: silent at rest, a thin sine from the first pressure that climbs toward the break (an octave over its travel), a little rougher in the last tenth before it; quiet again while the trigger has yet to be let back.
  squeeze(pressure, breakAt = 0.62, armed = true) {
    if (!this.ready) return;
    if (this.smashed?.lastShot) this.smashed.hold(pressure, breakAt); // 🎚️ (a shot just fired by this trigger: its tail is held up or let down by it)
    const a = this.audio, t = a.currentTime;
    if (!this.squeezeVoice) {
      if (pressure < 0.03) return;
      const o = a.createOscillator(), g = a.createGain();
      o.type = 'sine'; g.gain.value = 0;
      o.connect(g).connect(this.output); o.start();
      this.squeezeVoice = { o, g };
    }
    const v = this.squeezeVoice, travel = unit(pressure / breakAt);
    v.o.type = travel > 0.9 && armed ? 'triangle' : 'sine';
    v.o.frequency.setTargetAtTime(330 * 2 ** travel, t, 0.02);
    v.g.gain.setTargetAtTime(armed && pressure >= 0.03 ? (0.006 + 0.02 * travel) * MASTER : 0, t, 0.03);
  }
  // Oskiewar's park tuned the monowheel to the music every eight beats.
  wheelMotor(board, grounded, beat = 0) {
    const a = this.audio, speed = Math.abs(board?.speed || 0);
    let voice = this.wheelMotorVoice;
    if (!this.ready || !grounded || !board || board.type === 'skateboard' || speed < (voice ? .12 : .28)) {
      if (voice) {
        voice.gain.gain.setTargetAtTime(0, a.currentTime, .015);
        voice.osc.stop(a.currentTime + .09);
        this.wheelMotorVoice = null;
      }
      return;
    }
    const t = a.currentTime;
    if (!voice) {
      const osc = a.createOscillator(), gain = a.createGain();
      gain.gain.value = 0;
      osc.frequency.value = 75;
      osc.connect(gain).connect(this.environmentOutput());
      osc.onended = () => { osc.disconnect(); gain.disconnect(); };
      osc.start();
      this.wheelMotorVoice = voice = { osc, gain };
    }
    const note = [33, 29, 36, 31][Math.floor(beat / 8) % 4] + (board.turbo ? 12 : 0);
    voice.osc.frequency.setTargetAtTime(440 * 2 ** ((note - 69) / 12), t, .125);
    const level = (.002 + .005 * Math.sqrt(Math.min(1, speed / 32))) * Math.min(1, (speed - .12) / .9);
    voice.gain.gain.setTargetAtTime(level, t, .035);
  }
  prepareBoardRev() {
    if (this.boardRevBuffer || this.boardRevLoading || !this.audio || performance.now() < (this.boardRevRetry || 0)) return;
    this.boardRevLoading = fetch(new URL('./sounds/board-rev.wav', import.meta.url))
      .then(async response => {
        if (!response.ok) throw new Error('board rev unavailable');
        this.boardRevBuffer = await this.audio.decodeAudioData(await response.arrayBuffer());
      })
      .catch(() => { this.boardRevRetry = performance.now() + 10000; })
      .finally(() => { this.boardRevLoading = null; });
  }
  boardRev(board = null, grounded = false) {
    if (board && this.ready) this.prepareBoardRev();
    const a = this.audio, v = this.boardRevVoice;
    if (!board?.crouched || !grounded || !this.ready || !this.boardRevBuffer) {
      if (!v) return;
      const t = a.currentTime;
      holdGain(v.gain.gain, t);
      v.gain.gain.linearRampToValueAtTime(0, t + .095);
      v.source.playbackRate.setTargetAtTime(.53, t, .043);
      v.source.stop(t + .1);
      this.boardRevVoice = null;
      return;
    }
    const t = a.currentTime;
    const speed = Math.min(1, Math.abs(board.speed || 0) / 19);
    const pitch = 1.04 + .48 * speed + (board.turbo ? .08 : 0);
    if (v) {
      if (Math.abs(pitch - v.pitch) > .015) {
        v.source.playbackRate.setTargetAtTime(pitch, t, .16);
        v.pitch = pitch;
      }
      return;
    }
    const source = a.createBufferSource(), gain = a.createGain();
    source.buffer = this.boardRevBuffer;
    source.loop = true;
    source.playbackRate.setValueAtTime(.55 + .12 * speed, t);
    source.playbackRate.setTargetAtTime(pitch, t, .16);
    gain.gain.setValueAtTime(0, t);
    gain.gain.setTargetAtTime(.29, t, .025);
    source.connect(gain).connect(this.environmentOutput());
    source.onended = () => { source.disconnect(); gain.disconnect(); };
    this.boardRevVoice = { source, gain, pitch };
    source.start(t);
  }
  prepareJungle() {
    if (!this.audio || this.roars || this.roarLoading || performance.now() < (this.roarRetry || 0)) return;
    this.roarLoading=fetch(new URL('./sounds/jungle-roar.mp3',import.meta.url))
      .then(response=>{
        if (!response.ok) throw Error('Jungle audio unavailable');
        return response.arrayBuffer();
      })
      .then(bytes=>this.audio.decodeAudioData(bytes))
      .then(buffer=>{ this.roars=buffer; })
      .catch(()=>{ this.roarRetry=performance.now()+10000; })
      .finally(()=>{ this.roarLoading=null; });
  }
  jungleRoar(kind,place) {
    if (!this.ready) return;
    const panther=kind==='panther';
    // Never play a late warning. Use a short growl on a cold download.
    if (!this.roars) {
      this.noise(.47,{place,from:530,to:108,volume:.18});
      this.voice(panther ? 117 : 83,.48,{place,slide:.62,volume:.075,type:'sawtooth'});
      return;
    }
    // Two calls in the same take. A sharp bark for the panther and
    // the longer, lower roar for the tiger.
    const audio=this.audio, now=audio.currentTime;
    const [offset,length,pitch]=panther ? [0,.76,1.09] : [.98,1.55,.89];
    const rate=pitch*(this.rate || 1), end=now+length/rate;
    const out=this.effectOutput(place,end+.02,8,this.output,1.05);
    if (!out) return;
    const source=audio.createBufferSource(), gain=audio.createGain();
    source.buffer=this.roars;
    source.playbackRate.value=rate;
    gain.gain.setValueAtTime(0,now);
    gain.gain.linearRampToValueAtTime(.56*MASTER,now+.015);
    gain.gain.setValueAtTime(.56*MASTER,end-.11);
    gain.gain.linearRampToValueAtTime(0,end);
    source.connect(gain).connect(out);
    retire(source,gain);
    source.start(now,offset);
    source.stop(end);
  }
  prepareRack() {
    if (!this.audio || this.rackLoading || performance.now() < (this.rackRetry || 0)) return;
    this.rackBuffers ||= new Map();
    if (this.rackBuffers.size === 2) return;
    this.rackLoading = Promise.all(['pipes', 'grate'].filter(key => !this.rackBuffers.has(key)).map(async key => {
      const response = await fetch(new URL(`./sounds/${key}.mp3`, import.meta.url));
      if (!response.ok) throw new Error('rack audio unavailable');
      this.rackBuffers.set(key, await this.audio.decodeAudioData(await response.arrayBuffer()));
    })).catch(() => { this.rackRetry = performance.now() + 10000; }).finally(() => { this.rackLoading = null; });
  }
  rackShot(arp, scatter, at, dyn, when = this.audio?.currentTime) {
    if (!this.ready) return;
    const buffer = this.rackBuffers?.get(scatter ? 'grate' : 'pipes');
    if (!buffer) return this.shot(arp, scatter, at, dyn);
    const auto = Number.isFinite(arp), audio = this.audio, now = Math.max(audio.currentTime, when);
    const src = audio.createBufferSource(), gain = audio.createGain();
    const rate = (this.rate || 1) * (auto ? 1.4 * 2 ** ([0, 3, 7, 3][arp % 4] / 12) : 1);
    const duration = auto ? Math.min(0.28, buffer.duration / rate) : buffer.duration / rate;
    const out = this.effectOutput(at, now + duration, 4);
    if (!out) return;
    src.buffer = buffer;
    src.playbackRate.value = rate;
    gain.gain.value = (auto ? 0.22 : 0.52) * (0.65 + 0.35 * (dyn?.speed ?? 1));
    gain.gain.setValueAtTime(gain.gain.value, now + duration * (auto ? 0.48 : 0.9));
    gain.gain.linearRampToValueAtTime(0, now + duration);
    src.connect(gain).connect(out);
    retire(src, gain);
    src.start(now);
    src.stop(now + duration);
  }
  nade(effect, at) {
    if (effect === 'smoke') this.noise(.65, { place: at, volume: .065, from: 1800, to: 480 });
    if (effect === 'flash') this.voice(530, .26, { place: at, volume: .065, type: 'sine', slide: .72 });
    if (effect === 'bang') {
      this.voice(100, .42, { place: at, volume: .16, type: 'sine', slide: .45 });
      this.noise(.17, { place: at, volume: .08, from: 780, to: 190 });
    }
  }
  balloonPop(at) {
    this.noise(0.085, { place: at, volume: 0.13, from: 3400, to: 520 });
    this.voice(280, 0.12, { place: at, type: 'sine', slide: 0.22, volume: 0.13 });
  }
  stopScream(key, release) {
    if (!this.screams) return;
    if (key === undefined) { for (const id of this.screams.keys()) this.stopScream(id); return; }
    const voice = this.screams.get(key);
    if (!voice) return;
    this.screams.delete(key);
    const { src, gain } = voice, t = this.audio.currentTime;
    const fade = release ?? (voice.tones ? .32 : .09), end = t + fade;
    // A linear ramp after cancelling an active target can jump straight
    // to zero in Chromium. Follow it with another target at the handoff.
    for (const node of [gain, voice.spark]) {
      if (!node) continue;
      holdGain(node.gain, t);
      node.gain.setTargetAtTime(0, t, fade / 7);
    }
    for (const source of voice.tones || [src]) source.stop(end);
    voice.air?.stop(end);
  }
  waterAt(wet) {
    if (!this.wetGain || wet === this.lastWater) return;
    this.lastWater = wet;
    const t = this.audio.currentTime;
    this.wetFilter.frequency.setTargetAtTime(1500 - 850 * wet, t, 0.08);
    this.wetGain.gain.setTargetAtTime(0.7 * wet, t, 0.06);
    this.dryGain.gain.setTargetAtTime(1 - wet, t, 0.06);
  }
  // The hum and breath share one envelope from splash through touchdown.
  // Keep the oscillators running across the change of lives.
  seaHum(key, at, sunk, altitude = null, falling = null) {
    this.screams ||= new Map();
    let voice = this.screams.get(key);
    if (!voice?.tones) {
      this.stopScream(key, .18);
      const a = this.audio, t = a.currentTime;
      const gain = a.createGain(), out = this.positionedOutput(at, 8);
      gain.gain.setValueAtTime(0, t);
      gain.gain.linearRampToValueAtTime(.034 * MASTER, t + .28);
      gain.gain.setTargetAtTime(.023 * MASTER, t + .34, .46);
      gain.connect(out);
      const throat = a.createGain();
      throat.connect(gain);
      const tones = [1, .34, .14].map((level, i) => {
        const o = a.createOscillator(), partial = a.createGain();
        o.frequency.setValueAtTime(147 * (i+1), t);
        o.frequency.exponentialRampToValueAtTime(110 * (i+1), t + .55);
        partial.gain.value = level;
        o.connect(partial).connect(throat);
        o.start(t);
        return o;
      });
      const air = a.createBufferSource(), band = a.createBiquadFilter(), breath = a.createGain();
      air.buffer = this.goreNoise();
      air.loop = true;
      band.type = 'bandpass';
      band.Q.value = .78;
      band.frequency.value = 460;
      breath.gain.value = .08;
      air.connect(band).connect(breath).connect(gain);
      air.start(t, Math.random());
      tones[0].onended = () => {
        gain.disconnect();
        this.releasePositioned(out);
        voice.spark?.disconnect();
        this.releasePositioned(voice.source);
      };
      voice = { tones, gain, out, throat, air, band, breath };
      this.screams.set(key, voice);
    }
    const { pull, rush } = returnMotion(sunk, altitude);
    const t = this.audio.currentTime;
    // Leave space for the last bubbles and the ring warning. A little
    // filtered air follows the stones as the hum drops by an octave.
    const landing = altitude == null ? 0 : 1-rush;
    const sweep = altitude == null ? 0 : Math.max(0, 1-Math.abs(altitude-4)/4);
    voice.band.frequency.setTargetAtTime(460 - 140*pull + 520*rush + 420*sweep, t, .075);
    voice.breath.gain.setTargetAtTime(.08 + .05*pull + .16*rush + .12*sweep, t, .08);
    voice.throat.gain.setTargetAtTime(1 - .25*pull - .48*rush - .3*landing, t, .12);
    if (altitude != null) for (const tone of voice.tones) {
      tone.detune.setTargetAtTime(-1200*landing, t, .075);
    }
    // Only the upper sine travels with the bright tip.
    if (falling) {
      const form = bodyForm(altitude), tip = emitter(falling, form);
      if (!voice.spark && form < 1 && validPoint(tip)) {
        voice.spark = this.audio.createGain();
        voice.spark.gain.value = 0;
        voice.source = this.positionedOutput(tip, 2);
        voice.tones[2].connect(voice.spark);
        voice.spark.connect(voice.source);
      }
      if (voice.spark) {
        voice.spark.gain.setTargetAtTime(.005 * MASTER * Math.sin(Math.PI*form)**2, t, .045);
        if (voice.source.positionX && validPoint(tip)) {
          this.spatial.focus(voice.source, this.spatial.distance(tip));
          for (const axis of ['x','y','z'])
            voice.source['position'+axis.toUpperCase()].setTargetAtTime(tip[axis], t, .018);
        }
      }
    }
    if (voice.out.positionX && validPoint(at)) {
      position(voice.out, at);
      this.spatial.focus(voice.out, this.spatial.distance(at));
    }
    return true;
  }
  landingBoom(place) {
    // A soft bounce, then the flatline notes in reverse.
    this.voice(128, .32, {place, type:'sine', volume:.034, slide:.62, sweep:.13, attack:.024});
    for (const [i, hz] of RETURN_NOTES.entries())
      this.voice(hz*.93, .55 + i*.13, {place, type:'sine', volume:.023 - i*.003,
        at:.035 + i*.105, attack:.036, slide:1/.93, sweep:.055});
  }
  // One centered strike with a bright attack and a softer, longer fundamental.
  releaseDing() {
    this.voice(880, .68, { type:'sine', volume:.055, attack:.003, bus:this.monitor });
    this.voice(2222, .23, { type:'sine', volume:.016, attack:.002, bus:this.monitor });
  }
  // 🎚️ What is played by hand or foot (the rail bells, the piano in the walkway) has a lane of its own (2026-12-19, @jeffrey: "make sure the bells and sounds all mix well / and dont cut off / im hearing weird cut offs"). It does not go through the room's air, which dips at every heartbeat and is ducked at a headshot: a long tail was heard to stop and come back. A compressor holds many hands together under the rest, so they do not drive the last limiter, which took the whole mix down with them.
  instrumentOutput() {
    if (!this.instruments) {
      const a = this.audio, squeeze = a.createDynamicsCompressor();
      Object.assign(squeeze.threshold, {value:-22}); Object.assign(squeeze.knee, {value:14}); Object.assign(squeeze.ratio, {value:3.5});
      Object.assign(squeeze.attack, {value:.006}); Object.assign(squeeze.release, {value:.28});
      this.instruments = a.createGain();
      this.instruments.connect(squeeze).connect(this.output);
      this.struck = new Map();
    }
    return this.instruments;
  }
  // One strike of one thing (`key`) at a place: what is handed back plays a tone into it. The same thing struck again does not stop what still rings of it; that is eased to half, each time, so a roll on one bell stays one bell loud.
  // 🧮 What it costs is kept small (2026-12-19, @jeffrey: "so many sounds kills the sound engine"). A run round the piano was a new head-shaped panner and four oscillators a key, each for seconds: dozens of panners and a hundred oscillators at once. Now a place has one plain panner, kept; no more than STRUCK strikes ring at once, and two of one thing; the oldest is faded in a blink and its oscillators are stopped, not left to run silent.
  strike(key, at, seconds) {
    const a = this.audio, t = a.currentTime, out = this.instrumentOutput(), STRUCK = 10;
    const end = (s, fade) => {
      if (fade) { s.gain.gain.cancelScheduledValues(t); s.gain.gain.setTargetAtTime(0, t, .012); for (const o of s.tones) try { o.stop(t + .07); } catch {} s.until = t + .08; }
      else s.gain.disconnect();
    };
    const live = this.strikes = (this.strikes || []).filter(s => s.until > t || end(s, false));
    const ringing = live.filter(s => !s.fading), same = ringing.filter(s => s.key === key);
    for (const s of same) { s.level *= .5; s.gain.gain.setTargetAtTime(s.level, t, .045); }
    const drop = same.slice(0, -1), others = ringing.filter(s => !drop.includes(s));
    drop.push(...others.slice(0, Math.max(0, others.length - (STRUCK - 1))));
    for (const s of drop) { s.fading = true; end(s, true); }
    let panner = this.struck.get(key);
    if (!panner) {
      panner = this.positionedOutput(at, 5, out, 'equalpower');
      if (panner !== out && panner !== this.silent) this.struck.set(key, panner);
    }
    const gain = a.createGain(), tones = [];
    gain.connect(panner);
    const struck = {key, gain, tones, level:1, until:t + seconds + .05,
      play: (hz, duration, options) => { const o = this.voice(hz, duration, {...options, bus:gain}); if (o) tones.push(o); }};
    live.push(struck);
    return struck;
  }
  // Soft mallet on stone. Let the octave carry low notes on tiny speakers,
  // then let the fifth above it die out first. A skate across the court
  // must never steal a held piano voice or leave a panner for every stone.
  stone(cell, strength, local = false) {
    if (!this.ready || !(strength > 0)) return;
    const a=this.audio, t=a.currentTime, out=this.instrumentOutput();
    const active=this.stoneNotes ??= new Set();
    if (active.size >= 9) {
      const first=active.values().next().value;
      const oldest=Array.from(active).find(n=>!n.local) || (local && first);
      if (!oldest) return;
      active.delete(oldest);
      oldest.gain.gain.setTargetAtTime(0,t,.014);
      for (const o of oldest.tones) o.stop(t+.07);
    }
    const pan=this.positionedOutput(cell,4,out,'equalpower');
    const gain=a.createGain(), tones=[], strike={gain,tones,local};
    active.add(strike);
    gain.connect(pan);
    const hz=hzOf(stoneMidi(cell.step)), high=cell.step/23;
    const low=unit((180-hz)/125);
    const level=(.012+.019*unit(strength))*(1-.45*high)*(local ? 1 : .78);
    const sound=(ratio, amplitude, decay, attack) => {
      const osc=this.voice(hz*ratio,decay,{volume:level*amplitude, type:'sine', bus:gain, attack});
      tones.push(osc);
    };
    sound(1,1-.29*low,1.95-.65*high,.012);
    sound(2,.28+.55*low,.95-.34*high,.007);
    sound(3,.115+.31*low,.48-.21*high,.004);
    tones[0].onended=()=>{
      active.delete(strike);
      gain.disconnect();
      if (pan!==out && pan!==this.silent) pan.disconnect();
    };
  }
  // (🎐 `hand`: rung by a hand on its cord, bell-grip.mjs: on the players' own lane, louder than the wind's, and brighter the harder it is struck.)
  windBell(at, step, strength, hand = false) {
    if (!this.ready || !(strength > 0)) return;
    const hz = note(step), volume = hand ? .02 + .06*unit(strength)**1.5 : .012 + .026*unit(strength);
    if (hand) {
      const { play } = this.strike('bell:' + (((step % 5) + 5) % 5), at, 2.4);
      play(hz, 2.4, {type:'sine', volume, attack:.006});
      play(hz*1.003, 1.6, {type:'sine', volume:volume*.37, attack:.008});
      play(hz*2.71, .5, {type:'sine', volume:volume*(.24 + .14*unit(strength)), attack:.003});
      return;
    }
    const bus = this.effectOutput(at, this.audio.currentTime + 3.25 / (this.rate || 1) + .02, 5, this.environmentOutput());
    if (!bus) return;
    // A slowly beating pair under the short, inharmonic attack of the rim.
    this.voice(hz, 3.25, {type:'sine', bus, volume, attack:.006});
    this.voice(hz*1.003, 2.1, {type:'sine', bus, volume:volume*.37, attack:.008});
    this.voice(hz*2.71, .66, {type:'sine', bus, volume:volume*.24, attack:.003});
  }
  midlifeChime() {
    if (!this.ready) return;
    const bus = this.environmentOutput();
    // Two little bubbles just before the ring closes.
    this.voice(392, .28, {bus, type:'sine', volume:.025, attack:.024, slide:1.26, sweep:.065});
    this.voice(554, .46, {bus, type:'sine', volume:.021, attack:.032, slide:1.19, sweep:.075, at:.14});
  }

  waterCry(key, p) {
    if (p?.alive && p.reborn && p.skyEntry && this.ready)
      return this.seaHum(key, key === 'own' ? null : p, 1, p.y - CFG.eyeHeight, p);
    if (p?.alive && p.swimming && p.seaTicks && this.ready)
      return this.seaHum(key, key === 'own' ? null : p, sinkPhase(p));
    if (p?.drowned && this.ready && this.screams?.get(key)?.tones)
      return this.seaHum(key, key === 'own' ? null : p, 1);
    const voice = this.screams?.get(key);
    if (!voice || !p?.alive || !p.swimming) return false;
    const t = this.audio.currentTime;
    voice.wetAt ??= t;
    return t - voice.wetAt < 1.4;
  }
  otherFalls(players, ownSeat, drop, ship = false, sideBowl = false) {
    for (const i of this.skyDrops?.keys() || []) {
      if (!ship || !players?.[i]) this.skyDrops.delete(i);
    }
    for (const key of this.screams?.keys() || []) {
      if (key !== 'own' && (key === ownSeat || !players?.[key])) this.stopScream(key);
    }
    for (let i = 0; i < (players?.length || 0); i++) {
      const p = players[i];
      if (ship && p?.alive && p.skyEntry) {
        (this.skyDrops ??= new Map()).set(i, p.life);
      } else if (this.skyDrops?.has(i)) {
        if (ship && p?.alive && p.onGround && this.skyDrops.get(i) === p.life)
          this.landingBoom(i === ownSeat ? null : p);
        this.skyDrops.delete(i);
      }
      if (i === ownSeat || !p) continue;
      const depth = fallDepth(p, drop, ship, sideBowl);
      if (depth !== null) this.fallScream(depth, i, p, -p.vy, !!p.swimming);
      else if (!this.waterCry(i, p)) this.stopScream(i);
    }
  }
  // A little upward catch, then a slide to A as the ground approaches.
  // Hold one sine per falling body, fading to a murmur on long drops.
  fallScream(depth, key = 'own', at = null, speed = 8, sinking = false) {
    if (!this.ready) return false;
    if (depth === null) {
      this.stopScream(key);
      return false;
    }
    if (sinking) return this.seaHum(key, at, depth);
    if (this.screams?.get(key)?.tones) this.stopScream(key);
    this.screams ||= new Map();
    let voice = this.screams.get(key);
    const a = this.audio, t = a.currentTime;
    if (!voice) {
      const src = a.createOscillator(), gain = a.createGain(), out = this.positionedOutput(at, 8);
      const yelp = speed >= YELP_SPEED, pitch = note(Math.floor(Math.random()*3));
      src.type = 'sine';
      src.frequency.value = pitch;
      src.detune.setValueAtTime(0, t);
      src.detune.linearRampToValueAtTime(yelp ? 300 : 180, t + .085);
      src.detune.setTargetAtTime(0, t + .085, .075);
      gain.gain.setValueAtTime(0, t);
      gain.gain.linearRampToValueAtTime((yelp ? .037 : .031) * MASTER, t + .055);
      gain.gain.setTargetAtTime(.009 * MASTER, t + .11, .34);
      src.connect(gain).connect(out);
      src.onended = () => { gain.disconnect(); this.releasePositioned(out); };
      src.start(t);
      voice = { src, gain, out, pitch, yelp };
      this.screams.set(key, voice);
    }
    if (voice.out.positionX && validPoint(at)) {
      position(voice.out, at);
      this.spatial.focus(voice.out, this.spatial.distance(at));
    }
    voice.src.frequency.setTargetAtTime(voice.pitch + (220 - voice.pitch) * ease(depth), t, .06);
    return true;
  }
  // A jump's short voiced "hup" goes up with the body.
  // (`at`: where in the world, for anyone else's jump: otherHops. Your own is in your head.)
  hop(at = null, pad) {
    if (!this.ready) return;
    const a = this.audio, t = a.currentTime, out = this.effectOutput(at, t + .13, 3);
    if (!out) return;
    const o = a.createOscillator(), g = a.createGain(), f = 250 * (0.97 + Math.random() * 0.06);
    o.type = 'sawtooth';
    o.frequency.setValueAtTime(f, t);
    o.frequency.exponentialRampToValueAtTime(f * 1.55, t + 0.085);
    g.gain.setValueAtTime(0.0001, t);
    g.gain.exponentialRampToValueAtTime(0.045 * MASTER * this.takeoffLevel(pad), t + 0.01);
    g.gain.exponentialRampToValueAtTime(0.0001, t + 0.11);
    for (const [hz, q, level] of [[520, 5, 1], [980, 7, 0.55], [2400, 9, 0.18]]) {
      const band = a.createBiquadFilter(), lift = a.createGain();
      band.type = 'bandpass'; band.frequency.setValueAtTime(hz, t); band.frequency.linearRampToValueAtTime(hz * 1.25, t + 0.09); band.Q.value = q; lift.gain.value = level;
      o.connect(band).connect(lift).connect(g);
    }
    g.connect(out);
    retire(o, g);
    o.start(t); o.stop(t + 0.13);
  }
  // Hear the second press once, even when both jumps arrive in one snapshot.
  otherHops(players, ownSeat) {
    const was = (this.jumpPhase ||= new Map());
    if (!players) { was.clear(); return; }
    for (let i = 0; i < players.length; i++) {
      const p = players[i];
      if (i === ownSeat || !p?.alive) { was.delete(i); continue; }
      const prev = was.get(i);
      const phase = p.swimming || p.bike ? 'other' : p.onGround || p.boat ? 'ground' :
        p.airJump === false ? 'double' : 'air';
      if (prev && phase === 'double' && prev !== phase) this.doubleJump({ x: p.x, y: p.y, z: p.z });
      else if (prev === 'ground' && phase === 'air' && p.vy > 4) this.hop({ x: p.x, y: p.y, z: p.z });
      was.set(i, phase);
    }
  }
  // 🎱 Two heads knock together: a short wooden clack, where they met.
  headBump(at) {
    if (!this.ready) return;
    const out = this.effectOutput(at, this.audio.currentTime + .09);
    if (!out) return;
    const a = this.audio, t = a.currentTime, o = a.createOscillator(), g = a.createGain();
    o.type = 'square';
    o.frequency.setValueAtTime(420, t);
    o.frequency.exponentialRampToValueAtTime(160, t + 0.05);
    g.gain.setValueAtTime(0.0001, t);
    g.gain.exponentialRampToValueAtTime(0.12 * MASTER, t + 0.004);
    g.gain.exponentialRampToValueAtTime(0.0001, t + 0.07);
    o.connect(g).connect(out);
    retire(o, g);
    o.start(t);
    o.stop(t + 0.09);
  }
  // ✊✊ Both closed: the world is held. A fifth, one note in each ear, and a low one under them.
  hold() {
    this.voice(196, 0.22, { volume: 0.05, pan: -0.9 });
    this.voice(294, 0.22, { volume: 0.05, pan: 0.9 });
    this.voice(98, 0.3, { volume: 0.04, type: 'sine' });
  }
  // ✊ A hand closes or opens (in a headset): a short note in that hand's own ear, the left lower than the right.
  fist(side, closed) {
    const pan = side === 'left' ? -0.9 : 0.9, base = side === 'left' ? 196 : 294;
    this.voice(closed ? base : base * 1.5, closed ? 0.09 : 0.06, { volume: closed ? 0.045 : 0.02, type: closed ? 'triangle' : 'sine', slide: closed ? 0.7 : 1.2, pan });
  }
  towerLevel() {
    const radio = this.radios?.get('tower');
    if (!radio?.playing) return 0;
    radio.meter.getFloatTimeDomainData(radio.samples);
    let energy = 0;
    for (const sample of radio.samples) energy += sample * sample;
    return Math.min(1, 5 * Math.sqrt(energy / radio.samples.length));
  }
  // 〰️ The tower's waveform as it plays (2026-12-02, @jeffrey: "a more accurate visualization to the audio im hearing"): `n` points, a pair to
  // each column of the window, the column's highest sample then its lowest, so the drawn line covers every sample and none is dropped.
  // The window starts where the signal crosses zero rising (it stands still on a held note instead of sliding), and the level is scaled
  // by the loudest the station has been lately, not boosted into a clip. Nothing playing, null.
  towerWave(n = 192) {
    const radio = this.radios?.get('tower');
    this.towerPressure = 0;
    if (!radio?.playing) return null;
    radio.meter.getFloatTimeDomainData(radio.samples);
    const s = radio.samples, span = s.length >> 1, cols = n >> 1, out = new Float32Array(cols * 2);
    let from = 0;
    for (let i = 1; i < s.length - span; i++) if (s[i - 1] < 0 && s[i] >= 0) { from = i; break; }
    let loud = 0;
    for (let i = from; i < from + span; i++) loud = Math.max(loud, Math.abs(s[i]));
    radio.peak = Math.max(loud, (radio.peak || 0) * 0.997); // (slow to come back up: a quiet stretch draws thin)
    const gain = 0.9 / Math.max(0.06, radio.peak), step = span / cols;
    // Cone travel follows the most recent signed pressure, independent of the
    // ribbon's phase-locked window. Average two milliseconds to favor the bass.
    const tail = Math.min(s.length, Math.max(1, Math.round(this.audio.sampleRate * .002)));
    let pressure = 0;
    for (let j = s.length - tail; j < s.length; j++) pressure += s[j];
    this.towerPressure = Math.max(-1, Math.min(1, pressure / tail * gain));
    for (let c = 0; c < cols; c++) {
      let hi = -Infinity, lo = Infinity;
      for (let j = from + Math.floor(c * step), end = from + Math.floor((c + 1) * step); j < end; j++) { if (s[j] > hi) hi = s[j]; if (s[j] < lo) lo = s[j]; }
      out[2 * c] = Math.max(-1, Math.min(1, hi * gain));
      out[2 * c + 1] = Math.max(-1, Math.min(1, lo * gain));
    }
    return out;
  }
  // Read the selected receiver after its volume control, before HRTF folds it to mono.
  radioWave(radio, now, hz) {
    if (!radio?.playing || !radio.volume || !this.ready) return null;
    let scope = radio.scope;
    if (!scope) {
      const splitter = this.audio.createChannelSplitter(2);
      radio.level.connect(splitter);
      const meters = [0, 1].map(channel => {
        const meter = this.audio.createAnalyser();
        meter.fftSize = 512;
        splitter.connect(meter, channel);
        return meter;
      });
      scope = radio.scope = { splitter, meters, samples: meters.map(m => new Float32Array(m.fftSize)),
        channels: meters.map(() => new Int8Array(96)), at: -Infinity, revision: 0, audible: false };
    }
    if (now - scope.at < 1000 / hz) return scope.audible ? scope : null;
    scope.at = now;
    scope.meters.forEach((m, i) => m.getFloatTimeDomainData(scope.samples[i]));
    const [left, right] = scope.samples, span = left.length / 2;
    // Trigger both channels together, using the stronger channel as the reference.
    const peaks = scope.samples.map(s => s.reduce((peak, v) => Math.max(peak, Math.abs(v)), 0));
    const reference = peaks[0] >= peaks[1] ? left : right;
    let start = 0;
    for (let i = 1; i < span; i++) if (reference[i - 1] < 0 && reference[i] >= 0) { start = i; break; }
    scope.peak = Math.max(...peaks, (scope.peak || 0) * .96);
    const gain = 15 / Math.max(.15, scope.peak);
    let changed = false, audible = false;
    for (let ear = 0; ear < 2; ear++) {
      const samples = scope.samples[ear], trace = scope.channels[ear], cols = trace.length / 2;
      for (let col = 0; col < cols; col++) {
        const end = start + Math.floor((col + 1) * span / cols);
        let j = start + Math.floor(col * span / cols), lo = samples[j], hi = lo;
        while (++j < end) { lo = Math.min(lo, samples[j]); hi = Math.max(hi, samples[j]); }
        lo = Math.round(lo * gain); hi = Math.round(hi * gain);
        if (lo || hi) audible = true;
        if (trace[col * 2] !== hi || trace[col * 2 + 1] !== lo) changed = true;
        trace[col * 2] = hi; trace[col * 2 + 1] = lo;
      }
    }
    if (changed) scope.revision++;
    scope.audible = audible;
    return audible ? scope : null;
  }
  stopRadio(speaker = 'wrist') {
    const radio = this.radios?.get(speaker);
    if (!radio) return;
    this.radios.delete(speaker);
    sightDrop('radio:' + speaker);
    radio.abort.abort();
    for (const source of radio.sources) { source.stop(); source.disconnect(); }
    radio.meter?.disconnect();
    radio.scope?.splitter.disconnect();
    radio.scope?.meters.forEach(meter => meter.disconnect());
    radio.ear?.disconnect();
    radio.wide?.out.disconnect();
    radio.level.disconnect();
    this.spatial.release(radio.pan);
    radio.pan.disconnect();
  }
  // 🎧 Headphones on (phones.mjs): the wrist radio leaves the room. No panner folding it to one point by the watch: it goes straight into both ears, `PHONES.gain` louder, spread wide (widener) and with its bass up. Taken off, it goes back to the watch.
  phones(on) {
    on = !!on;
    if (this.phonesOn === on) return;
    this.phonesOn = on;
    const radio = this.radios?.get('wrist');
    if (radio) this.wire(radio);
  }
  wire(radio) {
    const on = !!this.phonesOn, a = this.audio;
    if (radio.wired === on) return;
    if (radio.wired !== undefined) radio.level.disconnect(on ? radio.pan : radio.wide.in);
    if (on) radio.level.connect((radio.wide ||= this.widener()).in);
    else radio.level.connect(radio.pan);
    radio.wired = on;
    radio.level.gain.setTargetAtTime(.42 * radio.volume * (on ? PHONES.gain : 1), a.currentTime, .05);
  }
  // ↔️ Wider stereo: mid and side apart, the side pushed by `PHONES.wide`, and since most broadcasts are mono (no side at all) a copy of the mid a few milliseconds late and above the bass added to one ear and taken from the other. Mono still sums back to the mid.
  widener() {
    const a = this.audio, node = (gain, mono = true) => { const g = a.createGain(); g.gain.value = gain; if (mono) { g.channelCount = 1; g.channelCountMode = 'explicit'; } return g; };
    const split = a.createChannelSplitter(2), merge = a.createChannelMerger(2);
    const mid = node(.5), side = node(.5 * PHONES.wide), flip = node(-1), spread = node(1), back = node(-1), haas = node(.5);
    split.connect(mid, 0); split.connect(mid, 1);
    split.connect(side, 0); split.connect(flip, 1); flip.connect(side);
    const high = a.createBiquadFilter(); high.type = 'highpass'; high.frequency.value = 220;
    const late = a.createDelay(.05); late.delayTime.value = .013;
    mid.connect(high).connect(late).connect(haas).connect(spread);
    side.connect(spread);
    mid.connect(merge, 0, 0); mid.connect(merge, 0, 1);
    spread.connect(merge, 0, 0); spread.connect(back).connect(merge, 0, 1);
    const bass = a.createBiquadFilter(); bass.type = 'lowshelf'; bass.frequency.value = 140; bass.gain.value = 5;
    const input = node(1, false); input.channelCount = 2; input.channelCountMode = 'explicit';
    input.connect(split);
    merge.connect(bass).connect(this.pulseMusic);
    return { in: input, out: bass };
  }
  // 🎚️ How loud the wrist radio is in the headphones now, 0 to 1 (its RMS after the wrist's volume): what warps the wearer's head (phones.mjs). Nothing on, or no headphones, 0.
  phonesLevel() {
    const radio = this.radios?.get('wrist');
    if (!this.phonesOn || !radio?.playing || !radio.volume) return 0;
    if (!radio.ear) {
      radio.ear = this.audio.createAnalyser();
      radio.ear.fftSize = 1024;
      radio.earSamples = new Float32Array(radio.ear.fftSize);
      radio.level.connect(radio.ear);
    }
    radio.ear.getFloatTimeDomainData(radio.earSamples);
    let energy = 0;
    for (const v of radio.earSamples) energy += v * v;
    return Math.min(1, 2.2 * Math.sqrt(energy / radio.earSamples.length));
  }
  // 🌊 The wrist radio blaring from the watch (no headphones): how loud and how much bass, 0 to 1, to warble the air about the wrist as headphones do about the head (view.mjs; 2026-12-05, @jeffrey: "can we warble the space of the wrist when the radio blares from there just like we do headphones?"). null when it is not playing there.
  wristBlare() {
    const radio = this.radios?.get('wrist');
    if (this.phonesOn || !radio?.playing || !radio.volume) return null;
    if (!radio.ear) {
      radio.ear = this.audio.createAnalyser();
      radio.ear.fftSize = 1024;
      radio.earSamples = new Float32Array(radio.ear.fftSize);
      radio.level.connect(radio.ear);
    }
    radio.ear.getFloatTimeDomainData(radio.earSamples);
    let energy = 0;
    for (const v of radio.earSamples) energy += v * v;
    radio.earBins ||= new Uint8Array(radio.ear.frequencyBinCount);
    radio.ear.getByteFrequencyData(radio.earBins);
    const lowest = Math.max(1, Math.round(160 / (this.audio.sampleRate / radio.ear.fftSize)));
    let low = 0;
    for (let i = 0; i < lowest; i++) low += radio.earBins[i];
    return { level: Math.min(1, 2.6 * Math.sqrt(energy / radio.earSamples.length)), bass: Math.min(1, low / lowest / 200) };
  }
  // 🌊 Each ear's loudness and the bass, 0 to 1, out of the headphones themselves (after the widener): what warbles the air at each side of the wearer's view (lens-host.mjs). null with no headphones on or nothing playing.
  phonesEars() {
    const radio = this.radios?.get('wrist');
    if (!this.phonesOn || !radio?.playing || !radio.volume || !radio.wide) return null;
    if (!radio.ears) {
      const a = this.audio, split = a.createChannelSplitter(2), ear = () => { const m = a.createAnalyser(); m.fftSize = 512; m.smoothingTimeConstant = .5; return m; };
      radio.ears = { left: ear(), right: ear(), split, wave: new Float32Array(512), bins: new Uint8Array(256) };
      radio.wide.out.connect(split);
      split.connect(radio.ears.left, 0);
      split.connect(radio.ears.right, 1);
    }
    const e = radio.ears, rms = (m) => {
      m.getFloatTimeDomainData(e.wave);
      let energy = 0;
      for (const v of e.wave) energy += v * v;
      return Math.min(1, 2.2 * Math.sqrt(energy / e.wave.length));
    };
    e.left.getByteFrequencyData(e.bins);
    const lowest = Math.max(1, Math.round(160 / (this.audio.sampleRate / 512))); // (the bins under ~160 Hz: the kick and the bass)
    let low = 0;
    for (let i = 0; i < lowest; i++) low += e.bins[i];
    return { left: rms(e.left), right: rms(e.right), bass: Math.min(1, low / lowest / 200) };
  }
  roomRadio(speaker, at, channel, volume = 1, destination = null) {
    const gain = (speaker === 'tower' ? .62 : .42) * volume;
    this.radios ||= new Map();
    const old = this.radios.get(speaker);
    if (!validPoint(at) || !channel || !this.ready || old?.channel !== channel) this.stopRadio(speaker);
    if (!validPoint(at) || !channel || !this.ready) return;
    const existing = this.radios.get(speaker);
    if (existing) {
      if (existing.volume !== volume) {
        existing.level.gain.setTargetAtTime(gain * (speaker === 'wrist' && this.phonesOn ? PHONES.gain : 1), this.audio.currentTime, .02);
        existing.volume = volume;
      }
      position(existing.pan, at);
      this.spatial.focus(existing.pan, this.spatial.distance(at), true);
      if (sightOpen()) heard('radio:' + speaker, 'radio', at, existing.playing ? .5 + .5 * volume : .2, { word: channel.label ? 'radio ' + channel.label : '', can: true }); // 👂
      return;
    }
    this.radioRetry ||= new Map();
    if ((this.radioRetry.get(speaker + channel.id) || 0) > performance.now()) return;
    const a = this.audio, pan = a.createPanner(), level = a.createGain();
    Object.assign(pan, { channelCount: 1, channelCountMode: 'explicit',
      distanceModel: 'inverse', refDistance: speaker === 'tower' ? 3 : speaker === 'episode-wrist' ? 1.5 : .7, rolloffFactor: 1.25 });
    position(pan, at);
    this.spatial.focus(pan, this.spatial.distance(at), true);
    // Duplicate mono broadcasts into L/R while retaining native stereo for the wrist scope.
    level.channelCount = 2; level.channelCountMode = 'explicit';
    level.gain.value = gain;
    pan.connect(destination || sightBus(a, 'radio:' + speaker, this.pulseMusic)); // 👂 (its own gain: sound-sight.mjs)
    const radio = { channel, pan, level, volume, abort: new AbortController(), sources: new Set(), playing: false };
    if (speaker === 'wrist') this.wire(radio); // 🎧 (to the watch, or with headphones on straight to the ears)
    else level.connect(pan);
    if (speaker === 'tower') {
      radio.meter = a.createAnalyser();
      radio.meter.fftSize = 2048; // (a window twice what is drawn: room to find where it crosses zero)
      radio.samples = new Float32Array(radio.meter.fftSize);
      level.connect(radio.meter);
    }
    this.radios.set(speaker, radio);
    let next = 0;
    import('./radio-stream.mjs').then(({ mixTimedMP3 }) =>
      mixTimedMP3(a, channel.url, radio.abort.signal, (buffer, offset, duration, utc) => {
        if (radio.abort.signal.aborted || a.state !== 'running') return;
        duration = Math.min(duration, buffer.duration - offset);
        if (duration <= 0) return;
        const timing = radioTiming(a, utc, this.clock(), next, duration, this.limiter?.bufferSize || 128);
        if (!timing) return;
        const source = a.createBufferSource();
        source.buffer = buffer;
        source.connect(level);
        radio.sources.add(source);
        source.onended = () => { radio.sources.delete(source); source.disconnect(); };
        source.playbackRate.value = timing.rate;
        source.start(timing.start, offset + timing.skip, duration - timing.skip);
        next = timing.start + (duration - timing.skip) / timing.rate;
        radio.playing = true;
      })).catch(() => {
        if (radio.abort.signal.aborted) return;
        this.radioRetry.set(speaker + channel.id, performance.now() + 4000);
        this.stopRadio(speaker);
      });
  }
  positionedOutput(at, refDistance = 2, output = this.output, panningModel = 'HRTF') {
    const a = this.audio;
    if (!at) return output;
    if (!validPoint(at)) return (this.silent ||= a.createGain());
    const distance = a.createPanner ? this.spatial.distance(at) : 0;
    if (distance < .05) {
      if (sightOpen()) heard(null, 'sound', at, .6);
      return output;
    }
    const p = a.createPanner();
    this.health.count('panners');
    Object.assign(p, { distanceModel:'inverse', refDistance, maxDistance:60, rolloffFactor:1.4 });
    position(p, at);
    if (panningModel === 'HRTF') this.spatial.focus(p, distance);
    p.connect(output);
    if (sightOpen()) heard(null, 'sound', at, .6, { node: p });
    return p;
  }
  // An owned output can be the shared mix itself at the listener's centre.
  releasePositioned(out) {
    if (!out?.panningModel) return;
    this.spatial.release(out);
    out.disconnect();
  }
  speakerTime(now) {
    return speakerTime(this.audio, this.limiter?.bufferSize || 128, now);
  }
  // 🗣️ A spoken line from a mouth that moves (client.mjs voxPlay): → { at(point), time(), stop() }. `time()` is the seconds said so far, -1 once it is over.
  // A mouth within half a metre of the ear (your own, through your own eyes) is heard in the head, with no side to it.
  // An update belongs to the screen. Keep it centered through camera jumps
  // and out of the room recording, with the same limiter and master volume.
  speech(buffer, at = null, { spatial = true, volume = 1, refDistance = 3, when, stress } = {}) {
    if (!this.ready || !buffer) return null;
    const a = this.audio, src = a.createBufferSource(), gain = a.createGain(), pan = spatial && a.createPanner ? a.createPanner() : null;
    let over = false;
    // Start the pickup early enough for the first word to land with the
    // bowl harmonies. Chat still travels through the moving room mix.
    const began = when ?? (stress == null ? a.currentTime + .03 : harmonyTime(this, a.currentTime + stress) - stress);
    src.buffer = buffer;
    gain.gain.value = 0.9 * MASTER * volume;
    if (pan) Object.assign(pan, { distanceModel: 'inverse', refDistance, maxDistance: 80, rolloffFactor: 1.2 });
    const place = (p) => {
      if (!pan) return;
      const L = a.listener, ear = { x: L.positionX ? L.positionX.value : NaN, y: L.positionY ? L.positionY.value : NaN, z: L.positionZ ? L.positionZ.value : NaN };
      if (!validPoint(p) || (validPoint(ear) && Math.hypot(p.x - ear.x, p.y - ear.y, p.z - ear.z) < 0.5)) p = validPoint(ear) ? ear : { x: 0, y: 0, z: 0 };
      position(pan, p);
      this.spatial.focus(pan, this.spatial.distance(p), true, .5, .55);
    };
    place(at);
    src.connect(gain);
    if (!spatial) {
      // The fallback limiter splits discrete channels. Upmix a mono
      // announcement first so a right-only speaker also gets the line.
      gain.channelCountMode = 'explicit';
      gain.channelCount = 2;
      gain.connect(when == null ? this.monitor : this.speakerMix);
    } else {
      // Scheduled calls keep their place in the world even across a frame stall.
      const out = when == null ? this.output : this.speakerMix;
      if (pan) gain.connect(pan).connect(out);
      else gain.connect(out);
    }
    const voice = {
      began,
      at: place,
      time: () => over ? -1 : Math.max(0, a.currentTime - began),
      stop: () => {
        if (over) return;
        over = true;
        this.scheduledSpeech.delete(voice);
        try { src.stop(); } catch {}
      },
    };
    src.onended = () => {
      over = true;
      this.scheduledSpeech.delete(voice);
      src.disconnect(); gain.disconnect(); pan?.disconnect();
      if (pan) this.spatial.release(pan);
    };
    src.start(began);
    if (when != null) this.scheduledSpeech.add(voice);
    return voice;
  }
  sampleOutput(at) {
    const gain = this.audio.createGain();
    gain.gain.value = 0.35 * MASTER;
    gain.connect(this.positionedOutput(at));
    return gain;
  }
  // 🎹 A tone held until it is let go (a piece's `synth` with no end): → { kill(fade) }.
  // `at` { x, y, z }: where in the world it sounds from (the listener is the eye: SpatialTones keeps it).
  hold(frequency, { volume = 0.035, type = 'sine', at = null } = {}) {
    if (!this.ready || !Number.isFinite(frequency) || !(frequency > 0) || !(volume > 0)) return { kill() {} };
    const a = this.audio, o = a.createOscillator(), g = a.createGain();
    o.type = ['sine', 'square', 'triangle', 'sawtooth'].includes(type) ? type : 'square';
    o.frequency.setValueAtTime(Math.min(frequency, a.sampleRate / 2), a.currentTime);
    g.gain.setValueAtTime(0.0001, a.currentTime);
    g.gain.exponentialRampToValueAtTime(unit(volume) * MASTER * (at ? 2.2 : 1), a.currentTime + 0.01);
    const out = this.positionedOutput(at);
    o.connect(g).connect(out);
    o.onended = () => {
      o.disconnect(); g.disconnect();
      this.releasePositioned(out);
    };
    o.start();
    let gone = false;
    return {
      update: ({ tone } = {}) => {
        if (!gone && Number.isFinite(tone) && tone > 0)
          o.frequency.setTargetAtTime(Math.min(tone, a.sampleRate / 2), a.currentTime, 0.015);
      },
      kill: (fade = 0.05) => {
        if (gone) return;
        gone = true;
        const t = a.currentTime, f = hold(Number(fade), [0.01, 15], 0.05);
        holdGain(g.gain, t);
        g.gain.linearRampToValueAtTime(0, t + f);
        o.stop(t + f + 0.03);
      },
    };
  }
  // 📷 A shutter: two short clicks, brighter going sharper (the picture's density changed).
  shutter(step = 1) {
    this.noise(0.016, { volume: 0.05, from: step < 0 ? 1800 : 2800, to: step < 0 ? 900 : 1600 });
    this.noise(0.02, { volume: 0.04, at: 0.045, from: step < 0 ? 1200 : 3400, to: step < 0 ? 600 : 2000 });
  }
  cloudFall(at) {
    this.voice(330, .56, {place:at, type:'sine', volume:.016, attack:.046, slide:.5});
  }
  sleeve(lowering = false) {
    if (this.ready) singWristLines(this.audio); // 🎶 (its lines are sung by the time it lifts: drone-sfx.mjs SONGS)
    this.noise(0.14, { from: lowering ? 1300 : 560, to: lowering ? 460 : 1500, volume: 0.016 });
    this.noise(0.09, { at: 0.07, from: 900, to: 380, volume: 0.009 });
  }
  // 🛸 The wrist's screen leaving the forearm to be the camera, and coming back on to it (device.mjs; 2026-12-06, @jeffrey: "going into third person releases the drone"): small rotors spun up; spun down, and a click as it seats. (Every number here is a constant but the tape's speed, which is looked at first.)
  dockScrub(position, velocity) {
    if (!this.ready || !this.audible()) return;
    scratchGreeting(this, position, velocity);
  }
  wristNotch(step, home, at = null) {
    { const note = NOTCHES[home ? 'home' : 'out'][step], midi = note && SONGS[note[0]]?.[note[1]]?.[1]; if (midi) this.onScore?.(hzOf(midi)); } // 🎼 (device.mjs scoreNote: the line is marked whether or not it is heard)
    if (!this.ready || !this.audible()) return;
    singWristLines(this.audio);
    singNotch(this, step, home, at);
  }
  // 🎣 The cable paid out or reeled in by a notch (client.mjs scrollBodyCamera): a pluck up C's chord from C3, a third or a fourth a notch, and the reel's click under it (brighter coming in).
  cable(step, out) {
    const n = Math.max(0, Math.min(12, step | 0)), pitch = 130.81 * 2 ** (Math.floor(n / 3) + [0, 4, 7][n % 3] / 12);
    this.onScore?.(pitch);
    if (!this.ready || !this.audible()) return;
    this.voice(pitch, .24, { type: 'triangle', volume: .05, slide: out ? 1 : .985 });
    this.voice(pitch * 2, .09, { type: 'sine', volume: .018 });
    this.noise(.022, { from: out ? 2600 : 4200, to: out ? 1200 : 2200, volume: .02 });
  }
  focusPeering(amount) {
    this.onScore?.(410 + 460 * amount);
    if (!this.ready || !this.audible() || this.audio.currentTime < (this.nextFocusTone || 0)) return;
    this.nextFocusTone = this.audio.currentTime + .065;
    this.voice(410 + 460*amount, .10, {type:'sine', volume:.014, slide:1.12});
  }
  device(cue, at = null, delay = 0) { // (`at`: where the drone is, for its voice: drone-sfx.mjs WRIST_VOICE)
    if (this.ready) singWristLines(this.audio);
    if (['letGo', 'hello', 'holdOn', 'goodbye'].includes(cue)) return speakFromWrist(this, cue, at);
    if (!this.ready) return;
    const card = takeoffCards.find(card => card.cue === cue);
    if (card) {
      // 🔉 (Lift-off is half as loud as it was: the cards' notes, the vent and the motor. 2026-12-13, @jeffrey: "also the lift off drone sound is too loud too".)
      this.voice(card.pitch, .095, { type: 'sine', volume: .033, at:delay });
    } else if (cue === 'vent') {
      this.noise(.18, { from: 5700, to: 680, volume: .020 });
    } else if (cue === 'flap') {
      // 🪁 (The line's slap, and it shaking out after: three, each softer. 2026-12-12, @jeffrey: "can the string have more flapping sound".)
      for (const [at, volume] of [[0, .075], [.045, .05], [.09, .03]]) this.noise(.06, { at, from: 1900, to: 240, volume });
      this.voice(140, .07, { type: 'triangle', slide: .42, volume: .05 });
    } else if (cue === 'brake') {
      this.voice(380, .48, { type: 'sawtooth', slide: .34, volume: .048 });
      this.noise(.32, { from: 2450, to: 420, volume: .052 });
    } else if (cue === 'spin') {
      const a = this.audio, t = a.currentTime, motor = a.createGain();
      motor.gain.setValueAtTime(0, t);
      motor.gain.linearRampToValueAtTime(.020 * MASTER, t + .24);
      motor.gain.setValueAtTime(.020 * MASTER, t + .62);
      motor.gain.exponentialRampToValueAtTime(.0001, t + 1);
      motor.connect(this.output);
      for (const [pitch, type] of [[115, 'sawtooth'], [119, 'triangle']]) {
        const rotor = a.createOscillator();
        rotor.type = type;
        rotor.frequency.setValueAtTime(pitch, t);
        rotor.frequency.exponentialRampToValueAtTime(pitch * 3.2, t + .48);
        rotor.connect(motor);
        rotor.start(t);
        rotor.stop(t + 1);
      }
      this.noise(.7, { from: 460, to: 3100, volume: .018 });
    } else if (cue === 'dock') {
      this.voice(155, .105, { type: 'triangle', slide: .48, volume: .085 });
      this.noise(0.2, { from: 2800, to: 600, volume: 0.01 });
      this.voice(1900, 0.03, { type: 'square', slide: 0.6, volume: 0.012 });
      this.noise(0.018, { from: 3600, to: 1400, volume: .062 });
    }
  }
  noise(duration, { volume = 0.03, at = 0, from = 1800, to = 300, place = null, bus } = {}) {
    if (!this.ready) return;
    const slow = this.rate || 1;
    if (slow !== 1) { duration /= slow; at /= slow; from *= slow; to *= slow; }
    volume *= MASTER;
    const a = this.audio,
      t = a.currentTime + at;
    const output = this.effectOutput(place, t + duration, 2, bus);
    if (!output) return;
    const src = a.createBufferSource(),
      filter = a.createBiquadFilter(),
      g = a.createGain();
    // Start each burst at its own phase in the shared white noise.
    src.buffer = this.goreNoise();
    src.loop = true;
    filter.type = 'lowpass';
    filter.frequency.setValueAtTime(from, t);
    filter.frequency.exponentialRampToValueAtTime(to, t + duration);
    g.gain.setValueAtTime(0, t);
    g.gain.linearRampToValueAtTime(Math.max(0.0001, volume), t + Math.min(0.002, duration / 4));
    g.gain.exponentialRampToValueAtTime(0.0001, t + duration);
    src.connect(filter).connect(g).connect(output);
    retire(src, filter, g);
    src.start(t, Math.random() * src.buffer.duration);
    src.stop(t + duration);
  }

  volumeTick(percent, direction) {
    this.voice(320 * 2 ** (Math.min(100, percent) / 100), 0.035, {
      type: 'sine', volume: 0.009, slide: direction > 0 ? 1.12 : 0.89,
    });
  }

  boostPulse() {
    this.voice(110, 0.14, { type: 'triangle', slide: 2.4, volume: 0.055 });
    this.noise(0.09, { from: 550, to: 2200, volume: 0.025 });
  }

  // 🛗 The car in motion: a motor's hum and the wind in the shaft, both
  // rising with its speed (0 to 1). Asked every frame; nothing at 0.
  // 🚁 A drone's whir: four rotors as two pairs a little apart in pitch, a
  // buzz with a flutter in it. `near` is how close it is (1: it is yours, or
  // at your ear; 0: none in earshot); `work` how hard it is flying, 0 to 1.
  drone(near, work = 0, roll = 0) {
    if (!this.ready) return;
    const a = this.audio, t = a.currentTime;
    if (!this.rotors) {
      if (near <= 0) return;
      // 🌬️ Air, not a buzz (2026-11-20): the sound of a cabin, as Menu Band's
      // Air makes it (MenuBandAirNoise.swift `cabin`): dark noise with a low
      // body and a little mid, breathing slowly, behind two gentle low-pass
      // stages. The rotors are only a soft tremble in it, and a faint low hum
      // that rises as it works.
      const rate = a.sampleRate, length = Math.floor(rate * 4), buffer = a.createBuffer(1, length, rate), data = buffer.getChannelData(0);
      const k = 44100 / rate;
      let brown = 0, dc = 0, low = 0, mid = 0;
      for (let i = 0; i < length; i++) {
        const white = Math.random() * 2 - 1;
        brown += Math.min(1, 0.004 * k) * (white - brown);
        dc += Math.min(1, 0.0007 * k) * (brown - dc);
        low += Math.min(1, 0.017 * k) * (white - low);
        mid += Math.min(1, 0.085 * k) * (white - mid);
        data[i] = Math.tanh(((brown - dc) * 12 * 0.65 + low * 2.5 + mid * 0.35) * (0.96 + 0.04 * Math.sin((2 * Math.PI * 0.25 * i) / rate)));
      }
      // (The loop's ends are eased into one another so it has no seam.)
      const fade = Math.floor(rate * 0.25);
      for (let i = 0; i < fade; i++) { const m = i / fade; data[i] = data[i] * m + data[length - fade + i] * (1 - m); }
      const air = a.createBufferSource(), out = a.createGain(), band = a.createBiquadFilter(), soft = a.createBiquadFilter(), flutter = a.createOscillator(), depth = a.createGain(), hum = a.createOscillator(), humGain = a.createGain();
      air.buffer = buffer;
      air.loop = true;
      air.loopEnd = (length - fade) / rate;
      out.gain.value = 0;
      band.type = 'lowpass';
      band.frequency.value = 420;
      band.Q.value = 0.5;
      soft.type = 'lowpass';
      soft.frequency.value = 900;
      soft.Q.value = 0.5;
      air.connect(band).connect(soft).connect(out);
      air.start();
      hum.type = 'triangle';
      hum.frequency.value = 86;
      humGain.gain.value = .28;
      hum.connect(humGain).connect(out);
      hum.start();
      // The blades' beat: a slow, soft tremble in the loudness.
      flutter.frequency.value = 11;
      depth.gain.value = 0;
      flutter.connect(depth).connect(out.gain);
      flutter.start();
      const pan = a.createStereoPanner?.();
      if (pan) out.connect(pan).connect(this.environmentOutput());
      else out.connect(this.environmentOutput());
      this.rotors = { out, band, soft, hum, depth, pan, flutter };
    }
    const n = Math.max(0, Math.min(1, near)), w = Math.max(0, Math.min(1, work)), r = this.rotors;
    // Working harder it opens up (more of the air is heard) and its hum rises a little.
    const spin = Math.min(1, Math.abs(roll));
    r.pan?.pan.setTargetAtTime(Math.max(-1, Math.min(1, -roll)) * 0.6, t, 0.06);
    r.flutter.frequency.setTargetAtTime(19 + 13 * w + 12 * spin, t, 0.08);
    r.band.frequency.setTargetAtTime(520 + 1650 * w + spin * 520, t, 0.14);
    r.soft.frequency.setTargetAtTime(1050 + 1900 * w, t, 0.4);
    r.hum.frequency.setTargetAtTime(138 + 114 * w + 36 * spin, t, 0.12);
    // The pilot hears the blade beat at idle and a brighter air rush under thrust.
    r.out.gain.setTargetAtTime(n ? (.034 + .052 * w + .014 * spin) * n * n * MASTER : 0, t, 0.3);
    r.depth.gain.setTargetAtTime(n ? (.006 + .007 * w) * n * n * MASTER : 0, t, 0.3);
  }
  // The warning lifts a fifth as the feet approach the edge. Release it
  // automatically if the next frame never comes.
  edge(near = 0) {
    if (!this.ready || (!near && !this.edgeVoice)) return;
    const a = this.audio, t = a.currentTime;
    if (!this.edgeVoice) {
      const tone = a.createOscillator(), out = a.createGain(), shake = a.createOscillator(), depth = a.createGain();
      tone.type = 'sine'; out.gain.value = 0;
      shake.frequency.value = 4; depth.gain.value = 0; shake.connect(depth).connect(tone.frequency);
      tone.connect(out).connect(this.output);
      tone.start(); shake.start();
      this.edgeVoice = { tone, out, shake, depth };
    }
    const v = this.edgeVoice, n = unit(near);
    v.tone.frequency.setTargetAtTime(440 + 220 * n * n, t, .06);
    v.shake.frequency.setTargetAtTime(4 + 3 * n, t, .05);
    v.depth.gain.setTargetAtTime(10 * n, t, .05);
    v.out.gain.cancelScheduledValues(t);
    v.out.gain.setTargetAtTime(.012 * n * n * MASTER, t, .04);
    if (n) v.out.gain.setTargetAtTime(0, t + 0.15, 0.05);
  }
  // The sole carries the low thud. The other foot answers the heart with
  // a short snare of filtered noise, heavier on a fast or uphill stride.
  footfall({side,accent,travel}, out = 0) {
    if (!this.ready) return;
    const pitch = (side ? 184 : 165) * 2 ** (unit(out)/3);
    this.voice(pitch,.092,{type:'triangle',slide:.62,volume:.018+.011*travel});
    this.noise(.04+.035*travel,{from:920+740*travel,to:250,volume:.012+.008*travel});
    if (accent) this.wet(this.output,this.audio.currentTime,.125,
      {from:3400,to:1350,q:.75,volume:.023+.018*travel});
  }
  // ❄️ A step in snow: a soft press, then the creak of it packing.
  crunch({side,accent,travel}) {
    if (!this.ready) return;
    const pitch = side ? 1.12 : 1, a = this.audio;
    this.noise(.05+.03*travel,{from:620*pitch,to:210,volume:.03+.016*travel});
    for (let k = 0; k < 4; k++) this.wet(this.output,a.currentTime+.012+k*(.017+.006*Math.random()),.03,
      {from:(2300+900*Math.random())*pitch,to:1200,q:1.6,volume:(.02+.012*travel)*(accent ? 1.15 : 1)*(1-k*.17)});
  }
  // Synthesize once per disturbance. Hundreds of short air pockets
  // and the sheet they break through share one buffer and panner.
  waterBurst(hit, detail) {
    if (!this.ready || !(hit.power>0) || !validPoint(hit)) return;
    const ear = this.ear;
    const d = ear ? Math.hypot(hit.x-ear.x,hit.y-ear.y,hit.z-ear.z) : 0;
    const near = detail ? unit((18-d)/10) : unit((60-d)/20);
    if (!near) return;
    const a = this.audio, water = this.waterSynth ??= new WaterSynth();
    let buffer;
    water.render(hit, size => {
      buffer = a.createBuffer(1,size,water.rate);
      return buffer.getChannelData(0);
    });
    if (!buffer) return;
    const t = a.currentTime;
    const bus = this.environmentOutput();
    const source = a.createBufferSource(), gain = a.createGain();
    source.buffer = buffer;
    if (!detail) {
      const depth = unit(hit.depth/.7);
      source.playbackRate.value = 1.06-.11*depth-.045*unit(hit.power)+.09*(Math.random()-.5);
    }
    gain.gain.setValueAtTime(0,t);
    gain.gain.linearRampToValueAtTime(near*MASTER,t+.004);
    const out = this.effectOutput(hit, t + buffer.duration / source.playbackRate.value, 2, bus, 1.4, detail || d > 10);
    if (!out) return;
    source.connect(gain).connect(out);
    retire(source, gain);
    source.start(t);
  }
  bubbles(hit) {
    this.waterBurst(hit,true);
  }
  splash(hit) {
    let kind = hit.kind;
    // Stepping off the bank displaces less water than a plunge.
    if (kind==='entry' && hit.fall<1) kind = 'step';
    if (kind==='entry' && hit.power<.34) kind = 'jump';
    this.waterBurst({...hit,kind},false);
  }
  waterBed(kind) {
    const beds = this.waterBeds ??= {};
    if (beds[kind]) return beds[kind];
    const water = this.waterSynth ??= new WaterSynth();
    water.bed(kind,size => {
      const buffer = this.audio.createBuffer(1,size,water.rate);
      beds[kind] = buffer;
      return buffer.getChannelData(0);
    });
    return beds[kind];
  }
  meteors(course) {
    if (!this.ready) return;
    const event = shower(course);
    if (!event) return;
    // The largest stone whistles on approach and booms at the waterline.
    const rock = event.falling.find(r=>r.radius>1);
    if (!rock) return;
    const {dt,x,y,z} = rock;
    if (dt>=-1.6 && dt< -1.3 && this.flybyId!==event.id) {
      this.flybyId=event.id;
      const bus=this.positionedOutput({x:x-20*event.dz,y:y+13,z:z+20*event.dx},30,this.environmentOutput(),'equalpower');
      this.wet(bus,this.audio.currentTime,1.6,{from:3400,to:400,volume:.09,attack:.9});
      this.voice(650,1.6,{bus,volume:.026,slide:.23,attack:.8});
    }
    if (dt>=0 && dt<.3 && this.splashId!==event.id) {
      this.splashId=event.id;
      const bus=this.positionedOutput({x,y,z},26,this.environmentOutput(),'equalpower');
      this.voice(135,.94,{bus,volume:.16,slide:.25,sweep:.3});
      this.noise(1.42,{bus,volume:.14,from:1750,to:120});
    }
  }
  foghorn(bus, at, duration) {
    const a=this.audio, t=a.currentTime+at, end=t+duration;
    const release=end-Math.min(.65,duration*.34);
    // Two slightly mismatched reeds share one column of air. The bell
    // favours the low harmonics, which carry even on a small speaker.
    const bell=a.createBiquadFilter(), air=a.createGain();
    bell.type='lowpass';
    bell.Q.value=.55;
    bell.frequency.setValueAtTime(210,t);
    bell.frequency.exponentialRampToValueAtTime(950,t+.23);
    bell.frequency.exponentialRampToValueAtTime(680,release);
    bell.frequency.exponentialRampToValueAtTime(145,end);
    air.gain.setValueAtTime(0,t);
    air.gain.linearRampToValueAtTime(.123*MASTER,t+.19);
    air.gain.linearRampToValueAtTime(.103*MASTER,release);
    air.gain.exponentialRampToValueAtTime(.022*MASTER,release+.15);
    air.gain.exponentialRampToValueAtTime(.00001,end);
    bell.connect(air).connect(bus);
    const partials=new Float32Array([0,1,.84,.62,.26,.34,.16,.09,.12,.04,.03]);
    const reed=a.createPeriodicWave(new Float32Array(partials.length),partials);
    for (const [hz,lag] of [[111,0],[111.65,.034]]) {
      const tone=a.createOscillator(), start=t+lag;
      tone.setPeriodicWave(reed);
      tone.frequency.setValueAtTime(hz*.91,start);
      tone.frequency.exponentialRampToValueAtTime(hz*1.004,start+.16);
      tone.frequency.linearRampToValueAtTime(hz,release);
      tone.frequency.exponentialRampToValueAtTime(hz*.92,release+.18);
      tone.connect(bell);
      tone.start(start);
      tone.stop(end);
    }
    this.wet(bus,t,.42,{from:1250,to:330,volume:.032,attack:.045});
    this.wet(bus,release,end-release-.04,{from:560,to:165,volume:.022,attack:.05});
  }
  breaker(wash) {
    if (!this.ready) return;
    const {age,angle=0,cycle}=incomingWave(wash);
    // One low call offshore. Two shorter calls signal burning oil.
    if (age>=-7 && age< -6.4 && this.hornCycle!==cycle) {
      this.hornCycle=cycle;
      const bus=this.positionedOutput({x:32*Math.sin(angle),y:5,z:32*Math.cos(angle)},24,this.environmentOutput(),'equalpower');
      const oil=!wash.pool && oilWave(cycle), duration=oil ? 1.12 : 2.55;
      for (const at of oil ? [0,1.4] : [0]) this.foghorn(bus,at,duration);
    }
    if (!(age> -APPROACH && age<12)) return;
    const a = this.audio, t = a.currentTime;
    let wave = this.breaking;
    if (wave && wave.cycle===cycle && t-wave.updated<.05) return;
    const x = Math.sin(angle), z = Math.cos(angle);
    const position = side => {
      const {crest,height} = breaker(age,side*.4);
      const along = Math.max(-WALK.outer,crest), across = side*(6+.24*Math.max(0,crest-44));
      return {x:x*along+z*across,y:1.3+.31*height,z:z*along-x*across,height};
    };
    if (!wave || wave.cycle!==cycle || t-wave.updated>.32) {
      this.breaking = wave = {cycle,sides:[]};
      // Two decorrelated ends of the same crest, wide enough to pass
      // either side of the listener. Each coasts to silence on room exit.
      const bus = this.environmentOutput(), buffer = this.waterBed('wave');
      for (const side of [-1,1]) {
        const source = a.createBufferSource(), filter = a.createBiquadFilter(), gain = a.createGain();
        const pan = this.positionedOutput(position(side),14,bus,'equalpower');
        const tone = a.createOscillator(), swell = a.createGain();
        tone.type = 'sine';
        tone.frequency.value = side<0 ? 82 : 123;
        swell.gain.value = 0;
        tone.connect(swell).connect(pan);
        source.buffer = buffer;
        source.loop = true;
        gain.gain.value = 0;
        filter.Q.value = .3;
        source.connect(filter).connect(gain).connect(pan);
        source.onended = () => {
          tone.disconnect();
          swell.disconnect();
          source.disconnect();
          filter.disconnect();
          gain.disconnect();
          if (pan!==bus) pan.disconnect();
          if (this.breaking===wave) this.breaking = null;
        };
        const offset = (age+.52*side)%buffer.duration;
        source.start(t,offset<0 ? offset+buffer.duration : offset);
        tone.start(t);
        wave.sides.push({side,source,pan,filter,gain,tone,swell});
      }
    }
    wave.updated = t;
    // The two ends breathe a fifth apart. Hand the low roll over to
    // the crash at the rim, leaving space for the warning calls.
    const offshore = unit((age+APPROACH)/4)*unit((3-age)/4);
    const strength = (.42*offshore+unit((age-1)/2.4))*unit((12-age)/5);
    for (const {side,source,pan,filter,gain,tone,swell} of wave.sides) {
      const pos = position(side);
      if (pan.positionX) {
        pan.positionX.setTargetAtTime(pos.x,t,.035);
        pan.positionY.setTargetAtTime(pos.y,t,.035);
        pan.positionZ.setTargetAtTime(pos.z,t,.035);
      } else pan.setPosition?.(pos.x,pos.y,pos.z);
      const roll = .5+.5*Math.sin(age*1.16+side*.84);
      const duck = unit((age+7.6)/.6)*unit((-age-3.4)/.8);
      tone.frequency.setTargetAtTime((side<0?82:123)*(.965+.07*roll),t,.12);
      holdGain(swell.gain,t);
      swell.gain.setTargetAtTime(.065*MASTER*BREAKER_GAIN*offshore*(.24+.76*roll)*(1-.72*duck),t,.085);
      swell.gain.setTargetAtTime(0,t+.19,.045);
      tone.stop(t+.48);
      const foam = unit((age-3.8)/1.8)*unit((10-age)/3);
      source.playbackRate.setTargetAtTime(.84+.043*side+.14*foam+.009*pos.height,t,.14);
      filter.frequency.setTargetAtTime(1900+6500*foam,t,.12);
      holdGain(gain.gain,t);
      gain.gain.setTargetAtTime(strength*.12*MASTER*BREAKER_GAIN,t,.055);
      gain.gain.setTargetAtTime(0,t+.19,.045);
      source.stop(t+.48);
    }
  }
  // ⏲️ The pool clock beeps each second it counts (2026-12-19, @jeffrey: "can the clock make beep as it digns down with speaker built into the clock"): from the grille in its face, under the water, so it is heard from where it is. One beep a second and no more; a second already a third gone (a late join, a tab come back) is left silent.
  poolClock({age, cycle}) {
    const tick = this.ready && poolBeat(age);
    if (!tick) return;
    const key = cycle*32+tick.left;
    if (key === this.clockTick) return;
    this.clockTick = key;
    if (tick.beat > .3) return;
    const bus = this.environmentOutput(), out = this.positionedOutput({x:0,y:.1,z:0}, 5, bus);
    strike(this.audio, out, (tick.left <= 5 ? .085 : .06)*MASTER, clockBeep(tick.left), () => this.releasePositioned(out));
  }
  drain({age, cycle}) {
    // A resumed tab or a late join hears only the flow already in progress.
    if (this.ready && age >= DRAIN_AT && age < DRAIN_AT+.35 && cycle !== this.bellCycle) {
      this.bellCycle = cycle;
      const bus = this.environmentOutput(), out = this.positionedOutput({x:0,y:.02,z:0}, 4, bus);
      ringDrain(this.audio, out, .12*MASTER, () => this.releasePositioned(out));
    }
    const left = WASH_END - age;
    if (!this.ready || age <= DRAIN_AT || left < .08) return;
    const a = this.audio, t = a.currentTime;
    let voice = this.drainVoice;
    // Keep the column of water moving between frames. The rising air
    // and individual gulps at the grate come from the particle simulation.
    if (!voice || Math.abs(age - voice.age - (t - voice.start)) > .24 || t - voice.updated > .32) {
      if (voice) {
        holdGain(voice.gain.gain,t);
        voice.gain.gain.setTargetAtTime(0,t,.008);
        voice.source.stop(t+.04);
      }
      const source = a.createBufferSource(), filter = a.createBiquadFilter(), gain = a.createGain();
      source.buffer = this.waterBed('drain');
      source.loop = true;
      gain.gain.value = 0;
      filter.Q.value = .4;
      source.connect(filter).connect(gain);
      source.onended = () => {
        source.disconnect();
        filter.disconnect();
        gain.disconnect();
        this.releasePositioned(voice.out);
        if (this.drainVoice?.source === source) this.drainVoice = null;
      };
      source.start(t, age%source.buffer.duration);
      this.drainVoice = voice = {source,filter,gain,start:t,age};
    }
    if (voice.updated != null && t - voice.updated < .055) return;
    voice.updated = t;
    // On the first frame the listener can still be at the grate. Switch
    // from the shared bus to a panner once the ear moves away.
    if (!voice.out || voice.out === this.environment) {
      const out = this.positionedOutput({x:0,y:.02,z:0},2,this.environmentOutput());
      if (voice.out !== out) {
        voice.gain.disconnect();
        voice.gain.connect(out);
        voice.out = out;
      }
    }
    const flow = drainStrength(age), depth = drainSurface(age,DRAIN_RADIUS+.7);
    voice.source.playbackRate.setTargetAtTime(.84+.24*flow-.08*depth+.045*Math.sin(age*3.7),t,.11);
    voice.filter.frequency.setTargetAtTime(4200 + 6800/(1 + 1.2*depth), t, .06);
    const level = voice.gain.gain;
    holdGain(level,t);
    level.setTargetAtTime(.22 * MASTER * DRAIN_GAIN * Math.cbrt(flow)*unit(left/.65), t, .03);
    // If we leave the room, fade and release without another frame.
    level.setTargetAtTime(0,t+.19,.03);
    voice.source.stop(t+.36);
  }
  canRattle(strength) {
    if (!this.ready || !(strength>0)) return;
    const t=this.audio.currentTime;
    if (t<this.nextRattle) return;
    this.nextRattle=t+.15;
    const volume=.009+.016*unit(strength);
    this.wet(this.output,t,.037,{from:4300,to:2900,q:8,attack:.001,volume});
    this.wet(this.output,t+.043,.026,{from:3150,to:2500,q:6,attack:.001,volume:volume*.55});
  }
  spray(pressure) {
    if (!this.ready || !pressure || this.audio.currentTime<this.nextSpray) return;
    this.nextSpray=this.audio.currentTime+.055;
    this.wet(this.output,this.audio.currentTime,.16,{from:5600,to:3900,q:.85,volume:.045*pressure});
  }
  motion(travel = 0, turn = 0, onFoot = false, gait = 'step') {
    if (!this.ready) return;
    const active = travel > 0 || turn > 0;
    if (!active && !this.motionActive) return;
    this.motionActive = active;
    const a = this.audio, t = a.currentTime;
    if (onFoot && travel > 0 && (gait === 'slide' || gait === 'crawl')) {
      if (t >= (this.nextScuff || 0)) {
        const slide = gait === 'slide';
        const duration = slide ? .16 : .11;
        this.noise(duration, {from:(slide ? 640 : 310) + travel*290, to:slide ? 170 : 90, volume:(slide ? .032 : .018)*Math.sqrt(travel)});
        this.nextScuff = t + (slide ? duration*.65 : .29);
      }
    }
    if (!this.motionVoices) {
      this.motionVoices = ['sine', 'triangle'].map(type => {
        const tone = a.createOscillator(), out = a.createGain();
        tone.type = type;
        out.gain.value = 0;
        tone.connect(out).connect(this.environmentOutput());
        tone.start();
        return { tone, out };
      });
    }
    // 🌬️ And the look's air: a band of noise that opens and brightens with the turn, over the hum.
    if (!this.lookAir && turn > 0) {
      const rate = a.sampleRate, buffer = a.createBuffer(1, rate, rate), data = buffer.getChannelData(0);
      for (let i = 0; i < rate; i++) data[i] = Math.random() * 2 - 1;
      const src = a.createBufferSource(), band = a.createBiquadFilter(), out = a.createGain();
      src.buffer = buffer;
      src.loop = true;
      band.type = 'lowpass';
      band.frequency.value = CABIN_DEEP;
      band.Q.value = CABIN_Q;
      out.gain.value = 0;
      src.connect(band).connect(out).connect(this.environmentOutput());
      src.start();
      this.lookAir = { band, out };
    }
    if (this.lookAir) {
      const gain = this.lookAir.out.gain;
      this.lookAir.band.frequency.setTargetAtTime(CABIN_DEEP + (CABIN_MIDDLE-CABIN_DEEP)*turn, t, 0.08);
      gain.cancelScheduledValues(t);
      gain.setTargetAtTime(0.03 * Math.sqrt(turn) * MASTER, t, 0.04);
      if (turn) gain.setTargetAtTime(0, t + 0.15, 0.06);
    }
    const [body, head] = this.motionVoices;
    body.tone.frequency.setTargetAtTime(125 + 85 * travel, t, 0.09);
    head.tone.frequency.setTargetAtTime(150 + 110 * turn, t, 0.035); // (a low hum for the look: it was 360 to 620 Hz, a whine)
    // Give each frame a short audio-clock lease. A suspended render loop
    // releases both notes even if it never delivers the final idle frame.
    for (const [voice, level, fade] of [[body, onFoot ? 0 : 0.002 * travel, 0.08], [head, 0.012 * Math.sqrt(turn), 0.025]]) {
      const gain = voice.out.gain;
      gain.cancelScheduledValues(t);
      gain.setTargetAtTime(level * MASTER, t, fade);
      if (level) gain.setTargetAtTime(0, t + 0.15, fade);
    }
  }
  // 🎥 The eye's own servos, heard while it is carried to a thing and back
  // (dock.mjs `rates`): one for the lens closing or opening, one for its
  // travel, one for its turning, each 0 to 1 by how fast that is changing.
  // A small motor each: a saw through a narrow band and a low-pass, its pitch
  // rising with the rate. Asked every frame; a rate under a hundredth is
  // silence, and each comes in and goes out over a few hundredths of a second,
  // so none clicks. Very quiet: at its fastest under the drone's own hush.
  servo(lens = 0, travel = 0, turn = 0) {
    if (!this.ready) return;
    const a = this.audio, t = a.currentTime, asked = [lens, travel, turn];
    if (!this.servos) {
      if (!asked.some((v) => v > 0.01)) return;
      // (Where each sits when barely moving and at full rate, in hertz: the lens a small high motor, the travel a low one, the turning between.)
      this.servos = [[310, 560], [96, 170], [170, 300]].map(([low, high]) => {
        const motor = a.createOscillator(), band = a.createBiquadFilter(), soft = a.createBiquadFilter(), out = a.createGain();
        motor.type = 'sawtooth';
        motor.frequency.value = low;
        band.type = 'bandpass';
        band.frequency.value = low * 2;
        band.Q.value = 2.5;
        soft.type = 'lowpass';
        soft.frequency.value = 1500;
        out.gain.value = 0;
        motor.connect(band).connect(soft).connect(out).connect(this.environmentOutput());
        motor.start();
        return { motor, band, out, low, high };
      });
    }
    this.servos.forEach((s, i) => {
      const r = Math.max(0, Math.min(1, asked[i] || 0)), on = r > 0.01, pitch = s.low + (s.high - s.low) * Math.sqrt(r);
      if (on) { s.motor.frequency.setTargetAtTime(pitch, t, 0.06); s.band.frequency.setTargetAtTime(pitch * 2, t, 0.06); } // (let go, it fades at the pitch it had: no falling whine)
      s.out.gain.setTargetAtTime(on ? (0.004 + 0.006 * r) * MASTER : 0, t, on ? 0.04 : 0.09);
    });
  }
  // One soft G per outage. Skip the first 150 ms of the five-second fade
  // and let the note die away on its own, even if the room keeps retrying.
  down(gone) {
    if (!(gone > 0)) { this.reconnectPlayed = false; return; }
    if (gone < .03 || this.reconnectPlayed || !this.ready) return;
    this.reconnectPlayed = true;
    const now = this.audio.currentTime, duration = 1.2;
    if (now < (this.reconnectUntil ?? 0)) return;
    this.reconnectUntil = now + duration;
    this.voice(392, duration, { type: 'sine', volume: .008, attack: .14 });
  }
  // Delay sounds the root. Uneven delivery brings up the fifth and crackle.
  shoddy(link) {
    if (!this.ready) return;
    const delay = link?.delay || 0, uneven = link?.uneven || 0, bad = Math.max(delay, uneven);
    const a = this.audio, t = a.currentTime;
    if (!this.crackle) {
      if (bad <= 0.05) return;
      const buffer = a.createBuffer(1, a.sampleRate, a.sampleRate), data = buffer.getChannelData(0);
      // (Pops on silence: sparse held samples, the bits taken away.)
      for (let i = 0, held = 0; i < data.length; i++) { if (i % 9 === 0) held = Math.random() < 0.08 ? Math.round((Math.random() * 2 - 1) * 3) / 3 : held * 0.6; data[i] = held; }
      const src = a.createBufferSource(), band = a.createBiquadFilter(), gain = a.createGain();
      src.buffer = buffer;
      src.loop = true;
      band.type = 'bandpass';
      band.frequency.value = 2400;
      band.Q.value = 0.7;
      gain.gain.value = 0;
      src.connect(band).connect(gain).connect(this.output);
      src.start();
      const harmonics = [196, 294].map(hz => {
        const tone = a.createOscillator(), level = a.createGain();
        tone.frequency.value = hz;
        level.gain.value = 0;
        tone.connect(level).connect(this.output);
        tone.start();
        return { tone, level };
      });
      this.crackle = { gain, band, harmonics, silent: false };
    }
    const voice = this.crackle, silent = bad <= .05;
    if (voice.silent && silent) return;
    voice.silent = silent;
    const flutter = .65 + .35 * Math.sin(t * (18 + 23 * uneven));
    voice.gain.gain.setTargetAtTime(silent ? 0 : (.006 * delay + .022 * uneven * flutter) * MASTER, t, .08);
    voice.band.frequency.setTargetAtTime(1500 + 1700 * uneven, t, .12);
    const [root, fifth] = voice.harmonics;
    root.level.gain.setTargetAtTime(silent ? 0 : .006 * delay * MASTER, t, .14);
    fifth.level.gain.setTargetAtTime(silent ? 0 : .005 * uneven * flutter * MASTER, t, .14);
    fifth.tone.detune.setTargetAtTime(8 * uneven, t, .14);
  }
  lift(speed) {
    if (!this.ready) return;
    const a = this.audio, t = a.currentTime;
    if (!this.car) {
      if (speed <= 0) return;
      const hum = a.createOscillator(), low = a.createBiquadFilter(), humGain = a.createGain();
      hum.type = 'sawtooth';
      low.type = 'lowpass';
      low.frequency.value = 220;
      humGain.gain.value = 0;
      hum.connect(low).connect(humGain).connect(this.output);
      hum.start();
      const buffer = a.createBuffer(1, a.sampleRate * 2, a.sampleRate), data = buffer.getChannelData(0);
      for (let i = 0; i < data.length; i++) data[i] = Math.random() * 2 - 1;
      const wind = a.createBufferSource(), band = a.createBiquadFilter(), windGain = a.createGain();
      wind.buffer = buffer;
      wind.loop = true;
      band.type = 'bandpass';
      band.Q.value = 0.7;
      windGain.gain.value = 0;
      wind.connect(band).connect(windGain).connect(this.output);
      wind.start();
      this.car = { hum, humGain, band, windGain };
    }
    const s = Math.max(0, Math.min(1, speed)), c = this.car;
    c.hum.frequency.setTargetAtTime(38 + 46 * s, t, 0.08);
    c.humGain.gain.setTargetAtTime(s ? (0.012 + 0.02 * s) * MASTER : 0, t, 0.12);
    c.band.frequency.setTargetAtTime(300 + 1500 * s, t, 0.1);
    c.windGain.gain.setTargetAtTime(0.05 * s * s * MASTER, t, 0.12);
  }

  // Game.
  // 🌀 A drone warps home: a tone falling away, a breath of hiss, and one rising where it lands.
  warp() {
    this.voice(880, 0.3, { slide: 0.2, volume: 0.03, type: 'square' });
    this.noise(0.6, { volume: 0.025, from: 3200, to: 200 });
    this.voice(140, 0.3, { slide: 5, volume: 0.03, type: 'square', at: 0.35 });
  }
  // 🐇 The jump's hop, as it is pressed (2026-11-29, @jeffrey: "maybe we should have a jump hop"): a springy sine that leaps up a little over an octave and is gone in a sixth of a second, with a soft click of the push off. It was a square blip, near silent.
  // 🧎 A crouch: cloth and knees, a short low brush down; standing again is the same brush going up, quieter.
  crouch(down = true) {
    if (!this.ready) return;
    this.noise(down ? .09 : .07, { volume: down ? .03 : .02, from: down ? 900 : 260, to: down ? 220 : 800 });
    this.voice(down ? 120 : 90, .07, { volume: .02, type: 'sine', slide: down ? .6 : 1.5 });
  }
  // Both the button's click and the voiced hop can fall in the middle
  // of a syllable. Follow the voice level all the way to the rim so
  // the hop doesn't add a second vowel as the singer lets go.
  takeoffLevel(pad) {
    const voice=pad && this.obbySpeakers.voices.get(pad);
    return voice ? .2*voice.strength : 1;
  }
  jump(pad) {
    if (!this.ready) return;
    const level=this.takeoffLevel(pad);
    const a = this.audio, t = a.currentTime, o = a.createOscillator(), g = a.createGain(), f = 190 * (0.96 + Math.random() * 0.08);
    o.type = 'sine'; o.frequency.setValueAtTime(f, t); o.frequency.exponentialRampToValueAtTime(f * 2.7, t + 0.12);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(0.08 * MASTER * level, t + 0.008); g.gain.exponentialRampToValueAtTime(0.0001, t + 0.17);
    o.connect(g).connect(this.output); o.start(t); o.stop(t + 0.19);
    this.noise(0.03, { volume: 0.02 * level, from: 2600, to: 900 });
  }
  // Two palms slap the moss just apart.
  catchRim() {
    this.noise(.074,{volume:.058,from:1650,to:310});
    this.noise(.085,{at:.042,volume:.041,from:2200,to:520});
    this.voice(168,.115,{volume:.043,slide:.52,sweep:.06});
  }
  // A soft puff and two rising notes that settle a fifth apart.
  doubleJump(place = null) {
    this.noise(.105, { place, volume: .024, from: 950, to: 4500 });
    this.voice(330, .18, { place, volume: .043, slide: 523 / 330, sweep: .055, attack: .005, hold: .048 });
    this.voice(659, .24, { place, type: 'sine', volume: .032, at: .052, slide: 784 / 659, sweep: .035, hold: .038 });
  }
  // 🦋 A flap of the wings (wings.mjs): a soft whoosh down through the air and a low push under it, each flap of a run a little lower and softer.
  flap(n = 1) {
    const k = hold(n, [1, 4], 1) - 1;
    this.noise(0.22, { volume: 0.026 - k * 0.004, from: 1500 - k * 150, to: 260 });
    this.voice(150 - k * 12, 0.16, { type: 'sine', slide: 0.6, volume: 0.022 - k * 0.003 });
  }
  // …and fluttering, a light flutter for as long as it lasts, louder as its envelope pushes (wings.mjs FLUTTER): soft noise through a band, its loudness beaten quickly by a low oscillator.
  flutter(on, push = 0) {
    if (!this.ready) return;
    const a = this.audio, t = a.currentTime;
    if (on && this.fluttering) this.fluttering.g.gain.setTargetAtTime((0.012 + 0.02 * unit(push)) * MASTER, t, 0.03); // (louder on the envelope's push)
    if (on && !this.fluttering) {
      const buffer = a.createBuffer(1, Math.ceil(a.sampleRate * 0.5), a.sampleRate), data = buffer.getChannelData(0);
      for (let i = 0; i < data.length; i++) data[i] = Math.random() * 2 - 1;
      const src = a.createBufferSource(), band = a.createBiquadFilter(), g = a.createGain(), beat = a.createOscillator(), depth = a.createGain();
      src.buffer = buffer; src.loop = true;
      band.type = 'bandpass'; band.frequency.value = 900; band.Q.value = 1.2;
      g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(0.012 * MASTER, t + 0.08);
      beat.frequency.value = 17; depth.gain.value = 0.009 * MASTER;
      beat.connect(depth).connect(g.gain);
      src.connect(band).connect(g).connect(this.output);
      src.start(t); beat.start(t);
      this.fluttering = { src, beat, g };
    } else if (!on && this.fluttering) {
      const { src, beat, g } = this.fluttering;
      this.fluttering = null;
      holdGain(g.gain, t);
      g.gain.linearRampToValueAtTime(0, t + 0.12);
      src.stop(t + 0.15); beat.stop(t + 0.15);
    }
  }
  // 🦶 Coming down from a jump or a drop: a low thud and a scuff, heavier the harder the landing (`hard`, 0 to 1).
  land(hard = 0) {
    this.voice(118, 0.11, { slide: 0.45, volume: 0.02 + 0.02 * hard });
    this.noise(0.07, { from: 900 + 700 * hard, to: 220, volume: 0.01 + 0.012 * hard });
  }
  launch(at = null, rox = false) {
    // 🚀 A rox's own (armory.mjs): the thump out of the tube, the charge catching, and the motor's hiss going away up the scale.
    if (rox) {
      this.duckEnvironment();
      this.voice(92, 0.16, { place: at, slide: 0.5, volume: 0.09, type: 'triangle' });
      this.noise(0.05, { place: at, volume: 0.1, from: 3200, to: 500 });
      this.noise(0.55, { place: at, volume: 0.045, from: 420, to: 1900 });
      return;
    }
    this.voice(65, 0.12, { volume: 0.04 });
    this.noise(0.12, { volume: 0.02 });
  }
  // (null until smash-sfx.mjs has come and the page has made a sound)
  smash() {
    if (!Smash || !this.ready) return null;
    return (this.smashed ||= new Smash.SmashSfx(this.audio, { output: (at, ref, end) => this.effectOutput(at, end, ref), most: 20, perBlow: 4, master: 0.1 * MASTER }));
  }
  blast() {
    this.duckEnvironment();
    this.noise(0.35, { volume: 0.05, from: 2400, to: 120 });
    this.smash()?.blast({ kg: 0.4, metres: 8 }); // 💥 a rocket's charge, heard across the room
  }
  // The click and motor share one panner at the tube. At impact, the
  // shock has a sharp leading edge and a longer bass reflection off stone.
  rocketLaunch(at) {
    if (!this.ready) return;
    const bus=this.effectOutput(at, this.audio.currentTime + .52 / (this.rate || 1) + .02, 7);
    if (!bus) return;
    this.duckEnvironment();
    this.voice(138,.28,{bus,slide:.33,volume:.13,attack:.003});
    this.noise(.095,{bus,from:6300,to:710,volume:.12});
    this.noise(.48,{bus,from:520,to:3900,volume:.066,at:.035});
    this.voice(390,.41,{bus,type:'sawtooth',slide:2.48,volume:.019,attack:.05,at:.03});
  }
  // A moving whistle. The change in radial velocity as a shot passes
  // the listener bends the pitch down, even if the shot misses.
  rocketFlight(shots) {
    if (!shots.length && !this.rocketMotors?.size) return;
    if (!this.ready) shots=[];
    const motors=this.rocketMotors ??= new Map(), a=this.audio, t=a?.currentTime;
    for (const [id,m] of motors) if (!shots.some(r=>r.id===id)) {
      m.amp.gain.setTargetAtTime(0,t,.009);
      m.src.stop(t+.055);
      motors.delete(id);
    }
    for (const r of shots) {
      if (!showsRox(r) || !validPoint(r) || !validPoint(r.dir)) continue;
      let m=motors.get(r.id);
      if (!m) {
        const src=a.createBufferSource(), filter=a.createBiquadFilter(), amp=a.createGain();
        const pan=this.positionedOutput(r,3);
        src.buffer=this.goreNoise(); src.loop=true;
        filter.type='bandpass'; filter.Q.value=6;
        amp.gain.value=0;
        src.connect(filter).connect(amp).connect(pan);
        src.start(t); src.stop(t+3.15);
        src.onended=()=>{
          src.disconnect(); filter.disconnect(); amp.disconnect();
          this.releasePositioned(pan);
          if (motors.get(r.id)===m) motors.delete(r.id);
        };
        m={src,filter,amp,pan,born:t};
        motors.set(r.id,m);
      }
      const L=a.listener;
      const dx=(L.positionX?.value ?? 0)-r.x, dy=(L.positionY?.value ?? 0)-r.y, dz=(L.positionZ?.value ?? 0)-r.z;
      const approach=ROCKET_SPEED*(dx*r.dir.x+dy*r.dir.y+dz*r.dir.z)/Math.max(.1,Math.hypot(dx,dy,dz));
      const whistle=1430+195*rocketPulse((t-m.born)*(this.rate || 1));
      m.filter.frequency.setTargetAtTime(whistle/(1-approach/343),t,.014);
      if (m.pan.positionX) {
        this.spatial.focus(m.pan, Math.hypot(dx,dy,dz));
        m.pan.positionX.setTargetAtTime(r.x,t,.012);
        m.pan.positionY.setTargetAtTime(r.y,t,.012);
        m.pan.positionZ.setTargetAtTime(r.z,t,.012);
      }
      // Fade on a lost connection even if the room never sends the impact.
      m.amp.gain.cancelScheduledValues(t);
      m.amp.gain.setTargetAtTime(.19*MASTER,t,.018);
      m.amp.gain.setTargetAtTime(0,t+.12,.055);
    }
  }
  // A resonating shell under the dry crack. The upper partials carry the
  // pitch bends on small speakers. Render once, then play at replay speed.
  rocketResonance(at,bus) {
    const a=this.audio, rate=this.rate || 1;
    if (this.rocketTone?.sampleRate!==a.sampleRate) {
      this.rocketTone=a.createBuffer(1,Math.ceil(.84*a.sampleRate),a.sampleRate);
      const samples=this.rocketTone.getChannelData(0);
      let phase=0;
      for (let i=0;i<samples.length;i++) {
        const t=i/a.sampleRate, pulse=rocketPulse(t), tail=1-i/samples.length;
        const pitch=(69+154*Math.exp(-7*t))*(1+.24*pulse*tail);
        phase+=2*Math.PI*pitch/a.sampleRate;
        const ring=Math.sin(phase*2+1.6*pulse)+.5*Math.sin(phase*3+.6*pulse);
        const envelope=Math.min(1,t/.032)*tail*tail*(.78+.22*pulse);
        samples[i]=envelope*(Math.sin(phase)+.54*ring);
      }
    }
    const play=(out,delay,speed,volume)=>{
      const src=a.createBufferSource(), gain=a.createGain();
      src.buffer=this.rocketTone;
      src.playbackRate.value=rate*speed;
      gain.gain.value=MASTER*volume;
      src.connect(gain).connect(out);
      src.onended=()=>{
        src.disconnect();
        gain.disconnect();
        if (out!==bus && out.positionX) out.disconnect();
      };
      src.start(a.currentTime+delay/rate);
    };
    play(bus,0,1,.071);
    if (!validPoint(at) || !a.createPanner) return;
    // Two softer reflections spread to opposite sides of the impact.
    // Keep them in the room so they follow a turn of the listener's head.
    const dx=at.x-(a.listener.positionX?.value ?? 0), dz=at.z-(a.listener.positionZ?.value ?? 0);
    const d=Math.hypot(dx,dz), x=d>.01 ? -dz/d : 1, z=d>.01 ? dx/d : 0;
    for (const side of [-1,1]) {
      const delay=side<0 ? .047 : .083;
      const start={x:at.x+side*x*.32,y:at.y,z:at.z+side*z*.32};
      const pan=this.positionedOutput(start,8,this.output,'equalpower');
      if (pan.positionX) {
        const t=a.currentTime+delay/rate;
        pan.positionX.setTargetAtTime(at.x+side*x*6,t,.14/rate);
        pan.positionZ.setTargetAtTime(at.z+side*z*6,t,.14/rate);
      }
      play(pan,delay,side<0 ? .94 : 1.06,.022);
    }
  }
  rocketBlast(at) {
    if (!this.ready) return;
    const bus=this.effectOutput(at, this.audio.currentTime + .92 / (this.rate || 1) + .02, 10);
    if (!bus) return;
    this.duckEnvironment();
    this.smash()?.blast({kg:1.2,metres:5},at);
    this.rocketResonance(at,bus);
    this.noise(.12,{bus,from:8100,to:620,volume:.13});
    this.voice(168,.54,{bus,type:'sine',slide:.24,sweep:.23,volume:.19,attack:.004,hold:.055});
    this.noise(.86,{bus,from:1670,to:80,volume:.145,at:.023});
    this.noise(.75,{bus,from:670,to:92,volume:.064,at:.16});
    for (let i=0;i<4;i++) this.noise(.065,{bus,from:5900-i*640,to:1900,volume:.024,at:.23+.074*i+.023*(i%2)});
  }
  revolverShot(place,dyn) {
    if (!this.ready) return;
    this.duckEnvironment();
    if (sightOpen()) heard(null,'shot',place,1);
    this.smash()?.shot({grams:10,metres:1.2,level:.86,dyn},place);
    this.noise(.046,{place,from:8400,to:870,volume:.19});
    this.voice(145,.19,{place,type:'sine',slide:.32,sweep:.085,volume:.165,attack:.002});
    // A sharp return from the pump bays and a lower one from the shutters.
    for (const [at,gain] of [[.046,.09],[.122,.055],[.216,.027]]) {
      this.noise(.21,{place,at,from:2900,to:170,volume:gain});
      this.voice(103,.22,{place,at,type:'sine',slide:.56,volume:gain*.68});
    }
  }
  // 🔫 The Beretta (beretta.mjs): a hard crack with the slide in it, gone out over the ice and back off nothing, and its brass on the ground.
  berettaShot(place,dyn) {
    if (!this.ready) return;
    this.duckEnvironment();
    if (sightOpen()) heard(null,'shot',place,1);
    this.smash()?.shot({grams:8,metres:.13,level:.95,dyn},place);
    this.noise(.028,{place,from:11500,to:2600,volume:.2});
    this.noise(.11,{place,from:3600,to:260,volume:.15,at:.004});
    this.voice(178,.13,{place,type:'sine',slide:.28,sweep:.06,volume:.19,attack:.001});
    for (const [at,hz,gain] of [[.034,2350,.03],[.078,1720,.036],[.082,3900,.016]]) { // (back, and home)
      this.noise(.018,{place,at,from:8200,to:2400,volume:gain});
      this.voice(hz,.04,{place,at,type:'triangle',slide:.8,attack:.001,volume:gain*.6});
    }
    this.noise(.9,{place,at:.07,from:1500,to:110,volume:.034});
    this.noise(.7,{place,at:.34,from:760,to:90,volume:.014});
    const first=.56+.07*Math.random();
    for (const [n,at] of [0,.17,.27,.33].entries()) {
      const hz=5200+900*Math.random();
      this.voice(hz,.13-.02*n,{place,at:first+at,type:'sine',attack:.001,volume:.02*.62**n});
      this.voice(hz*1.52,.07,{place,at:first+at,type:'sine',attack:.001,volume:.011*.6**n});
    }
  }
  berettaReload(place) {
    if (!this.ready) return;
    const click=(at,hz,gain,from=6800)=>{
      this.noise(.03,{place,at,from,to:900,volume:.07*gain});
      this.voice(hz,.05,{place,at,type:'triangle',slide:.7,attack:.001,volume:.05*gain});
    };
    click(.11,1900,.7);                      // the catch
    this.noise(.16,{place,at:.13,from:2600,to:1100,volume:.022}); // the magazine out
    this.noise(.12,{place,at:1.02,from:1300,to:3000,volume:.026}); // and a full one in
    click(1.18,620,1.3,3800); click(1.2,1150,.8);
    click(1.44,2300,1.2); click(1.475,980,1.5,5200); // the slide let go
    this.voice(210,.07,{place,at:1.475,type:'sine',slide:.5,volume:.07});
  }
  slugHit(place) {
    if (!this.ready) return;
    this.noise(.05,{place,from:9200,to:1900,volume:.075});
    this.noise(.16,{place,at:.02,from:4300,to:900,volume:.028});
    this.voice(1320,.06,{place,type:'triangle',slide:.45,attack:.001,volume:.03});
    this.voice(230,.09,{place,type:'sine',slide:.5,volume:.06});
  }
  slugBump(place) {
    if (!this.ready) return;
    this.voice(150,.12,{place,type:'sine',slide:.45,volume:.13});
    this.noise(.07,{place,from:1700,to:240,volume:.07});
  }
  revolverReload(place) {
    if (!this.ready) return;
    for(const [at,hz] of [[.04,1250],[.16,810],[.72,1280],[.83,735],[1.17,480],[1.28,1580]]) {
      this.noise(.055,{place,at,from:6400,to:740,volume:.07});
      this.voice(hz,.079,{place,at,type:'triangle',slide:.7,attack:.001,volume:.056});
    }
    for (let i=0;i<6;i++)
      this.voice(3060-121*(i%4),.14,{place,at:.29+.051*i,type:'sine',attack:.002,volume:.022});
  }
  stopFieldCall() {
    this.fieldSpeech?.source?.stop();
    this.fieldSpeech=null;
  }
  fieldAnnounce(cue) {
    const slot=Object.keys(FIELD_CALLS).indexOf(cue);
    if (slot<0 || !this.ready) return;
    this.stopFieldCall();
    this.stopRocketCalls();
    const a=this.audio, call=this.fieldSpeech={}, time=a.currentTime;
    this.fieldBank ??= fetch(new URL('./sounds/field-voice.mp3',import.meta.url))
      .then(r=>r.ok ? r.arrayBuffer() : Promise.reject())
      .then(bytes=>a.decodeAudioData(bytes))
      .catch(()=>{ this.fieldBank=null; });
    this.fieldBank.then(buffer=>{
      if (call!==this.fieldSpeech) return;
      if (!buffer || !this.ready || a!==this.audio || a.currentTime-time>2) {
        this.fieldSpeech=null;
        return;
      }
      const source=call.source=a.createBufferSource(), gain=a.createGain();
      source.buffer=buffer;
      gain.gain.value=.47*MASTER;
      source.connect(gain).connect(this.output);
      source.onended=()=>{
        source.disconnect();
        gain.disconnect();
        if (this.fieldSpeech===call) this.fieldSpeech=null;
      };
      source.start(a.currentTime+.05,slot*FIELD_SECONDS,FIELD_SECONDS);
    });
  }
  stopRocketCalls() {
    this.rocketSpeech?.forEach(source=>source.stop());
    this.rocketSpeech=null;
    this.rocketBusyUntil=0;
  }
  rocketAnnounce({call,finish}) {
    if (!this.ready || this.fieldSpeech) return;
    const a=this.audio, t=a.currentTime;
    // A fast volley gets one hit call. The result always has priority.
    if (!finish && call!=='ready' && t<this.rocketBusyUntil) return;
    this.stopRocketCalls();
    this.rocketBusyUntil=t+(call==='go' ? .4 : .85);
    const playing=this.rocketSpeech=[];
    this.rocketBank ??= fetch(new URL('./sounds/rocket-voice.mp3',import.meta.url))
      .then(r=>r.ok ? r.arrayBuffer() : Promise.reject())
      .then(bytes=>a.decodeAudioData(bytes))
      .catch(()=>{ this.rocketBank=null; });
    this.rocketBank.then(buffer=>{
      if (!buffer || a!==this.audio || !this.ready || playing!==this.rocketSpeech || a.currentTime-t>.55) return;
      const speak=(word,delay)=>{
        const slot=Object.keys(ROCKET_CALLS).indexOf(word);
        if (slot<0) return;
        const source=a.createBufferSource(), gain=a.createGain();
        source.buffer=buffer;
        gain.gain.value=.4*MASTER;
        source.connect(gain).connect(this.output);
        source.onended=()=>{
          source.disconnect();
          gain.disconnect();
          playing.splice(playing.indexOf(source),1);
        };
        source.start(a.currentTime+delay,slot*CALL_SECONDS,CALL_SECONDS);
        playing.push(source);
      };
      speak(call,call==='ready' || call==='go' ? 0 : .115);
      speak(finish,call ? 1.28 : .14);
    });
  }
  // 💥 A drone going up (2026-11-30, @jeffrey: "sonification so its a nice explosion"): the charge's shock where it was, a crack of its shell, its rotors whining down as they fly off, and its pieces landing a moment later, steel and plastic, each its own ring.
  droneBurst(at = null, near = 1, solid = false) {
    // 🧱 (Into something built: stone and brick come away with it, a dull crunch and the chips landing.)
    if (solid && this.ready) { this.noise(0.18, { place: at, volume: 0.05, from: 900, to: 120 }); const s = this.smash(); if (s) for (let k = 0; k < 5; k++) setTimeout(() => s.shard({ material: k % 2 ? 'concrete' : 'brick', size: 0.06 + Math.random() * 0.1, speed: 2 + Math.random() * 4, seed: 40 + k }, at), 200 + k * 110 + Math.random() * 90); }
    if (!this.ready) return;
    this.duckEnvironment();
    const s = this.smash();
    s?.blast({ kg: 0.25, metres: Math.max(2, 10 * (1 - near) + 2) }, at);
    this.noise(0.5, { place: at, volume: 0.06 * near + 0.02, from: 5200, to: 90 });
    this.noise(0.08, { place: at, volume: 0.05, from: 9000, to: 3000 });
    for (const [f, lasts, k] of [[2300, 0.9, 0], [1700, 1.2, 1]]) this.voice(f, lasts, { place: at, volume: 0.012, type: 'sawtooth', slide: 0.18, at: 0.02 * k });
    if (s) for (let k = 0; k < 6; k++) setTimeout(() => s.shard({ material: k % 3 ? 'steel' : 'rubber', size: 0.05 + Math.random() * 0.12, speed: 3 + Math.random() * 5, seed: k + 1 }, at), 280 + k * 90 + Math.random() * 120);
  }
  frag() {
    this.duckEnvironment();
    this.voice(165, .27, {type:'sine', volume:.021, attack:.024, slide:2/3, sweep:.13});
  }

  // Items.
  // ⇪ Caps lock: lock-on's mode comes on with a click and two notes climbing, and goes off with them falling.
  capsLock(on) {
    this.noise(0.014, { volume: 0.05, from: 3400, to: 1200 });
    const [a, b] = on ? [440, 660] : [660, 440];
    this.voice(a, 0.07, { volume: 0.035, type: 'square' });
    this.voice(b, 0.1, { volume: 0.035, type: 'square', at: 0.065 });
  }
  safetyClick() {
    this.noise(0.016, { volume: 0.065, from: 3100, to: 950 });
  }
  // ✋ Down, each of the three taps that stand a body up has its note: a low one, the fourth over it, and at the last the octave with the fifth under it held.
  downTap(n = 1) {
    const f = [262, 349, 523][Math.min(2, Math.max(0, n - 1))];
    this.noise(0.02, { volume: 0.03, from: 4000, to: 1500 });
    this.voice(f, n >= 3 ? 0.4 : 0.12, { volume: 0.05, type: 'triangle' });
    if (n >= 3) { this.voice(392, 0.4, { volume: 0.035, type: 'triangle' }); this.voice(1046, 0.25, { volume: 0.02, type: 'square', at: 0.05 }); }
  }
  // (`scatter`: a shotgun's: a bigger charge and a lower, longer report, with the slide worked after it.)
  // (`at`: the muzzle, for a shot that is not this page's own: its blast is heard from there.)
  // (The report itself is the charge's, by smash-sfx.mjs `report`: the shock, the jet behind it, the hollow of the space and its slaps. Over it only a little of the old chip voice, so the three guns still have their own notes; they were the whole of the sound and the blast a tick under them, until 2026-11-29.)
  // (`dyn`: how this page's own trigger was pulled, { speed, press }: the report's attack, level and tail go by it. smash-sfx.mjs shot.)
  shot(arp = null, scatter = false, at = null, dyn = null, rail = false) {
    this.duckEnvironment();
    if (sightOpen()) heard(null, 'shot', at, 1); // 👂
    const soft = dyn ? 0.45 + 0.55 * Math.max(0, Math.min(1, dyn.speed ?? 1)) : 1; // (the chip note over it is quieter for a slow pull too)
    // ⚡ The railgun's own (2026-12-03, @jeffrey: "has custom sound effect"): a hard electric crack, a square zap falling an octave and more, the coil's body under it,
    // a low thump in the chest, and a thin high ring that hangs in the air after the beam is gone.
    if (rail) {
      this.noise(0.045, { place: at, volume: 0.13 * soft, from: 7600, to: 1400 });
      this.voice(2350, 0.16, { place: at, slide: 0.16, volume: 0.045 * soft, type: 'square' });
      this.voice(980, 0.22, { place: at, slide: 0.18, volume: 0.08 * soft, type: 'triangle' });
      this.voice(72, 0.2, { place: at, slide: 0.6, volume: 0.09 * soft, type: 'sine' });
      this.voice(3150, 0.6, { place: at, slide: 0.82, volume: 0.016 * soft, type: 'sine', at: 0.03 });
      this.voice(3190, 0.55, { place: at, slide: 0.8, volume: 0.012 * soft, type: 'sine', at: 0.05 }); // (a hair off the ring: it beats as it fades)
      this.smash()?.shot({ grams: 4, metres: 1.5, level: 0.42, dyn }, at);
      return;
    }
    if (scatter) {
      this.voice(120, 0.2, { place: at, slide: 0.3, volume: 0.02 * soft, type: 'square' });
      this.noise(0.16, { place: at, volume: 0.02, from: 2400, to: 200 });
      this.smash()?.shot({ grams: 7, metres: 1.5, level: 0.8, dyn }, at);
      this.noise(0.05, { place: at, volume: 0.02, from: 1800, to: 900, at: 0.34 }); this.noise(0.05, { place: at, volume: 0.024, from: 900, to: 2200, at: 0.46 }); // (back, and forward)
      return;
    }
    if (Number.isFinite(arp)) {
      this.noise(0.07, { place: at, volume: 0.065 * soft, from: 2700, to: 480 });
      this.smash()?.shot({ grams: 1.1, metres: 1.5, level: 0.32, dyn }, at);
      return;
    }
    this.noise(0.035, { place: at, volume: 0.14 * soft, from: 5800, to: 1000 });
    this.voice(175, 0.055, { place: at, slide: 0.43, volume: 0.065 * soft, type: 'triangle' });
    this.smash()?.shot({ grams: 2.6, metres: 1.5, level: 0.39, dyn }, at); // 🔫 the muzzle's own report
  }
  poke() {
    this.noise(0.14, { volume: 0.035, from: 800, to: 4000 });
  }
  // 🍝 A pool noodle through the air: a hollow whoosh, low, with the tube's own note under it.
  noodleSwing(place = null) {
    this.noise(0.2, { volume: 0.04, from: 240, to: 1300, place });
    this.voice(150, 0.18, { type: 'sine', slide: 1.7, volume: 0.02, place });
  }
  // And landed: foam on a head. A dull thwack, then the tube ringing down like a tuned pipe.
  noodleBop(place = null, mine = false) {
    this.noise(0.05, { volume: 0.06, from: 900, to: 180, place });
    this.voice(mine ? 247 : 196, 0.2, { type: 'triangle', slide: 0.62, volume: 0.07, place });
    this.voice(mine ? 494 : 392, 0.09, { type: 'sine', slide: 0.8, volume: 0.025, at: 0.03, place });
  }
  // 🎆 One sound of the fireworks (fireworks.mjs fireworkCues): a fuse catching, a charge leaving, a burst overhead.
  // Every number here is fixed or read off the charge's own seed, so nothing can be other than finite.
  firework({ kind, at, shell }) {
    if (!this.ready) return;
    const rate = this.rate || 1, now = this.audio.currentTime;
    if (kind === 'fuse') {
      const bus = this.effectOutput(at, now + 2.7 / rate, 3);
      if (!bus) return;
      this.noise(.05, { bus, from: 5200, to: 1800, volume: .05 });
      // (It spits as it burns down.)
      for (let k = 0; k < 13; k++) this.noise(.16, { bus, at: .04 + k * .2, from: 6800 - 180 * (k % 4), to: 2900, volume: .016 + .004 * (k % 3) });
      return;
    }
    const bus = this.effectOutput(at, now + 3.4 / rate, kind === 'burst' ? 60 : 9);
    if (!bus) return;
    const k = shell.seed - Math.floor(shell.seed);
    if (kind === 'lift') {
      if (shell.rocket) { // a hiss off the rail and a whistle going up
        this.noise(shell.rise * .8, { bus, from: 900, to: 5200, volume: .07 });
        this.voice(1250 + 500 * k, shell.rise * .9, { bus, type: 'sine', slide: 2.1, volume: .022, attack: .06 });
      } else { // a mortar's thump
        this.voice(96 + 30 * k, .22, { bus, slide: .45, volume: .16, attack: .003 });
        this.noise(.12, { bus, from: 2600, to: 300, volume: .1 });
      }
      return;
    }
    this.duckEnvironment();
    this.noise(.09, { bus, from: 7600, to: 700, volume: .2 });
    this.voice(118 + 50 * k, .6, { bus, type: 'sine', slide: .3, sweep: .3, volume: .24, attack: .004, hold: .05 });
    this.noise(1.1, { bus, from: 1500, to: 90, volume: .17, at: .02 });
    this.noise(1.6, { bus, from: 420, to: 70, volume: .07, at: .3 }); // (and back off the water)
    if (shell.style === 'crackle') for (let i = 0; i < 26; i++) this.noise(.035, { bus, at: 1 + i * .045 + .02 * (i % 3), from: 9000 - 150 * (i % 7), to: 3000, volume: .03 });
    else if (shell.style === 'willow' || shell.style === 'palm') this.noise(2.2, { bus, at: .25, from: 5200, to: 1700, volume: .014 });
  }
  toss() {
    this.noise(0.25, { volume: 0.025, from: 400, to: 2400 });
    this.voice(300, 0.2, { slide: 1.6, volume: 0.015 });
  }
  hit(mine) {
    this.voice(mine ? 120 : 180, 0.16, { slide: 0.6, volume: 0.05, type: 'square' });
    this.noise(0.1, { volume: 0.04, from: 1200, to: 200 });
  }
  flowerInhale(windup=.8) {
    this.noise(.94*windup, {volume:.026, from:380, to:2450});
    this.voice(165,.92*windup,{type:'triangle',slide:3,volume:.047,attack:.35*windup,hold:.59*windup});
  }
  flowerSpit(place) {
    this.voice(235,.26,{type:'sine',slide:.24,volume:.074,place});
    this.noise(.4,{volume:.072,from:2700,to:310,place});
  }
  flowerPop(place) {
    this.noise(.16,{volume:.055,from:2100,to:170,place});
    this.voice(125,.21,{slide:.45,volume:.052,place});
  }
  creatureDink(e, place = e.at) {
    if (!this.ready) return;
    // Pellets striking the same surface in one instant excite one resonance.
    const now = this.audio.currentTime;
    if (this.lastCreatureDink?.target === e.target && now - this.lastCreatureDink.at < .035) return;
    this.lastCreatureDink = {target:e.target, at:now};
    const pitch = ({brass:580, iron:390, glass:1060, core:330})[e.material] || 230;
    const f = pitch * (1 + .24 * (1 - e.hp / (e.max || (e.hp + 1))));
    this.voice(f, .105, {type:'triangle', volume:.075, slide:.91, place});
    this.voice(f * 2.65, .19, {type:'sine', volume:.027, slide:.985, place});
  }
  // 🔔 Your own hit landing (2026-12-03, @jeffrey: "a nice low pitch ding ala unreal tournament promode / q3 promode hit dings … based on damage dealt"): not placed, it is yours. A clean sine and a quiet triangle an octave up, lower the harder (dingNotes); a kill rings twice. One a pull: a second inside DING_GAP is let through only if it is a kill and the first was not.
  hitDing(dmg, kill = false) {
    if (!this.ready) return;
    const now = this.audio.currentTime, last = this.lastDing;
    if (last && now - last.at < DING_GAP && (last.kill || !kill)) return;
    this.lastDing = { at: now, kill: !!kill };
    for (const { f, at, lasts } of dingNotes(dmg, kill)) {
      this.voice(f, lasts, { type: 'sine', volume: 0.06, at });
      this.voice(f * 2, lasts * 0.45, { type: 'triangle', volume: 0.014, at });
    }
  }
  // 🍄 A bop:a rubbery boing for the one who landed it, a flat thud under it.
  // Each bop of a chain rings a step higher.
  bop(mine, combo = 1) {
    this.voice((mine ? 330 : 220) * 2 ** (Math.min(12, combo - 1) / 12), 0.16, { slide: 1.9, volume: 0.05, type: 'square' });
    this.noise(0.06, { volume: 0.03, from: 300, to: 1800 });
  }
  // A hollow pop, a rubbery pitch bend and a short bell on the rebound.
  // Floor, wall and ceiling play up the announcer's A major chord.
  selfBop(surface, place = null) {
    const hz = surface === 'floor' ? 220 : surface === 'wall' ? 277.18 : 329.63;
    this.noise(.038, {from:2100, to:260, volume:.045, place});
    this.voice(hz, .095, {type:'sine', slide:.35, sweep:.062, attack:.002, hold:.016, volume:.11, place});
    this.voice(hz * .75, .19, {type:'triangle', at:.022, slide:2.67, sweep:.09, hold:.068, volume:.052, place});
    this.voice(hz * 3, .21, {type:'sine', at:.108, attack:.003, hold:.025, volume:.032, place});
  }
  // 📡 The wrist radar's beep, from the wrist (`at`): a soft sine blip and a breath of its upper octave; `close` 0 to 1 lifts it and sharpens it as the nearest enemy comes in (client.mjs tendRadar says how often).
  radarBeep(at, close = 0, deep = false) {
    const k = Math.max(0, Math.min(1, close));
    // 🎧 In headphones the warning is deeper and nearer: a low thump in both ears, a growl a fifth over it, louder the nearer the head (phones.mjs).
    if (deep) {
      this.voice(62 + 38 * k, 0.16 + 0.06 * (1 - k), { type: 'sine', volume: 0.05 + 0.05 * k, slide: 0.7 });
      this.voice(1.5 * (62 + 38 * k), 0.1, { type: 'triangle', volume: 0.018 + 0.02 * k, place: at });
      if (k > 0.6) this.voice(4 * (62 + 38 * k), 0.05, { type: 'square', volume: 0.006, place: at });
      return;
    }
    this.voice(1180 + 520 * k, 0.05 + 0.03 * (1 - k), { type: 'sine', volume: 0.010 + 0.010 * k, place: at });
    if (k > 0.6) this.voice(2 * (1180 + 520 * k), 0.03, { type: 'square', volume: 0.0025, place: at });
  }
  // 📶 The headphones' link to the watch (client.mjs phonesLink): as it drops, a falling pair and a crackle; heard again, a rising pair.
  phonesLinkTone(linked) {
    if (linked) {
      this.voice(note(4, 523), 0.08, { volume: 0.02, type: 'sine' });
      this.voice(note(9, 523), 0.12, { volume: 0.02, type: 'sine', at: 0.09 });
      return;
    }
    this.voice(note(9, 523), 0.08, { volume: 0.022, type: 'sine' });
    this.voice(note(2, 523), 0.16, { volume: 0.022, type: 'sine', at: 0.09, slide: 0.8 });
    this.noise(0.12, { volume: 0.008, from: 2000, to: 500 });
  }
  headsAnnounce(cue) {
    if (!this.ready) return;
    if (cue.click) {
      this.voice(1350,.026,{volume:.012,type:'triangle',slide:780/1350,attack:.002});
      return;
    }
    if (cue.stop!=null) {
      const pitch = [660,831,988][cue.stop];
      this.voice(pitch,.22,{volume:.054,type:'sine'});
      this.voice(pitch*2,.11,{volume:.018,type:'sine',at:.035});
      return;
    }
    if (cue.line===4) [659,831,988,1319].forEach((pitch,i) =>
      this.voice(pitch,.21,{volume:.04,type:'sine',at:.085*i}));
    const a=this.audio, at=a.currentTime;
    const play = buffer => {
      if (!buffer || a!==this.audio || !this.ready || a.currentTime-at>.45) return;
      this.headsSource?.stop();
      const source = this.headsSource = a.createBufferSource();
      const gain = a.createGain();
      source.buffer = buffer;
      gain.gain.value = .38*MASTER;
      source.connect(gain).connect(this.output);
      source.start(0,cue.line,.96);
    };
    // The first spin loads the six short calls. A late download should
    // never read an old instruction over the next one.
    this.headsBank ??= fetch(new URL('./sounds/heads-voice.mp3',import.meta.url))
      .then(r=>r.ok ? r.arrayBuffer() : Promise.reject())
      .then(bytes=>a.decodeAudioData(bytes))
      .catch(()=>{ this.headsBank=null; });
    this.headsBank.then(play);
  }
  waveDing(count) {
    const pitch = note(3 - count);
    this.voice(pitch, 0.23, { type: 'sine', volume: 0.075 });
    this.voice(pitch * 2, 0.08, { type: 'sine', volume: 0.025 });
  }
  // 🐻 Raxbear under a hand (raxbear.mjs pet), heard from where she is: a grunt and a long rumble in her chest when she lets it, a blown breath and a roar when she does not.
  // And what she says (raxbear.mjs voice, by the names a cat's calls had): a moan, a huff, the chuffing she makes on her way to lie down, the roar of a fright, and
  // what is knocked out of her as she is thrown. bear-voice.mjs has her throat and her mouth. No two are the same.
  // Returns how many seconds her mouth is open.
  cat(took, at = null) {
    const call = this.ready && bearCall(took, this.audio.sampleRate);
    if (call) {
      const a = this.audio, slow = this.rate || 1, seconds = call.length / a.sampleRate / slow, output = this.effectOutput(at, a.currentTime + seconds + .02);
      if (!output) return seconds;
      const source = a.createBufferSource(), gain = a.createGain();
      source.buffer = a.createBuffer(1, call.length, a.sampleRate);
      source.buffer.copyToChannel(call, 0);
      source.playbackRate.value = slow;
      gain.gain.value = MASTER * ({ mew: .11, trill: .1, meow: .16, mrow: .2, yowl: .24, wail: .22 }[took] || .16); // (low, so it is given more than a cat's was)
      source.connect(gain).connect(output);
      retire(source, gain);
      source.start();
      return seconds;
    }
    if (took === 'swat') {
      this.noise(0.3, { place: at, volume: 0.04, from: 2600, to: 700 });
      return void this.voice(210, 0.3, { place: at, volume: 0.035, type: 'sawtooth', slide: 0.55, at: 0.03 });
    }
    this.voice(150, 0.18, { place: at, volume: 0.03, type: 'triangle', slide: .8 });
    for (let i = 0; i < 50; i++) this.voice(34 + 4 * Math.sin(i * 0.4), 0.07, { place: at, volume: 0.03 * Math.min(1, (50 - i) / 12), type: 'triangle', at: 0.16 + i * 0.058, attack: 0.006 });
  }
  pickup(mine) {
    if (!mine) return;
    this.voice(note(4), 0.07, { volume: 0.03 });
    this.voice(note(7), 0.1, { volume: 0.03, at: 0.05 });
  }
  // (`at`: where the round struck. There it is also the thing itself, by smash-sfx.mjs: a steel slug of nine millimetres meeting a concrete slab at the round's own speed, the slab knocking at its own modes and the click of so short a touch, heard from where it happened. The ping is the round singing off.)
  ricochet(up = 1, at = null) {
    // oskiewar's ricochet: a hat tick and a high sine ping.
    this.noise(0.03, { place: at, volume: at ? 0.018 : 0.03, from: 9000, to: 5000 });
    this.voice(1550 * up + Math.random() * 400, 0.05, { place: at, volume: at ? 0.012 : 0.02, type: 'sine' });
    if (at && Smash) this.smash()?.hit({ body: (this.slug ||= Smash.bodyOf({ material: 'steel', shape: 'block', size: [0.009, 0.009, 0.016], seed: 3 })),
      struck: (this.paving ||= Smash.bodyOf({ material: 'concrete', shape: 'plate', size: [0.6, 0.6, 0.05], thick: 0.05, seed: 5 })), on: 'concrete', speed: 32 }, at);
  }
  headshot() {
    this.duckEnvironment();
    this.voice(660, .16, {type:'sine', volume:.022, attack:.016});
    this.voice(495, .25, {type:'sine', volume:.018, attack:.022, slide:.89, at:.055});
  }
  // One spatial source for the shoe, flexing plate, and ringing rim. A
  // soft edge still excites the high modes. The centre moves more mass.
  padStrike(place,hz,strength,impact,bus) {
    if (!this.ready) return;
    bus ??= this.effectOutput(place, this.audio.currentTime + .72 / (this.rate || 1) + .02, 3);
    if (!bus) return;
    // The voice drops with pressure. Keep the ring below its consonants,
    // especially where the thin rim used to drown them out.
    const rim=1-unit(strength);
    const weight=(.34+.66*unit(impact))*(this.obbySpeakers?.bank ? .32*strength : 1);
    const body=weight*(1-.67*rim), metal=weight*(.8+.55*rim);
    this.noise(.036,{bus,volume:.092*weight,from:1900+4100*weight,to:560});
    this.voice(hz*.68,.154,{bus,type:'sine',attack:.001,slide:.52,sweep:.056,volume:.118*body});
    for (const [ratio,tail,level] of [[2,.72,.086],[3.76,.47,.063],[6.23,.24,.043]]) {
      this.voice(hz*ratio,tail,{bus,type:'sine',attack:.001,hold:.009,volume:level*metal});
    }
  }
  obby(cue, place, step, strength=1, impact, at=0) {
    if (cue === 'prize') {
      this.noise(.12,{place,volume:.084,from:480,to:3100});
      this.voice(215,.21,{place,type:'sine',volume:.15,slide:3.64,sweep:.105});
      this.voice(1046,.44,{place,type:'sine',volume:.066,slide:1.5,sweep:.15,at:.085});
    } else if (cue === 'press') {
      this.noise(.29,{place,volume:.093,from:1250,to:155});
      this.voice(112,.26,{place,type:'sine',volume:.14,slide:.42});
    } else {
      const rise = cue === 'rise', finish = cue === 'summit';
      const hz = padHz(step,this.obbySpeakers?.song);
      if (finish || cue==='crown') this.voice(hz*.75,1.1,{place,type:'sine',volume:.064*strength,at:.075});
      if (cue==='crown') return;
      const bus=step===1 && !rise ? this.obbySpeakers?.firstKey?.(place)?.filter : null;
      if (!rise && impact!=null) this.padStrike(place,hz,strength,impact,bus);
      if (cue==='foot') return;
      const sung = !rise && this.obbySpeakers?.strike(step,place,strength);
      // Keep the pitched fallback out of the sung sustain.
      if (!sung) {
        const out=bus ? {bus} : {place};
        const level=PAD_GAIN*strength;
        if (rise || impact==null) this.noise(.065,{...out,volume:rise ? .018 : .031*level,from:1200,to:230,at});
        this.voice(hz,rise ? .18 : finish ? .9 : .33,
          {...out,type:'sine',volume:rise ? .042 : .123*level,attack:.004,at});
        if (!rise) this.voice(hz*2.01,.23,{...out,type:'sine',volume:.043*level,attack:.002});
      }
    }
  }
  soccer(cue, {x, y = .2, z, vx = 0, vy = 0, vz = 0, panels}) {
    const place = {x, y, z};
    if (cue === 'kick') {
      if (!this.ready) return;
      // One spatial source for the strike, compressed air and resonating
      // shell. A dribble stays light, a hard shot rings across the bowl.
      const hit = Math.min(1, Math.hypot(vx, vy, vz) / 13);
      const bus = this.effectOutput(place, this.audio.currentTime + .25 / (this.rate || 1) + .02, 4);
      if (!bus) return;
      this.noise(.046,{bus, volume:.064+.115*hit, from:2300+4400*hit, to:420});
      this.voice(173+68*hit,.16+.085*hit,{bus,volume:.11+.137*hit,sweep:.065,slide:.39,
        attack:.002,hold:.017,type:'sine'});
      this.voice(363+104*hit,.12,{bus,volume:.036+.048*hit,attack:.002,slide:.59,sweep:.043});
      if (hit > .38) this.voice(835+250*hit,.16,{bus,volume:.045*(hit-.38),at:.009,
        attack:.004,slide:.82,type:'sine'});
    } else if (cue === 'open') {
      this.noise(.24,{place,volume:.085,from:680,to:140});
      this.voice(105,.29,{place,volume:.13,slide:.48,type:'sine'});
    } else if (cue === 'pop') {
      // Air, a low brass swell and the slower decay of the struck rim.
      this.noise(.38,{place,volume:.11,from:3600,to:330});
      this.voice(136,.19,{place,volume:.17,slide:.42,type:'sine'});
      this.voice(73.42,1.25,{place,volume:.14,attack:.055,hold:.16,type:'triangle'});
      for (const [hz,volume,duration] of [[146.8,.09,1.7],[220.3,.054,1.32],[343,.041,1.85],[557,.027,.92]])
        this.voice(hz,duration,{place,volume,slide:.983,type:'sine',attack:.009});
    } else if (cue === 'net') {
      this.voice(450, .28, {place, volume:.095, slide:.16});
    } else if (cue === 'goal') {
      this.voice(98, .12, {place, volume:.13, slide:.48});
      if (panels?.winner == null) return;
      [523.25, 659.25, 784, 1046.5].forEach((hz,i) =>
        this.voice(hz, .4, {at:.04 + i*.085, volume:.052, type:'sine'}));
    }
  }
  bounce() {
    this.voice(140, 0.06, { slide: 0.7, volume: 0.02 });
  }

  // 🩸 Gore's sounds, all made here (no samples): gore.mjs says what happened (its events), client.mjs plays them.
  // Each is placed where it happened and is short; no more than GORE_VOICES sound at once (a body's worth of pieces lands in one frame): past that a new one is not made.
  goreOut(at, seconds, { cheap = false, always = false } = {}) {
    const a = this.audio, t = a.currentTime;
    this.goreEnds = (this.goreEnds || []).filter((end) => end > t);
    if (!always && this.goreEnds.length >= GORE_VOICES) return null;
    this.goreEnds.push(t + seconds);
    // The longest final thump can outlast the impact by 50 ms.
    return this.effectOutput(at, t + seconds + .05, 4, this.output, 1, cheap);
  }
  // (One second of white noise, made once: every wet sound is a filtered stretch of it from a different place.)
  goreNoise() {
    if (!this.goreBuffer) {
      const a = this.audio, buffer = a.createBuffer(1, a.sampleRate, a.sampleRate), data = buffer.getChannelData(0);
      for (let i = 0; i < data.length; i++) data[i] = Math.random() * 2 - 1;
      this.goreBuffer = buffer;
    }
    return this.goreBuffer;
  }
  // Wet: noise through a filter that sweeps `from` → `to`; `wobble` (Hz) shakes the filter as it goes, which is what makes it a squelch and not a hiss.
  wet(out, t, seconds, { type = 'bandpass', from = 900, to = 260, q = 1, volume = 0.05, attack = 0.004, wobble = 0 } = {}) {
    const a = this.audio, src = a.createBufferSource(), filter = a.createBiquadFilter(), g = a.createGain();
    src.buffer = this.goreNoise(); src.loop = true;
    filter.type = type; filter.Q.value = q;
    filter.frequency.setValueAtTime(from, t);
    filter.frequency.exponentialRampToValueAtTime(Math.max(20, to), t + seconds);
    g.gain.setValueAtTime(0.0001, t);
    g.gain.exponentialRampToValueAtTime(Math.max(0.0002, volume * MASTER), t + attack);
    g.gain.exponentialRampToValueAtTime(0.0001, t + seconds);
    if (wobble) {
      const lfo = a.createOscillator(), depth = a.createGain();
      lfo.type = 'triangle'; lfo.frequency.value = wobble; depth.gain.value = Math.min(from, to) * 0.5;
      lfo.connect(depth).connect(filter.frequency);
      lfo.start(t); lfo.stop(t + seconds + 0.03);
    }
    src.connect(filter).connect(g).connect(out);
    retire(src, filter, g);
    src.start(t, Math.random() * 0.8); src.stop(t + seconds + 0.03);
  }
  // A round attack, with most of the pitch bend in the audible part of the tail.
  thump(out, t, seconds, from, to, volume) {
    const a = this.audio, o = a.createOscillator(), g = a.createGain();
    o.type = 'sine';
    o.frequency.setValueAtTime(from, t);
    o.frequency.exponentialRampToValueAtTime(Math.max(20, to), t + seconds * .48);
    g.gain.setValueAtTime(0, t);
    g.gain.linearRampToValueAtTime(Math.max(0.0002, volume * MASTER), t + Math.min(.022, seconds * .16));
    g.gain.exponentialRampToValueAtTime(0.0001, t + seconds);
    o.connect(g).connect(out);
    retire(o, g);
    o.start(t); o.stop(t + seconds + 0.03);
  }
  // A soft pop and a smaller bubble. A head sounds higher than a body.
  gibBurst(at, size = 1, { delay = 0, always = false } = {}) {
    if (!this.ready) return;
    const out = this.goreOut(at, 0.4 + delay, { always });
    if (!out) return;
    this.duckEnvironment();
    const t = this.audio.currentTime + delay, k = Math.sqrt(Math.max(0.2, size));
    this.thump(out, t, .22, 220 / k, 110 / k, .026 * k);
    this.thump(out, t + .085, .17, 250 / k, 330 / k, .012 * k);
  }
  // Small pieces land higher and each bounce gets quieter.
  gibLand(at, { size = 1, speed = 5, bounce = 0 } = {}) {
    if (!this.ready) return;
    const k = Math.max(0.15, Math.min(1, speed / 10)) * 0.6 ** bounce;
    if (k < 0.04) return;
    const big = Math.sqrt(Math.max(0.1, size)), long = 0.05 + 0.035 * big, out = this.goreOut(at, long + 0.03);
    if (!out) return;
    const t = this.audio.currentTime, f = (175 / big) * (0.9 + Math.random() * 0.2);
    this.thump(out, t, long + .02, f, f * .64, .013 * k * big);
  }
  // 🫠 A sticky bonk (gore-goo.mjs): a hollow knock, and a wet slap over it.
  gooBonk(at, { size = 1, speed = 5, bounce = 0 } = {}) {
    if (!this.ready) return;
    const hard = Math.min(1, speed / 11) * .7 ** bounce, big = Math.sqrt(Math.max(.15, size));
    if (hard < .08) return;
    const out = this.goreOut(at, .24);
    if (!out) return;
    const t = this.audio.currentTime, f = (205 / big) * (.88 + Math.random() * .24);
    this.thump(out, t, .1 + .05 * big, f, f * .52, .02 * hard * big);
    this.wet(out, t + .008, .13 + .08 * big, {from:1400, to:210, q:1.4, volume:.055 * hard, attack:.003, wobble:26});
  }
  // It takes hold: a squelch that closes and opens again.
  gooStick(at, size = 1) {
    if (!this.ready) return;
    const out = this.goreOut(at, .3, { cheap: true });
    if (!out) return;
    const t = this.audio.currentTime, k = .9 + Math.random() * .3;
    this.wet(out, t, .12, {from:780 * k, to:190, q:2.2, volume:.045 * Math.min(1.4, size), attack:.012, wobble:17});
    this.wet(out, t + .1, .15, {from:560 * k, to:220, q:1.8, volume:.04 * Math.min(1.4, size), attack:.03, wobble:12});
  }
  // A string parts: a wet slap back.
  gooSnap(at, size = 1) {
    if (!this.ready) return;
    const out = this.goreOut(at, .12, { cheap: true });
    if (!out) return;
    const t = this.audio.currentTime, f = 360 + Math.random() * 160;
    this.thump(out, t, .06, f * .6, f * .3, .008 * Math.min(1.3, size));
    this.wet(out, t, .09, {from:1500, to:280, q:1.6, volume:.016, attack:.003, wobble:28});
  }
  // 💥 A body meets the ice: the crack of it, the wet slap over that, and the slop that is thrown out.
  bloodSlam(at, speed = 35) {
    this.streetHit(at, 70 + speed);
    if (!this.ready) return;
    const out = this.goreOut(at, .6, { always: true });
    if (!out) return;
    const t = this.audio.currentTime, hard = Math.min(1.2, .5 + speed / 70);
    this.thump(out, t, .24, 150, 52, .1 * hard);
    this.wet(out, t, .035, {type:'highpass', from:2600, to:1400, q:.7, volume:.07 * hard, attack:.001});
    this.wet(out, t + .004, .2, {from:1700, to:240, q:1, volume:.22 * hard, attack:.003, wobble:31});
    this.wet(out, t + .07, .42, {from:760, to:210, q:1.4, volume:.19 * hard, attack:.05, wobble:15});
  }
  // 🫧 A bubble of it swells: the skin is stretched, a wet creak that rises as long as it does.
  bloodBalloon(at, size = 1, seconds = .8) {
    if (!this.ready) return;
    const out = this.goreOut(at, seconds + .05, { cheap: true });
    if (!out) return;
    const t = this.audio.currentTime, big = Math.sqrt(Math.max(.3, size)), k = .85 + Math.random() * .3;
    this.wet(out, t, seconds, {from:240 * k / big, to:520 * k / big, q:1.8, volume:.03, attack:seconds * .6, wobble:5 + Math.random() * 5});
  }
  // And bursts: the skin tears and slops down, a wet slap with a belch under it. (Not a plop: no note in it goes up.)
  bloodPop(at, size = 1) {
    if (!this.ready) return;
    const out = this.goreOut(at, .16);
    if (!out) return;
    const t = this.audio.currentTime, big = Math.sqrt(Math.max(.2, size)), k = .8 + Math.random() * .4, loud = Math.min(1.3, big);
    this.thump(out, t, .07, 210 * k / big, 120 * k / big, .006 * loud);
    this.wet(out, t, .07, {from:1150 * k / big, to:240, q:1.3, volume:.055 * loud, attack:.002, wobble:34});
    this.wet(out, t + .035, .13, {from:620 * k, to:230, q:1.6, volume:.05 * loud, attack:.02, wobble:17});
  }
  // 🩸 All of the blood, each drop of it (gore.mjs takeRain): every one that lands is put into this frame's own stretch
  // of sound, at its place and its moment, big ones low and small ones high. Under them runs what is still in the air.
  bloodRain(rain, dt) {
    const a = this.audio, ear = a.listener;
    const flying = rain?.flying || 0, landed = rain?.landed || [];
    const place = p => {
      if (!ear?.positionX) return { near: 1, pan: 0 };
      const x = p.x - ear.positionX.value, y = p.y - ear.positionY.value, z = p.z - ear.positionZ.value, d = Math.hypot(x, y, z);
      const fx = ear.forwardX.value, fz = ear.forwardZ.value, f = Math.hypot(fx, fz) || 1;
      return { near: 4 / Math.max(4, d + 1), pan: Math.max(-.9, Math.min(.9, (x * -fz + z * fx) / f / (d + .6))) };
    };
    if (landed.length) {
      const rate = 24000, tail = 3000, slow = this.rate || 1;
      // Eight slops made once, big to small: noise through a throat that shuts as it goes and quivers, with barely a slap under it.
      // (Nothing in them holds or climbs to a note: that is a bubble, and this is meat. @jeffrey, 2026-12-26: "not goooshy enough".)
      this.bloodGrains ??= Array.from({ length: 8 }, (_, k) => {
        const big = 1 - k / 7, long = .022 + .034 * big, top = 950 + 550 * k / 7, foot = 230 + 35 * k, shiver = 24 + Math.random() * 22, off = Math.random() * 6;
        let low = 0, band = 0, dull = 0, dark = 0, phase = 0, peak = 0;
        const grain = Float32Array.from({ length: tail }, (_, i) => {
          const t = i / rate, open = foot + (top - foot) * Math.exp(-t / (long * .55)) * (.72 + .28 * Math.sin(6.2832 * shiver * t + off));
          const f = 2 * Math.sin(Math.PI * Math.min(.16, open / rate)); // (a state-variable filter, a little resonant)
          low += f * band; band += f * ((Math.random() * 2 - 1) - low - .5 * band);
          phase += 6.2832 * (62 + 95 * Math.exp(-t / .018)) / rate;
          dull += f * .8 * (band - dull); dark += f * .8 * (dull - dark); // (spray hisses, and this must not)
          const x = dark * Math.exp(-t / long) * (1 + .5 * Math.sin(6.2832 * shiver * 1.7 * t)) + Math.sin(phase) * .1 * big * Math.exp(-t / .02);
          const y = x * Math.min(1, i / 30) * Math.min(1, (tail - i) / 300);
          peak = Math.max(peak, Math.abs(y));
          return y;
        });
        return grain.map(x => x / peak);
      });
      const buffer = a.createBuffer(2, Math.ceil(dt * rate) + tail + 1, rate), L = buffer.getChannelData(0), R = buffer.getChannelData(1);
      // (They add as separate sounds do, by the root of their number, and a downpour is held under a ceiling.)
      const level = .034 * MASTER / (1 + landed.length / 30);
      for (const d of landed) {
        const { near, pan } = place(d), loud = level * near * Math.min(1.5, .35 + d.speed / 9) * Math.min(1.5, .15 + d.size * d.size); // (the gobs lead, the spray is only their edge)
        const grain = this.bloodGrains[Math.max(0, Math.min(7, Math.round(6 - d.size * 5 + Math.random() * 3 - 1.5)))], start = Math.floor(Math.random() * dt * rate);
        const l = loud * Math.sqrt((1 - pan) / 2) * 1.414, r = loud * Math.sqrt((1 + pan) / 2) * 1.414;
        for (let i = 0; i < tail; i++) { L[start + i] += grain[i] * l; R[start + i] += grain[i] * r; }
      }
      const src = a.createBufferSource();
      src.buffer = buffer; src.playbackRate.value = slow; src.connect(this.output); retire(src); src.start();
    }
    // The gush: one voice, as loud as there is blood flying, and stopped when there has been none for a while.
    const t = a.currentTime;
    if (flying > 3) {
      if (!this.gush) {
        const src = a.createBufferSource(), body = a.createBiquadFilter(), throat = a.createBiquadFilter(), g = a.createGain(), pan = a.createStereoPanner?.() || a.createGain(), lfo = a.createOscillator(), depth = a.createGain();
        src.buffer = this.goreNoise(); src.loop = true;
        body.type = 'lowpass'; body.frequency.value = 520; throat.type = 'bandpass'; throat.frequency.value = 420; throat.Q.value = 1.1;
        lfo.type = 'triangle'; lfo.frequency.value = 6.3; depth.gain.value = 190; lfo.connect(depth).connect(throat.frequency);
        g.gain.value = 0;
        src.connect(body).connect(throat).connect(g).connect(pan).connect(this.output);
        src.start(); lfo.start();
        retire(src, body, throat, g, pan); retire(lfo, depth);
        this.gush = { src, lfo, throat, g, pan };
      }
      const { near, pan } = place(rain.middle), much = Math.min(1, flying / 220);
      this.gush.g.gain.setTargetAtTime(.15 * MASTER * Math.sqrt(much) * near, t, .04);
      this.gush.throat.frequency.setTargetAtTime((380 + 300 * much + 110 * Math.sin(t * 3.1) * Math.sin(t * 7.7)) * (this.rate || 1), t, .05);
      this.gush.pan.pan?.setTargetAtTime(pan, t, .06);
      this.gush.quiet = 0;
    } else if (this.gush) {
      this.gush.g.gain.setTargetAtTime(0, t, .09);
      if ((this.gush.quiet += dt) > .8) { this.gush.src.stop(); this.gush.lfo.stop(); this.gush = null; }
    }
  }
  // Keep a trace of spray below the pitched drops.
  bloodSpurt(at, strength = 1) {
    if (!this.ready || strength < 0.1) return;
    const out = this.goreOut(at, 0.2, { cheap: true });
    if (!out) return;
    this.wet(out, this.audio.currentTime, .19, {from:940, to:460, q:.8, volume:.006 * Math.min(1, strength), attack:.035});
  }
  // 💧 A drop lands: a tick, each a little different.
  rainHits(hits, length, dt) {
    if (!this.ready || !this.audible()) return;
    // Mix this frame's individual contacts into a single short stereo buffer.
    const audio = this.audio, rate = 16000, tail = 224;
    if (!this.dropGrain) {
      this.dropGrain = Float32Array.from({ length: tail }, (_, i) =>
        Math.exp(-i / 46) * (Math.sin(i * .86 + i * i * .0008) + (Math.random() - .5) * .65) * .15);
    }
    const buffer = audio.createBuffer(2, Math.ceil(dt * rate) + tail + 1, rate);
    const left = buffer.getChannelData(0), right = buffer.getChannelData(1);
    for (let h = 0; h < length; h += 3) {
      const start = Math.round(hits[h] * rate);
      for (let i = 0; i < tail; i++) {
        left[start + i] += this.dropGrain[i] * hits[h + 1];
        right[start + i] += this.dropGrain[i] * hits[h + 2];
      }
    }
    const src = audio.createBufferSource();
    src.buffer = buffer; src.connect(this.output); src.start();
  }
  bloodPatter(at, size = 1) {
    if (!this.ready) return;
    const out = this.goreOut(at, .055, { cheap: true });
    if (!out) return;
    const f = 330 + Math.random() * 110;
    this.thump(out, this.audio.currentTime, .055, f, f * 1.24, .004 * Math.min(1.4, size));
  }
  // Give a long fall a deeper, longer landing under the pop.
  streetHit(at, impactSpeed = 82) { // Older replays carry no speed. A full rooftop drop reaches about 82 m/s.
    if (!this.ready) return;
    const hard = unit(impactSpeed / 100, 0.82);
    const out = this.goreOut(at, 0.6, { always: true }), t = this.audio.currentTime;
    if (!out) return;
    this.thump(out, t, .2 + .22 * hard, 128, 88 - 26 * hard, .018 + .023 * hard);
    this.gibBurst(at, .75 + 1.3 * hard, {delay:.06, always:true});
  }

  // Build ring.
  releaseCue(ready, delay = 0) {
    // voice/noise scale delays for replays. The release follows the wall clock.
    if (!this.ready) return;
    const output = this.audio.getOutputTimestamp?.();
    const now = performance.now();
    const latency = output?.performanceTime > 0 && Math.abs(now - output.performanceTime) < 1000
      ? this.audio.currentTime - (output.contextTime + (now - output.performanceTime) / 1000)
      : this.audio.outputLatency || 0;
    const at = Math.max(0, delay - Math.max(0, latency)) * (this.rate || 1);
    if (ready) {
      this.voice(523.25, .52, {type:'sine', volume:.095, at});
      this.voice(659.25, .86, {type:'sine', volume:.08, at:at + .20 * (this.rate || 1)});
    } else {
      this.noise(.38, {from:260, to:2400, volume:.045, at});
      this.voice(380, .37, {type:'sine', slide:.22, volume:.045, at});
    }
  }
  ringOpen() {
    this.voice(note(0), 0.08, { volume: 0.03 });
    this.voice(note(2), 0.12, { volume: 0.03, at: 0.05 });
  }
  // `body`: where the chest is ({ x, y, z }); heard from the ear (SpatialTones keeps where it is), heartHeard. None: in the middle of the head, as before.
  vitals(beat, inhale, bpm, body = null, monitor = null, panic = 0) {
    if (!this.ready) return;
    const now = this.audio.currentTime;
    const bus = panic ? this.pulseHeart : undefined;
    // Local HUD tones stay audible even when the camera leaves the body.
    if (monitor === 'flatline') {
      if (panic) {
        // Fade even a queued second stroke. Keep the hum continuous.
        bus.gain.setTargetAtTime(0, now, .006);
        this.duckEnvironment();
      }
      // Hold the monitor note for a beat, then let it tumble down.
      const [low, mid, high] = RETURN_NOTES;
      this.voice(high, .34, {type:'sine', attack:.028, hold:.18, volume:.016});
      this.voice(mid, .32, {type:'sine', attack:.032, at:.15, volume:.018});
      this.voice(low, .47, {type:'sine', attack:.038, at:.26, volume:.021, slide:.94});
      return;
    } else if (monitor === 'beep' && beat && bpm > 0) {
      if (panic) {
        // Each bubble scoops up, but they start lower as the heart races.
        const depth = unit((bpm - SINK_BPM) / (DROWNING_BPM - SINK_BPM));
        const hz = note(4 - Math.round(3 * depth));
        this.voice(hz * .86, .14, {type:'sine', attack:.022, slide:1/.86, sweep:.05, volume:.011, bus});
      } else this.voice(660, .115, {type:'sine', attack:.018, hold:.034, volume:.016});
    }
    if (bpm <= 0) return;
    const effort = unit((fin(bpm, 68) - 68) / 65);
    const L = this.audio.listener, ear = this.ear || (L?.positionX ? { x: L.positionX.value, y: L.positionY.value, z: L.positionZ.value } : null);
    const { gain: near, fade, place } = body ? heartHeard(body, ear) : { gain: 1, fade: 1, place: null };
    if (fade < 0.01) return; // (too far off to hear)
    if (beat) {
      // At rest the sine rings low. As the beat quickens, its attack and pitch drop tighten.
      const drive = unit((fin(bpm, 68) - 68) / (SINK_BPM - 68));
      const dub = panic ? seaDub(bpm) : .14 - .075 * drive;
      const hz = 78 + 102 * drive, floor = 49 + 9 * drive;
      const attack = .021 - .018 * drive + .011 * panic, tail = .24 - .15 * drive;
      const sweep = .14 - .117 * drive + .019 * panic;
      for (const [channel, full] of [[this.pulseMusic, .18 + .10 * effort], [this.pulseAir, .09 + .05 * effort]]) {
        const depth = full * near;
        const gain = channel.gain;
        holdGain(gain, now);
        gain.linearRampToValueAtTime(1 - depth, now + .012);
        gain.linearRampToValueAtTime(1 - depth * .28, now + dub - .01);
        gain.linearRampToValueAtTime(1 - depth * .65, now + dub + .012);
        gain.linearRampToValueAtTime(1, now + dub + .13);
      }
      // Hold the low note long enough to hear it after the pitch dive.
      // The shorter answer fits between kicks even at the peak tempo.
      if (bus) bus.gain.setValueAtTime(1, now);
      // Let the tempo carry the urgency underwater.
      const level = fade * (1 - .34 * panic);
      const sustain = seconds => panic ? attack + seconds * panic : 0;
      this.voice(hz, tail, {type:'sine', slide:floor/hz, sweep, attack, hold:sustain(.018), volume:(.068 + .04 * drive) * level, place, bus});
      this.voice(hz * 1.5, .065 - .039 * drive, {type:panic ? 'sine' : 'triangle', slide:.55, attack, hold:sustain(.004), volume:(.009 + .028 * drive) * level * (1 - .65 * panic), place, bus});
      this.voice(hz * .84, tail * .8, {type:'sine', slide:floor/hz, sweep:sweep * .8, attack, hold:sustain(.014), volume:(.044 + .028 * drive) * level, at:dub, place, bus});
    }
    if (inhale && effort > 0.15) {
      const breath = this.effectOutput(place, now + .51);
      if (breath) this.wet(breath, now, .48, { from:760, to:1280, q:.6, volume:.018 * effort * fade * (1 - .7 * panic), attack:.14 });
    }
  }
  promptDing() {
    this.voice(784,.32,{pan:-.85,volume:.055,type:'sine',attack:.004,hold:.035});
    this.voice(1568,.19,{pan:-.85,volume:.022,type:'sine',at:.015});
  }
  titleBump() {
    this.voice(185, .12, {type:'sine', volume:.052, slide:.48, attack:.002});
    this.voice(370, .045, {type:'triangle', volume:.014, slide:.56});
  }
  ringMove(slot) {
    this.voice(note(slot), 0.035, { volume: 0.012, type: 'sine' });
  }
  ringPick(slot) {
    this.voice(note(slot + 5), 0.12, { volume: 0.035 });
    this.voice(note(slot + 7), 0.16, { volume: 0.02, at: 0.04, type: 'sine' });
  }
  // ⎋ Escape's two steps: the mouse let go (one high ding), then to the prompt (two notes falling).
  escStep(step) {
    if (step === 1) return void this.voice(note(9), 0.14, { volume: 0.03, type: 'sine' });
    this.voice(note(7), 0.1, { volume: 0.03, type: 'sine' });
    this.voice(note(2), 0.18, { volume: 0.03, type: 'sine', at: 0.07 });
  }
  ringBack() {
    this.voice(note(3), 0.08, { volume: 0.025, slide: 0.7 });
  }
  refuse() {
    this.voice(140, 0.1, { volume: 0.03, type: 'square' });
  }

  // 🧱 A build asked for and on its way to the server: one small note going up, under the ring's own level (the launch below is the server's yes); said again after a silence, the same note lower.
  buildAsk(again = false) {
    this.voice(note(again ? 2 : 7), 0.09, { volume: 0.016, type: 'sine', slide: 1.25 });
  }
  // Aesel building: a soft launch, a rising pluck per new part, a resolve.
  buildStart() {
    [0, 4, 7].forEach((s) => this.voice(note(s, 196), 0.5, { volume: 0.018, type: 'sine' }));
    this.noise(0.25, { volume: 0.012, from: 600, to: 3000 });
  }
  buildProgress(id, parts) {
    const seen = this.parts.get(id) ?? 0;
    if (parts <= seen) return;
    this.parts.set(id, parts);
    // At most one pluck per update, climbing with the part count.
    this.voice(note(parts + 2), 0.09, { volume: 0.022, type: 'square' });
  }
  buildDone(id) {
    this.parts.delete(id);
    [0, 2, 4, 7].forEach((s, i) =>
      this.voice(note(s + 5), 0.3, { volume: 0.03, at: i * 0.07 }),
    );
    this.voice(note(12), 0.6, { volume: 0.015, at: 0.28, type: 'sine' });
  }
  buildFail(id) {
    this.parts.delete(id);
    this.voice(note(4), 0.18, { volume: 0.03, slide: 0.6 });
    this.voice(note(0, 196), 0.3, { volume: 0.025, at: 0.12, slide: 0.7 });
  }

  // The dev strip: a quiet tick so a new line is heard as well as seen.
  dev(kind) {
    if (kind === 'do') this.voice(1320, 0.02, { volume: 0.006, type: 'sine' });
    else this.voice(note(9), 0.07, { volume: 0.01, type: 'sine' });
  }
}

// Keep the synth while the bank loads or all sample voices are in use.
// A singing stone needs no second tone.
export function obbyTones(run,tick,speakers) {
  const sources = [];
  for (const n of heldPads(run).keys()) {
    if (speakers?.holding(n)) continue;
    const stone = stonesFor(run)[n-1];
    const place=stoneAt(stone,run,tick), {x,y,z}=place;
    const level=padVolume(run,n)*(1-.58*speakerDepth(place));
    sources.push({key:'pad:'+n, kind:'pad', x,y,z,
      wave:stone.heat>.5 ? 'triangle' : 'sine',
      frequency:()=>padHz(n,run.song), gain:()=>PAD_GAIN*(.30-.14*stone.heat)*level});
  }
  return sources;
}

// Objects that sing: each (tone ...) is an oscillator placed in the room,
// panned and attenuated from where you stand. Only the nearest few play.
export class SpatialTones {
  constructor(sfx, { voices = 8 } = {}) {
    this.sfx = sfx;
    this.max = voices;
    this.voices = new Map();
    this.targets = new WeakMap();
  }
  update(sources, listener, time, beat = 0) {
    const a = this.sfx.audio;
    if (!this.sfx.ready) return;
    if (!this.out) {
      this.out = a.createGain();
      this.out.gain.value = 0.5;
      this.out.connect(this.sfx.output);
    }
    const L = a.listener,
      t = a.currentTime;
    // Every frame touches ~30 params. Skip what has not moved and clear what
    // was queued before, so automation timelines never pile up (WebKit keeps
    // them, and a long timeline costs on every frame) (2026-11-08).
    const glide = (param, value, k, eps) => {
      // Compare with the last destination. The current value is still
      // sliding toward it and would enqueue the same ramp every frame.
      if (!param || Math.abs((this.targets.get(param) ?? param.value) - value) < eps) return;
      this.targets.set(param, value);
      param.cancelScheduledValues(t);
      param.setTargetAtTime(value, t, k);
    };
    const set = (param, value) => glide(param, value, 0.05, 0.01);
    // Keep the last horizontal heading at the poles and rotate up with forward.
    if (!validPoint(listener) || ![listener.fx, listener.fy, listener.fz].every(finiteAudioValue)) { this.silence(); return; }
    this.sfx.ear = { x: listener.x, y: listener.y, z: listener.z }; // (💓 where the ear is going, not where the slid listener has got to: Sfx.vitals)
    let { fx, fy, fz } = listener;
    const level = Math.hypot(fx, fz), heading = level > 1e-3 ? [fx / level, fz / level] : this.heading || [0, -1];
    this.heading = heading;
    const tip = hold(fy / (Math.hypot(fx, fy, fz) || 1), [-1, 1]), flat = Math.sqrt(1 - tip * tip);
    fx = heading[0] * flat; fy = tip; fz = heading[1] * flat;
    let ux = -fy * heading[0], uy = flat, uz = -fy * heading[1];
    if (listener.up?.length === 3 && listener.up.every(finiteAudioValue)) {
      const [x, y, z] = listener.up;
      const dot = x * fx + y * fy + z * fz;
      const length = Math.hypot(x - dot * fx, y - dot * fy, z - dot * fz);
      if (length > 1e-3) { ux = (x - dot * fx) / length; uy = (y - dot * fy) / length; uz = (z - dot * fz) / length; }
    }
    if (L.positionX) {
      set(L.positionX, listener.x);
      set(L.positionY, listener.y);
      set(L.positionZ, listener.z);
      // 🛡️ (The way the ear faces is set whole and at once, never slid to: each of its three numbers slid on its own, so in a quick turn the three passed through nothing at all, and looking straight down, as at a wrist, they lay along `up`. Either leaves the ear with no left and right, and WebKit's panner then puts out NaN, which silences the Mac's speaker for every app.)
      const put = (param, value) => { if (param && Math.abs(param.value - value) > 0.002) { param.cancelScheduledValues(t); param.setValueAtTime(value, t); } };
      put(L.forwardX, fx); put(L.forwardY, fy); put(L.forwardZ, fz);
      put(L.upX, ux); put(L.upY, uy); put(L.upZ, uz);
    } else {
      L.setPosition?.(listener.x, listener.y, listener.z);
      L.setOrientation?.(fx, fy, fz, ux, uy, uz);
    }
    const nearest = sources.filter(validPoint)
      .map((s) => ({ ...s, d: Math.hypot(s.x - listener.x, s.y - listener.y, s.z - listener.z) }))
      .filter((s) => s.d < 45 && ['sine', 'square', 'triangle', 'sawtooth'].includes(s.wave))
      .sort((p, q) => p.d - q.d)
      .slice(0, this.max);
    const live = new Set(nearest.map((s) => s.key));
    for (const [key, v] of this.voices)
      if (!live.has(key)) {
        v.gain.gain.cancelScheduledValues(t);
        v.gain.gain.setTargetAtTime(0, t, 0.08);
        v.osc.stop(t + 0.5);
        this.voices.delete(key);
      }
    for (const s of nearest) {
      let v = this.voices.get(s.key);
      if (!v || v.wave !== s.wave) {
        if (v) { holdGain(v.gain.gain, t); v.gain.gain.linearRampToValueAtTime(0, t + 0.025); v.osc.stop(t + 0.03); }
        const osc = a.createOscillator(),
          gain = a.createGain(),
          pan = a.createPanner();
        osc.type = s.wave;
        position(pan, s);
        pan.distanceModel = 'inverse';
        pan.refDistance = 2;
        pan.maxDistance = 45;
        pan.rolloffFactor = 1.3;
        gain.gain.value = 0;
        osc.connect(gain).connect(pan).connect(this.out);
        osc.onended = () => {
          osc.disconnect(); gain.disconnect(); pan.disconnect();
          this.sfx.spatial.release(pan);
        };
        osc.start();
        v = { osc, gain, pan, wave: s.wave };
        this.voices.set(s.key, v);
      }
      // Square and saw are loud for their amplitude; even them out.
      // 👂 (A held tone has its gain here: the aimed-at one up, the rest down. A looking drone's rotor tone is the drone itself, marked once.)
      const sightId = s.key.replace(/^rotor:/, 'eye:'), raw = hold(s.gain(time, beat), [0, 4]);
      if (sightOpen()) heard(sightId, s.kind==='pad' ? 'sound' : s.key.startsWith('rotor:') ? 'drone' : 'enemy', s, Math.min(1, raw / 2), { word: s.kind && s.kind !== 'head' ? String(s.kind).replace(/-/g, ' ') : '', can: true, node: v.gain });
      const level = raw * sightMix(sightId) * (s.wave === 'sine' || s.wave === 'triangle' ? 0.25 : 0.1);
      // Short time constants so strikes and steps land crisply on the beat.
      glide(v.gain.gain, level, 0.008, 0.0005);
      glide(v.osc.frequency, hold(s.frequency(time, beat), [20, 4000], 220), 0.004, 0.25);
      // Direction is undefined inside the listener. Hysteresis avoids toggling at its edge.
      this.sfx.spatial.focus(v.pan, s.d);
      if (v.pan.positionX) {
        set(v.pan.positionX, s.x);
        set(v.pan.positionY, s.y);
        set(v.pan.positionZ, s.z);
      } else v.pan.setPosition?.(s.x, s.y, s.z);
    }
  }
  silence() {
    const t = this.sfx.audio?.currentTime || 0;
    for (const v of this.voices.values()) {
      v.gain.gain.setTargetAtTime(0, t, 0.05);
      v.osc.stop(t + 0.3);
    }
    this.voices.clear();
  }
}
