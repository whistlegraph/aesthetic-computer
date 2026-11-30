// One master gain over every voice and noise, so the world sits level with
// the prompt's own sounds (2026-11-03). Tune here, not per sound.
const MASTER = 1.8;
const GORE_VOICES = 14; // 🩸 gore's sounds at once, at most (goreOut)
// Small synth cues, no samples. Everything sits on one pentatonic scale so
// ring moves, picks and build progress play as a melody rather than beeps.

const SCALE = [0, 2, 4, 7, 9];
const note = (step, root = 392) =>
  root * 2 ** ((SCALE[((step % 5) + 5) % 5] + 12 * Math.floor(step / 5)) / 12);

// 💥 The world's own physics of what breaks, lands and goes off (smash.mjs), voiced as it happens
// (smash-sfx.mjs): a blast is its shock as a microphone takes it, a shot is a gram of the same, a piece of
// a body is flesh slapping or bone knocking at its own size. Fetched apart from the rest, so a page that
// cannot have it (an older server) plays on with the sounds below and nothing more.
let Smash = null;
import('./smash-sfx.mjs').then((m) => { Smash = m; }).catch(() => {});

// 🌫️ The world's own bed, as numbers (2026-11-29, @jeffrey: "also we need more dynamic ambient tones … we dont need any music at all until a gun is picked up"). What is heard under everything is worked out here from what the world is doing, and nothing else, so it can be tested without a speaker: the wind at the ear (air.mjs airAt) and its gusts, rain, how high and how open the ear is, the sun, the body's own speed and fall, and how close the danger is (heads near, a wave waiting, health low). Out come gains, frequencies and Qs, each held to the range in AMBIENT_RANGE whatever comes in: a NaN, a missing field or a gale is a number in range. Nothing here keeps time: the slow drift is three waves of 23, 37 and 61 seconds that never line up, so the bed breathes and does not beat.
export const AMBIENT_RANGE = {
  bus: [0, 1], gain: [0, 0.03], wind: [120, 2400], whistle: [260, 2600], q: [0.3, 16],
  city: [60, 260], rush: [500, 4200], rain: [2500, 7000], drone: [38, 90], cut: [80, 1400], tension: [0, 1],
};
const fin = (v, or = 0) => (typeof v === 'number' && v - v === 0 ? v : or);
const hold = (v, [lo, hi], or = lo) => Math.max(lo, Math.min(hi, fin(v, or)));
const unit = (v, or = 0) => hold(v, [0, 1], or);
const ease = (v) => { const x = unit(v); return x * x * (3 - 2 * x); };
export function ambientMix(s = {}) {
  const R = AMBIENT_RANGE, T = fin(s.time) % 100000, drift = 0.5 * Math.sin(T / 23) + 0.3 * Math.sin(T / 37 + 1.7) + 0.2 * Math.sin(T / 61 + 4.1);
  const wind = hold(s.wind, [0, 40]), gust = Math.max(wind, hold(s.gust, [0, 50], wind)), height = hold(s.height, [0, 200]);
  const open = unit(s.exposure, 0.5), day = unit(s.day), rain = unit(s.rain), snow = unit(s.snow);
  const blow = ease(wind / 14), gusty = unit((gust - wind) / 8), muffle = 1 - 0.4 * snow;
  // 🌬️ The wind: a broad band that opens and swells with it, louder in the open; a gusty day wanders more.
  const windGain = (0.003 + 0.02 * blow * (0.35 + 0.65 * open)) * (1 + 0.25 * gusty * drift);
  const windFreq = (200 + 45 * wind + 500 * open * blow) * muffle * (1 + 0.12 * drift);
  // 🎐 Its whistle over an open edge: a narrow, pitched band that climbs with the speed of the air (an Aeolian tone), only where the ear is high and exposed.
  const whistleGain = 0.007 * ease((wind - 3) / 10) * ease((open - 0.35) / 0.5) * (0.7 + 0.3 * drift);
  const whistleFreq = (380 + 75 * wind) * (1 + 0.05 * drift), whistleQ = 4 + 10 * open;
  // 🏙️ The city under it: a low rumble of traffic, busier by day, fading as the ear climbs.
  const cityGain = 0.006 * (0.45 + 0.55 * day) * (1 - ease(height / 40)) * (1 - 0.5 * open * blow);
  // 💨 The air of the body's own going: a hiss that opens with speed and wide in a fall.
  const going = unit(hold(s.speed, [0, 200]) / 14), falling = unit(hold(s.fall, [0, 200]) / 25), rushed = Math.max(going * going, falling);
  const rushGain = 0.012 * rushed, rushFreq = 700 + 2400 * rushed;
  // 🌧️ Rain on the roofs, a high hiss, nearer in the open; snow is quieter and duller.
  const rainGain = 0.014 * Math.max(rain, 0.35 * snow) * (0.4 + 0.6 * open), rainFreq = 4200 - 1200 * snow;
  // 😬 Danger: heads near (more of them, nearer), a wave waiting, health low. Each 0..1; together they are one tension, and the bed darkens and a low rub comes up under it.
  const nearest = hold(s.near, [0, 1e6], 1e6), heads = hold(s.heads, [0, 1000]);
  const close = ease(1 - nearest / 30) * unit(0.55 + 0.15 * heads);
  const hurt = s.health === undefined || s.health === null ? 0 : ease((60 - hold(s.health, [0, 100], 100)) / 50);
  const waiting = unit(s.waiting) * 0.45;
  const tension = 1 - (1 - close) * (1 - hurt) * (1 - waiting);
  // 🌑 A drone low under all of it: the night's is lower and a little louder, the day's a little higher; tension pulls it down and opens a tone a tritone under it.
  const droneFreq = (46 + 10 * day) * (1 - 0.06 * tension) * (1 + 0.004 * drift);
  const droneGain = (0.0035 + 0.002 * (1 - day)) * (1 + 0.3 * tension) * (0.85 + 0.15 * drift);
  // 🔫 Under a gunshot the bed bows out for a moment and comes back over a second and a half.
  const since = hold(s.sinceShot, [0, 1e6], 1e6), bus = 0.35 + 0.65 * ease(since / 1.5);
  return {
    bus: hold(bus, R.bus, 1), tension: hold(tension, R.tension),
    wind: { gain: hold(windGain, R.gain), freq: hold(windFreq, R.wind), q: hold(0.6 + 0.5 * gusty, R.q) },
    whistle: { gain: hold(whistleGain, R.gain), freq: hold(whistleFreq, R.whistle), q: hold(whistleQ, R.q), pan: hold(s.side, [-0.8, 0.8], 0) },
    city: { gain: hold(cityGain, R.gain), freq: hold(110 + 60 * day, R.city) },
    rush: { gain: hold(rushGain, R.gain), freq: hold(rushFreq, R.rush) },
    rain: { gain: hold(rainGain, R.gain), freq: hold(rainFreq, R.rain) },
    drone: { gain: hold(droneGain, R.gain), freq: hold(droneFreq, R.drone), cut: hold(220 + 260 * day - 120 * tension, R.cut) },
    rub: { gain: hold(0.006 * tension * tension, R.gain), freq: hold(droneFreq / Math.SQRT2, [26, 70]), cut: hold(120 + 700 * tension, R.cut) },
  };
}

export class Sfx {
  constructor() {
    this.audio = null;
    this.parts = new Map();
  }
  // Electron plays without a gesture; a browser waits for the first input.
  wake() {
    try {
      if (!this.audio) {
        this.audio = new AudioContext();
        // 🔊 AC's volume (the prompt's `volume`, the Mac app's slider) is over everything here too. Every sound in rax is joined to `audio.destination`, so that name is given a gain of our own that leads to the true one: the host page's number where rax is under the paper (it says when it changes), else the one kept on this origin.
        try {
          const out = this.audio.createGain(), truly = this.audio.destination;
          const kept = () => { try { const v = window.parent !== window && window.parent.acGetVolume ? window.parent.acGetVolume() : localStorage.getItem('ac-volume'); return v === null || v === undefined || !Number.isFinite(Number(v)) ? 1 : Math.max(0, Math.min(1, Number(v))); } catch { return 1; } };
          out.gain.value = kept();
          out.connect(truly);
          Object.defineProperty(this.audio, 'destination', { value: out });
          addEventListener('message', (e) => { if (e.origin === location.origin && e.data?.type === 'ac:volume' && Number.isFinite(e.data.value)) out.gain.value = Math.max(0, Math.min(1, e.data.value)); });
          // 🛡️ Nothing that is not a number goes to the speaker (2026-11-29, @jeffrey on the Mac: "rax killed system audio again"). The Mac's own log said why: `issue_type=NonFinites … nan_frames=6` at the output, and a Mac's speaker that is handed a NaN goes quiet for every app. So the last thing before the true destination is a small worklet that lets finite samples by (held to ±1.5) and puts silence where one is not, and says so here, once a second at most, with the name of the last sound asked for.
          const guard = `registerProcessor('rax-finite', class extends AudioWorkletProcessor { process(ins, outs) { const i = ins[0], o = outs[0]; let bad = 0; for (let c = 0; c < o.length; c++) { const a = i[c] || i[0], b = o[c]; if (!a) continue; for (let k = 0; k < b.length; k++) { const v = a[k]; if (v - v === 0) b[k] = v > 1.5 ? 1.5 : v < -1.5 ? -1.5 : v; else { b[k] = 0; bad++; } } } if (bad && currentTime - (this.told ?? -9) > 1) { this.told = currentTime; this.port.postMessage(bad); } return true; } });`;
          this.audio.audioWorklet?.addModule(URL.createObjectURL(new Blob([guard], { type: 'text/javascript' }))).then(() => {
            const node = new AudioWorkletNode(this.audio, 'rax-finite', { numberOfInputs: 1, numberOfOutputs: 1, outputChannelCount: [2] });
            node.port.onmessage = (e) => { this.stopped = (this.stopped || 0) + e.data; console.warn(`rax sound: ${e.data} samples that were not numbers were kept from the speaker`); };
            out.disconnect(); out.connect(node); node.connect(truly);
          }).catch(() => {});
        } catch {}
        this.heal();
      }
      this.loadScream(); // (so it is there before the first fall)
      if (this.audio.state !== 'running') return this.audio.resume();
    } catch {}
    return Promise.resolve();
  }
  // 🔊 Sound that stops comes back by itself (2026-11-28, @jeffrey in the Mac app: "my sound loses focus sometimes"). The sound's own clock is stopped from outside now and then: the window is put behind another, another app takes the output, a headset is plugged in or taken out. It was only ever started again by a key or a button. Now it is asked to run again whenever it says it has stopped, whenever the window comes back, and every two seconds while the page is seen. It is only ever ASKED TO RUN: nothing here stops it. (The first of this also stopped and started the clock itself, on a change of output device and when its time seemed to stand still. A page that is played by a controller has had no hand on it that the browser counts, so a clock this stopped could not be started again, and the sound was lost for good: that is out.)
  heal() {
    const a = this.audio;
    const again = () => { if (a.state !== 'running' && a.state !== 'closed' && !document.hidden) a.resume().catch(() => {}); };
    a.addEventListener('statechange', () => setTimeout(again, 120));
    for (const type of ['focus', 'pageshow', 'pointerdown', 'keydown']) addEventListener(type, again, true);
    document.addEventListener('visibilitychange', again);
    navigator.mediaDevices?.addEventListener?.('devicechange', () => setTimeout(again, 300));
    setInterval(() => { if (!document.hidden) again(); }, 2000);
  }
  get ready() {
    return this.audio?.state === 'running';
  }
  // (`pan`: -1 the left ear, 1 the right.)
  voice(frequency, duration, { volume = 0.04, type = 'triangle', at = 0, slide = 0, pan = 0 } = {}) {
    if (!this.ready) return;
    // 🐌 (`rate`: a replay's slow motion, client.mjs replaySounds. A sound made while it is under 1 is that much lower, longer and later, as a tape played slow.)
    const slow = this.rate || 1;
    if (slow !== 1) { frequency *= slow; duration /= slow; at /= slow; }
    volume *= MASTER;
    const a = this.audio,
      t = a.currentTime + at;
    const o = a.createOscillator(),
      g = a.createGain();
    o.type = type;
    o.frequency.setValueAtTime(frequency, t);
    if (slide) o.frequency.exponentialRampToValueAtTime(frequency * slide, t + duration);
    g.gain.setValueAtTime(0.0001, t);
    g.gain.exponentialRampToValueAtTime(volume, t + 0.008);
    g.gain.exponentialRampToValueAtTime(0.0001, t + duration);
    if (pan && a.createStereoPanner) { const p = a.createStereoPanner(); p.pan.value = Math.max(-1, Math.min(1, pan)); o.connect(g).connect(p).connect(a.destination); }
    else o.connect(g).connect(a.destination);
    o.start(t);
    o.stop(t + duration + 0.02);
  }
  // 🌬️ The air a body moves through, one held voice of noise: dark and low at rest, almost nothing (the air of a cabin: Menu Band's cabin air, brown noise with a low band over it, MenuBandAirNoise.swift), opening and louder with speed over the ground, opening wide in a fall or a jump, and a narrower gust over it that rises with how fast the head turns and sits in the ear the turn leaves behind. `move`, `fall` 0..1; `turn` -1..1 (to the right is positive).
  air(move = 0, turn = 0, fall = 0) {
    if (!this.ready) return;
    const a = this.audio, t = a.currentTime;
    if (!this.airVoice) {
      const buffer = a.createBuffer(1, a.sampleRate * 4, a.sampleRate), data = buffer.getChannelData(0);
      let brown = 0, dc = 0, low = 0, mid = 0;
      for (let i = 0; i < data.length; i++) {
        const white = Math.random() * 2 - 1;
        brown += 0.004 * (white - brown); dc += 0.0007 * (brown - dc); low += 0.017 * (white - low); mid += 0.085 * (white - mid);
        data[i] = Math.tanh((brown - dc) * 12 * 0.65 + low * 2.5 + mid * 0.35 + white * 0.08);
      }
      const src = a.createBufferSource(), body = a.createBiquadFilter(), bodyGain = a.createGain(), gust = a.createBiquadFilter(), gustGain = a.createGain(), pan = a.createStereoPanner ? a.createStereoPanner() : a.createGain();
      src.buffer = buffer; src.loop = true;
      body.type = 'lowpass'; body.frequency.value = 220; body.Q.value = 0.3; bodyGain.gain.value = 0;
      gust.type = 'bandpass'; gust.frequency.value = 500; gust.Q.value = 2.4; gustGain.gain.value = 0;
      src.connect(body).connect(bodyGain).connect(a.destination);
      src.connect(gust).connect(gustGain).connect(pan).connect(a.destination);
      src.start();
      this.airVoice = { body, bodyGain, gust, gustGain, pan };
    }
    const v = this.airVoice, m = Math.max(0, Math.min(1, move)), f = Math.max(0, Math.min(1, fall)), turned = Math.max(-1, Math.min(1, turn)), k = Math.abs(turned);
    v.body.frequency.setTargetAtTime(180 + 900 * m + 2600 * f, t, 0.08);
    v.bodyGain.gain.setTargetAtTime((0.012 + 0.05 * m + 0.11 * f) * MASTER, t, 0.1);
    v.gust.frequency.setTargetAtTime(420 + 2200 * k + 900 * f, t, 0.05);
    v.gustGain.gain.setTargetAtTime((0.09 * k + 0.03 * f) * MASTER, t, 0.05);
    v.pan.pan?.setTargetAtTime(-turned * 0.8, t, 0.06);
  }
  // 🌫️ The bed (ambientMix says what it is): one looped noise through five bands (wind, whistle, city, rush, rain) and three low tones (the drone, its inharmonic partner, the rub), all made once and only steered after: twenty-one nodes, never more. Asked every frame, it moves its parameters at most twelve times a second, each slowly (a second or more), and every number it hands one is finite and in range. The bus holds a lease: if the frames stop coming it fades out by itself.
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
      const bus = a.createGain(); bus.gain.value = 0; bus.connect(a.destination);
      const src = a.createBufferSource(); src.buffer = buffer; src.loop = true; src.loopEnd = (length - fade) / rate;
      const band = (type, freq, q, to = bus) => { const f = a.createBiquadFilter(), g = a.createGain(); f.type = type; f.frequency.value = freq; f.Q.value = q; g.gain.value = 0; src.connect(f).connect(g).connect(to); return { f, g }; };
      const pan = a.createStereoPanner ? a.createStereoPanner() : a.createGain(); pan.connect(bus);
      const layers = { wind: band('bandpass', 300, 0.7), whistle: band('bandpass', 800, 8, pan), city: band('lowpass', 130, 0.4), rush: band('bandpass', 900, 0.8), rain: band('highpass', 4000, 0.5) };
      const tone = (type, freq) => { const o = a.createOscillator(); o.type = type; o.frequency.value = freq; o.start(); return o; };
      const droneCut = a.createBiquadFilter(), droneGain = a.createGain(), partner = a.createGain(), rubCut = a.createBiquadFilter(), rubGain = a.createGain();
      droneCut.type = 'lowpass'; droneCut.frequency.value = 300; droneGain.gain.value = 0; partner.gain.value = 0.18;
      rubCut.type = 'lowpass'; rubCut.frequency.value = 150; rubGain.gain.value = 0;
      const drone = tone('sine', 50), partnerTone = tone('sine', 50 * 2.76), rub = tone('sawtooth', 35);
      drone.connect(droneCut); partnerTone.connect(partner).connect(droneCut); droneCut.connect(droneGain).connect(bus);
      rub.connect(rubCut).connect(rubGain).connect(bus);
      src.start();
      this.bed = { bus, pan, layers, drone, partnerTone, droneCut, droneGain, rub, rubCut, rubGain };
    }
    const b = this.bed, mix = ambientMix({ ...state, sinceShot: this.shotAt === undefined ? undefined : t - this.shotAt });
    // 🛡️ (A parameter is only ever handed a finite number, and one that has moved: what was queued is cleared first, so nothing piles up.)
    const glide = (param, value, k, eps) => { if (!param || !(value - value === 0) || Math.abs(param.value - value) < eps) return; param.cancelScheduledValues(t); param.setTargetAtTime(value, t, k); };
    for (const name of ['wind', 'whistle', 'city', 'rush', 'rain']) {
      const m = mix[name], l = b.layers[name];
      glide(l.g.gain, m.gain * MASTER, name === 'rush' ? 0.25 : 1.2, 0.0002);
      glide(l.f.frequency, m.freq, name === 'rush' ? 0.2 : 1.5, 2);
      if (m.q !== undefined) glide(l.f.Q, m.q, 1.5, 0.05);
    }
    if (b.pan.pan) glide(b.pan.pan, mix.whistle.pan, 1.5, 0.02);
    glide(b.drone.frequency, mix.drone.freq, 3, 0.05);
    glide(b.partnerTone.frequency, mix.drone.freq * 2.76, 3, 0.1);
    glide(b.droneCut.frequency, mix.drone.cut, 3, 2);
    glide(b.droneGain.gain, mix.drone.gain * MASTER, 2, 0.0002);
    glide(b.rub.frequency, mix.rub.freq, 3, 0.05);
    glide(b.rubCut.frequency, mix.rub.cut, 2, 2);
    glide(b.rubGain.gain, mix.rub.gain * MASTER, 2, 0.0002);
    // (The lease: the bus goes to its level and, unless it is asked again within a second and a half, back to nothing.)
    const bus = b.bus.gain;
    bus.cancelScheduledValues(t);
    bus.setTargetAtTime(mix.bus, t, mix.bus < bus.value ? 0.04 : 0.5);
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
      o.connect(g).connect(a.destination); o.start();
      this.squeezeVoice = { o, g };
    }
    const v = this.squeezeVoice, travel = Math.min(1, pressure / breakAt);
    v.o.type = travel > 0.9 && armed ? 'triangle' : 'sine';
    v.o.frequency.setTargetAtTime(330 * 2 ** travel, t, 0.02);
    v.g.gain.setTargetAtTime(armed && pressure >= 0.03 ? (0.006 + 0.02 * travel) * MASTER : 0, t, 0.03);
  }
  // 🕰️ The clock tower's seconds, where it stands. Not one tick over and over: each second is a note of a slow tune that takes the fifteen seconds between two bells to go round (a pentatonic music box, low then climbing toward the bell), a soft sine with its octave ringing over it, the last three seconds before the bell rising and louder: it is heard coming.
  // 🥁 The tower is a machine that keeps time by striking things: on every second, a bar of a dance beat at 120 to the minute, heard from where it stands. A kick on the second and on its half (four on the floor), a clap with the second kick, a closed hat on the quarters between and an open one on the last; in the three seconds before the bell the hats double and a snare rolls up to it. All of it scheduled a second ahead on the audio clock, so it is even.
  clockBeat(at, second = 0) {
    if (!this.ready) return;
    const a = this.audio, t0 = (a.currentTime + (this.lead || 0)) + 0.01, step = ((second % 15) + 15) % 15, near = step >= 12, out = a.createGain();
    out.gain.value = 3.2 * MASTER; // (it stands forty metres off: struck hard, to be heard on the roof)
    out.connect(this.positionedOutput(at));
    if (!this.beatNoise) { const b = a.createBuffer(1, a.sampleRate, a.sampleRate), d = b.getChannelData(0); for (let i = 0; i < d.length; i++) d[i] = Math.random() * 2 - 1; this.beatNoise = b; }
    const kick = (t, loud = 1) => {
      const o = a.createOscillator(), g = a.createGain(), click = a.createOscillator(), cg = a.createGain();
      o.type = 'sine'; o.frequency.setValueAtTime(165, t); o.frequency.exponentialRampToValueAtTime(46, t + 0.11);
      g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(loud, t + 0.004); g.gain.exponentialRampToValueAtTime(0.0001, t + 0.26);
      click.type = 'square'; click.frequency.value = 1100; cg.gain.setValueAtTime(0.12 * loud, t); cg.gain.exponentialRampToValueAtTime(0.0001, t + 0.012);
      o.connect(g).connect(out); click.connect(cg).connect(out);
      o.start(t); o.stop(t + 0.28); click.start(t); click.stop(t + 0.02);
    };
    const hiss = (t, long, hz, type, q, loud) => {
      const s = a.createBufferSource(), f = a.createBiquadFilter(), g = a.createGain();
      s.buffer = this.beatNoise; f.type = type; f.frequency.value = hz; f.Q.value = q;
      g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(loud, t + 0.002); g.gain.exponentialRampToValueAtTime(0.0001, t + long);
      s.connect(f).connect(g).connect(out);
      s.start(t, Math.random() * 0.5, long + 0.02);
    };
    kick(t0); kick(t0 + 0.5, 0.9);
    hiss(t0 + 0.5, 0.1, 1500, 'bandpass', 1.2, 0.5); hiss(t0 + 0.512, 0.09, 1900, 'bandpass', 1.5, 0.35); // the clap, twice a hair apart
    hiss(t0 + 0.25, 0.035, 8000, 'highpass', 0.7, 0.3); hiss(t0 + 0.75, 0.16, 7000, 'highpass', 0.7, 0.26); // closed, then open
    if (near) {
      for (const k of [0.125, 0.375, 0.625, 0.875]) hiss(t0 + k, 0.03, 9000, 'highpass', 0.7, 0.2);
      const rolls = step === 14 ? 8 : step === 13 ? 4 : 2;
      for (let n = 0; n < rolls; n++) hiss(t0 + 1 - (rolls - n) * (step === 14 ? 0.0625 : 0.125), 0.07, 2600, 'bandpass', 0.9, 0.18 + 0.3 * (n / rolls));
    }
  }
  clockTick(at, second = 0) {
    if (!this.ready) return;
    const TUNE = [0, 7, 4, 9, 7, 12, 9, 4, 7, 2, 9, 12, 14, 16, 19], step = ((second % 15) + 15) % 15, near = step >= 12;
    const a = this.audio, t = (a.currentTime + (this.lead || 0)), f = 392 * 2 ** (TUNE[step] / 12), out = this.positionedOutput(at);
    for (const [ratio, level, ring] of [[1, 1, near ? 0.5 : 0.32], [2, 0.35, 0.18], [3.01, 0.12, 0.09]]) {
      const o = a.createOscillator(), g = a.createGain();
      o.type = 'sine'; o.frequency.value = f * ratio;
      g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime((near ? 0.9 : 0.55) * level * MASTER, t + 0.004); g.gain.exponentialRampToValueAtTime(0.0001, t + ring);
      o.connect(g).connect(out);
      o.start(t); o.stop(t + ring + 0.03);
    }
  }
  // 🔔 …and its bell: first a chime of four notes, a different turn of the same four each time round (as a clock's quarters are), then the bell itself, `strokes` of it: sines only, a struck bell's own partials (hum, prime, tierce, quint, nominal), each dying at its own pace, the hum beating slowly against a second a hair off it.
  bell(at, strokes = 1, turn = 0) {
    if (!this.ready) return;
    const a = this.audio, out = this.positionedOutput(at), base = 196;
    const strike = (t, f, loud, long) => {
      for (const [ratio, level, ring] of [[0.5, 0.5, 3.2], [0.503, 0.3, 3.2], [1, 1, 2.6], [1.19, 0.6, 1.9], [1.5, 0.4, 1.5], [2, 0.5, 1.2], [2.76, 0.25, 0.8], [5.4, 0.1, 0.4]]) {
        const o = a.createOscillator(), g = a.createGain();
        o.type = 'sine'; o.frequency.value = f * ratio;
        g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(loud * level * MASTER, t + 0.006); g.gain.exponentialRampToValueAtTime(0.0001, t + ring * long);
        o.connect(g).connect(out);
        o.start(t); o.stop(t + ring * long + 0.05);
      }
    };
    // The four notes (a fifth, a third, a second, the low fifth over the bell's own note) in one of four orders.
    const NOTES = [7, 4, 2, -5], TURNS = [[1, 2, 0, 3], [0, 2, 1, 3], [1, 0, 2, 3], [3, 2, 1, 0]], order = TURNS[((turn % 4) + 4) % 4];
    order.forEach((n, i) => strike((a.currentTime + (this.lead || 0)) + i * 0.34, base * 2 * 2 ** (NOTES[n] / 12), 0.55, 0.45));
    for (let n = 0; n < strokes; n++) strike((a.currentTime + (this.lead || 0)) + 1.5 + n * 1.15, base, 1.4, 1);
  }
  // 😱 A fall's scream: a real one (scream.mp3, four seconds of it, made for this), held for as long as the body falls and bent in pitch as it goes: a little high at the edge, sliding down as the street comes up (`depth` 0 at the roof, 1 at the street), a shake on it; cut short when the fall ends. `depth` null: not falling. True while the real scream is sounding: until it has been fetched the notes below stand in.
  loadScream() {
    if (this.screamAsked || !this.audio) return;
    this.screamAsked = true;
    fetch(new URL('./scream.mp3', import.meta.url)).then((r) => (r.ok ? r.arrayBuffer() : null)).then((b) => b && this.audio.decodeAudioData(b)).then((buffer) => { this.screamBuffer = buffer || null; }).catch(() => {});
  }
  fallScream(depth) {
    if (!this.ready) return false;
    const a = this.audio, t = a.currentTime;
    if (depth === null) {
      if (this.screaming) { const { src, gain } = this.screaming; this.screaming = null; gain.gain.cancelScheduledValues(t); gain.gain.setTargetAtTime(0.0001, t, 0.03); src.stop(t + 0.2); }
      return false;
    }
    this.loadScream();
    if (!this.screamBuffer) return false;
    if (!this.screaming) {
      const src = a.createBufferSource(), gain = a.createGain(), shake = a.createOscillator(), amount = a.createGain();
      src.buffer = this.screamBuffer; src.loop = true; src.loopStart = 0.6; src.loopEnd = Math.max(1.2, this.screamBuffer.duration - 1); // (round the held part of it: its last second dies away)
      shake.frequency.value = 7; amount.gain.value = 0.03; shake.connect(amount).connect(src.playbackRate);
      gain.gain.setValueAtTime(0.0001, t); gain.gain.exponentialRampToValueAtTime(0.5 * MASTER, t + 0.015);
      src.connect(gain).connect(a.destination);
      src.start(t, 0.08); shake.start(t); // (a hair in: past the breath before it) src.onended = () => shake.stop();
      this.screaming = { src, gain };
    }
    this.screaming.src.playbackRate.setTargetAtTime(1.18 - 0.5 * Math.min(1, Math.max(0, depth)), t, 0.08);
    return true;
  }
  // 🐇 A jump's own sound, the other way up from a fall's: a short voiced "hup" that goes up as the body does. The same throat as the scream (a saw through formants), but a closed, round vowel, a third of an octave upward in a tenth of a second, and no shake on it.
  hop() {
    if (!this.ready) return;
    const a = this.audio, t = a.currentTime, o = a.createOscillator(), g = a.createGain(), f = 250 * (0.97 + Math.random() * 0.06);
    o.type = 'sawtooth';
    o.frequency.setValueAtTime(f, t);
    o.frequency.exponentialRampToValueAtTime(f * 1.55, t + 0.085);
    g.gain.setValueAtTime(0.0001, t);
    g.gain.exponentialRampToValueAtTime(0.045 * MASTER, t + 0.01);
    g.gain.exponentialRampToValueAtTime(0.0001, t + 0.11);
    for (const [hz, q, level] of [[520, 5, 1], [980, 7, 0.55], [2400, 9, 0.18]]) {
      const band = a.createBiquadFilter(), lift = a.createGain();
      band.type = 'bandpass'; band.frequency.setValueAtTime(hz, t); band.frequency.linearRampToValueAtTime(hz * 1.25, t + 0.09); band.Q.value = q; lift.gain.value = level;
      o.connect(band).connect(lift).connect(g);
    }
    g.connect(a.destination);
    o.start(t); o.stop(t + 0.13);
  }
  // 😱 One note of a falling body's scream. A saw through two formants (an open "ah": 800 and 1250 Hz) with a quick shake on its pitch, so it is a voice and not a tone. `step` picks the note from a falling arpeggio (a minor seventh, two octaves of it), and `depth` (0 at the roof, 1 at the street) brings the whole thing down an octave and makes it louder.
  scream(step, depth = 0) {
    if (!this.ready) return;
    const a = this.audio, t = a.currentTime, ARP = [24, 19, 15, 12, 10, 7, 3, 0];
    const semis = ARP[((step % ARP.length) + ARP.length) % ARP.length] - depth * 12, f = 330 * 2 ** (semis / 12);
    const o = a.createOscillator(), shake = a.createOscillator(), amount = a.createGain(), g = a.createGain();
    o.type = 'sawtooth';
    o.frequency.setValueAtTime(f * 1.06, t);
    o.frequency.exponentialRampToValueAtTime(f * 0.94, t + 0.11);
    shake.frequency.value = 31; amount.gain.value = f * 0.035;
    shake.connect(amount).connect(o.frequency);
    g.gain.setValueAtTime(0.0001, t);
    g.gain.exponentialRampToValueAtTime((0.05 + depth * 0.05) * MASTER, t + 0.012);
    g.gain.exponentialRampToValueAtTime(0.0001, t + 0.115);
    for (const [hz, q, level] of [[800, 5, 1], [1250, 7, 0.7], [2700, 9, 0.25]]) {
      const band = a.createBiquadFilter(), lift = a.createGain();
      band.type = 'bandpass'; band.frequency.value = hz * (1 - depth * 0.12); band.Q.value = q; lift.gain.value = level;
      o.connect(band).connect(lift).connect(g);
    }
    g.connect(a.destination);
    o.start(t); shake.start(t);
    o.stop(t + 0.13); shake.stop(t + 0.13);
  }
  // 🎱 Two heads knock together: a short wooden clack, where they met.
  headBump(at) {
    if (!this.ready) return;
    const a = this.audio, t = a.currentTime, o = a.createOscillator(), g = a.createGain();
    o.type = 'square';
    o.frequency.setValueAtTime(420, t);
    o.frequency.exponentialRampToValueAtTime(160, t + 0.05);
    g.gain.setValueAtTime(0.0001, t);
    g.gain.exponentialRampToValueAtTime(0.12 * MASTER, t + 0.004);
    g.gain.exponentialRampToValueAtTime(0.0001, t + 0.07);
    o.connect(g).connect(this.positionedOutput(at));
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
  positionedOutput(at, refDistance = 2) {
    const a = this.audio;
    if (!at || !a.createPanner) return a.destination;
    // 🛡️ (A place that is not three numbers, or is the ear's own, has no direction to be heard from: it is heard plainly. A panner asked for the way to a point it stands on answers with a NaN in WebKit.)
    const L = a.listener, lx = L.positionX ? L.positionX.value : NaN, ly = L.positionY ? L.positionY.value : NaN, lz = L.positionZ ? L.positionZ.value : NaN;
    if (!(at.x - at.x === 0 && at.y - at.y === 0 && at.z - at.z === 0) || (lx - lx === 0 && Math.hypot(at.x - lx, at.y - ly, at.z - lz) < 0.05)) return a.destination;
    const p = a.createPanner();
    // (HRTF, as the room's held tones are (SpatialTones): a sound is heard before, behind, over or under, not only to a side.)
    Object.assign(p, { panningModel: 'HRTF', distanceModel: 'inverse', refDistance, maxDistance: 60, rolloffFactor: 1.4 });
    if (p.positionX) { p.positionX.value = at.x; p.positionY.value = at.y; p.positionZ.value = at.z; }
    else p.setPosition?.(at.x, at.y, at.z);
    p.connect(a.destination);
    return p;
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
    if (!this.ready || !(frequency > 0)) return { kill() {} };
    const a = this.audio, o = a.createOscillator(), g = a.createGain();
    o.type = ['sine', 'square', 'triangle', 'sawtooth'].includes(type) ? type : 'square';
    o.frequency.setValueAtTime(frequency, a.currentTime);
    g.gain.setValueAtTime(0.0001, a.currentTime);
    g.gain.exponentialRampToValueAtTime(volume * MASTER * (at ? 2.2 : 1), a.currentTime + 0.01);
    const out = this.positionedOutput(at);
    o.connect(g).connect(out);
    o.start();
    let gone = false;
    return {
      // (A voice bent while it is held: the pitch glides to the new one.)
      update: ({ tone } = {}) => { if (!gone && tone > 0) o.frequency.setTargetAtTime(tone, a.currentTime, 0.015); },
      kill: (fade = 0.05) => {
      if (gone) return;
      gone = true;
      const t = a.currentTime, f = Math.max(0.01, Number(fade) || 0.05);
      g.gain.cancelScheduledValues(t);
      g.gain.setValueAtTime(Math.max(0.0001, g.gain.value), t);
      g.gain.exponentialRampToValueAtTime(0.0001, t + f);
      o.stop(t + f + 0.03);
    } };
  }
  // 📷 A shutter: two short clicks, brighter going sharper (the picture's density changed).
  shutter(step = 1) {
    this.noise(0.016, { volume: 0.05, from: step < 0 ? 1800 : 2800, to: step < 0 ? 900 : 1600 });
    this.noise(0.02, { volume: 0.04, at: 0.045, from: step < 0 ? 1200 : 3400, to: step < 0 ? 600 : 2000 });
  }
  noise(duration, { volume = 0.03, at = 0, from = 1800, to = 300 } = {}) {
    if (!this.ready) return;
    const slow = this.rate || 1;
    if (slow !== 1) { duration /= slow; at /= slow; from *= slow; to *= slow; }
    volume *= MASTER;
    const a = this.audio,
      t = a.currentTime + at;
    const buffer = a.createBuffer(1, Math.ceil(a.sampleRate * duration), a.sampleRate);
    const data = buffer.getChannelData(0);
    for (let i = 0; i < data.length; i++) data[i] = Math.random() * 2 - 1;
    const src = a.createBufferSource(),
      filter = a.createBiquadFilter(),
      g = a.createGain();
    src.buffer = buffer;
    filter.type = 'lowpass';
    filter.frequency.setValueAtTime(from, t);
    filter.frequency.exponentialRampToValueAtTime(to, t + duration);
    g.gain.setValueAtTime(volume, t);
    g.gain.exponentialRampToValueAtTime(0.0001, t + duration);
    src.connect(filter).connect(g).connect(a.destination);
    src.start(t);
  }

  // 🛗 The car in motion: a motor's hum and the wind in the shaft, both
  // rising with its speed (0 to 1). Asked every frame; nothing at 0.
  // 🚁 A drone's whir: four rotors as two pairs a little apart in pitch, a
  // buzz with a flutter in it. `near` is how close it is (1: it is yours, or
  // at your ear; 0: none in earshot); `work` how hard it is flying, 0 to 1.
  drone(near, work = 0) {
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
      hum.type = 'sine';
      hum.frequency.value = 86;
      humGain.gain.value = 0.03;
      hum.connect(humGain).connect(out);
      hum.start();
      // The blades' beat: a slow, soft tremble in the loudness.
      flutter.frequency.value = 11;
      depth.gain.value = 0;
      flutter.connect(depth).connect(out.gain);
      flutter.start();
      out.connect(a.destination);
      this.rotors = { out, band, soft, hum, depth };
    }
    const n = Math.max(0, Math.min(1, near)), w = Math.max(0, Math.min(1, work)), r = this.rotors;
    // Working harder it opens up (more of the air is heard) and its hum rises a little.
    r.band.frequency.setTargetAtTime(320 + 380 * w, t, 0.4);
    r.soft.frequency.setTargetAtTime(700 + 600 * w, t, 0.4);
    r.hum.frequency.setTargetAtTime(86 + 34 * w, t, 0.2);
    // (Barely there: a hush at a hover, a little more when it works. It was eight times this and filled the room.)
    r.out.gain.setTargetAtTime(n ? (0.006 + 0.008 * w) * n * n * MASTER : 0, t, 0.3);
    r.depth.gain.setTargetAtTime(n ? 0.0006 * n * n * MASTER : 0, t, 0.3);
  }
  // 🛞 The edge, heard (2026-11-29, @jeffrey: "a bit of a squeel from the player so we know when we are dangerously close to edge sonically"): a shoe's squeal, one held voice, silent until the feet are near a roof's edge and then higher, louder and more unsteady the nearer they are. `near` is 0 to 1; asked every frame, and it lets go by itself if it is not asked.
  edge(near = 0) {
    if (!this.ready || (!near && !this.edgeVoice)) return;
    const a = this.audio, t = a.currentTime;
    if (!this.edgeVoice) {
      const tone = a.createOscillator(), band = a.createBiquadFilter(), out = a.createGain(), shake = a.createOscillator(), depth = a.createGain();
      tone.type = 'sawtooth'; band.type = 'bandpass'; band.Q.value = 9; out.gain.value = 0;
      shake.frequency.value = 23; depth.gain.value = 0; shake.connect(depth).connect(tone.frequency);
      tone.connect(band).connect(out).connect(a.destination);
      tone.start(); shake.start();
      this.edgeVoice = { tone, band, out, shake, depth };
    }
    const v = this.edgeVoice, n = Math.max(0, Math.min(1, near)), f = 1500 + 1500 * n * n;
    v.tone.frequency.setTargetAtTime(f, t, 0.04); v.band.frequency.setTargetAtTime(f * 1.02, t, 0.04);
    v.shake.frequency.setTargetAtTime(17 + 26 * n, t, 0.05); v.depth.gain.setTargetAtTime(40 + 160 * n, t, 0.05);
    v.out.gain.cancelScheduledValues(t);
    v.out.gain.setTargetAtTime(0.02 * n * n * MASTER, t, 0.03);
    if (n) v.out.gain.setTargetAtTime(0, t + 0.15, 0.05);
  }
  // (`out`: where on a roof the feet are, 0 its middle and 1 its edge: a step is up to a major third higher the further out it falls, so the ear knows the ground it is on.)
  motion(travel = 0, turn = 0, onFoot = false, out = 0) {
    if (!this.ready) return;
    const active = travel > 0 || turn > 0;
    if (!active && !this.motionActive) return;
    this.motionActive = active;
    const a = this.audio, t = a.currentTime;
    if (onFoot && travel > 0) {
      if (this.lastStrideAt == null || t - this.lastStrideAt > 0.2) this.stride = 1;
      else this.stride += (t - this.lastStrideAt) * (1.15 + 2 * travel);
      this.lastStrideAt = t;
      if (this.stride >= 1) {
        this.stride %= 1;
        this.leftFoot = !this.leftFoot;
        const pitch = (this.leftFoot ? 184 : 165) * 2 ** ((4 * Math.max(0, Math.min(1, out))) / 12);
        this.voice(pitch, 0.105, { slide: 0.52, volume: 0.022 + 0.014 * travel });
        this.noise(0.055, { from: 1800 + 900 * travel, to: 420, volume: 0.012 + 0.008 * travel });
      }
    } else this.lastStrideAt = null;
    if (!this.motionVoices) {
      this.motionVoices = ['sine', 'triangle'].map(type => {
        const tone = a.createOscillator(), out = a.createGain();
        tone.type = type;
        out.gain.value = 0;
        tone.connect(out).connect(a.destination);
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
      band.type = 'bandpass';
      band.frequency.value = 500;
      band.Q.value = 0.7;
      out.gain.value = 0;
      src.connect(band).connect(out).connect(a.destination);
      src.start();
      this.lookAir = { band, out };
    }
    if (this.lookAir) {
      const gain = this.lookAir.out.gain;
      this.lookAir.band.frequency.setTargetAtTime(450 + 900 * turn, t, 0.05);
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
        motor.connect(band).connect(soft).connect(out).connect(a.destination);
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
  // 📉 Going down: as the picture comes apart (`gone`, 0 to 1) a tone falls
  // and breaks up into steps, under a rising hiss; at the end only a low hum.
  down(gone) {
    if (!this.ready) return;
    const a = this.audio, t = a.currentTime;
    if (!this.fall) {
      if (gone <= 0) return;
      const tone = a.createOscillator(), toneGain = a.createGain(), chop = a.createOscillator(), chopGain = a.createGain();
      tone.type = 'square';
      toneGain.gain.value = 0;
      chop.type = 'square';
      chop.frequency.value = 9;
      chopGain.gain.value = 0;
      chop.connect(chopGain).connect(toneGain.gain);
      tone.connect(toneGain).connect(a.destination);
      const buffer = a.createBuffer(1, a.sampleRate, a.sampleRate), data = buffer.getChannelData(0);
      // (Held samples: a hiss with its bits taken away.)
      for (let i = 0, held = 0; i < data.length; i++) { if (i % 6 === 0) held = Math.round((Math.random() * 2 - 1) * 4) / 4; data[i] = held; }
      const hiss = a.createBufferSource(), hissGain = a.createGain();
      hiss.buffer = buffer;
      hiss.loop = true;
      hissGain.gain.value = 0;
      hiss.connect(hissGain).connect(a.destination);
      tone.start(); chop.start(); hiss.start();
      this.fall = { tone, toneGain, chop, chopGain, hissGain };
    }
    const g = Math.max(0, Math.min(1, gone)), f = this.fall;
    f.tone.frequency.setTargetAtTime(g ? 660 * 2 ** (-3.5 * g) : 660, t, 0.05);
    f.chop.frequency.setTargetAtTime(6 + 30 * g, t, 0.1);
    f.toneGain.gain.setTargetAtTime(g ? (0.02 - 0.012 * g) * MASTER : 0, t, 0.08);
    f.chopGain.gain.setTargetAtTime(g ? 0.012 * g * MASTER : 0, t, 0.08);
    f.hissGain.gain.setTargetAtTime(g ? 0.03 * Math.sin(Math.PI * Math.min(1, g * 1.2)) * MASTER : 0, t, 0.1);
  }
  // 📶 A shoddy line (0 to 1): a crackle of held-sample hiss that comes in
  // gusts, thicker as the line gets worse; nothing on a good line.
  shoddy(bad) {
    if (!this.ready) return;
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
      src.connect(band).connect(gain).connect(a.destination);
      src.start();
      this.crackle = { gain, band };
    }
    const g = bad > 0.05 ? Math.min(1, bad) : 0, gust = g ? 0.4 + 0.6 * Math.random() : 0;
    this.crackle.gain.gain.setTargetAtTime(0.035 * g * gust * MASTER, t, 0.03);
    this.crackle.band.frequency.setTargetAtTime(3200 - 1800 * g, t, 0.1);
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
      hum.connect(low).connect(humGain).connect(a.destination);
      hum.start();
      const buffer = a.createBuffer(1, a.sampleRate * 2, a.sampleRate), data = buffer.getChannelData(0);
      for (let i = 0; i < data.length; i++) data[i] = Math.random() * 2 - 1;
      const wind = a.createBufferSource(), band = a.createBiquadFilter(), windGain = a.createGain();
      wind.buffer = buffer;
      wind.loop = true;
      band.type = 'bandpass';
      band.Q.value = 0.7;
      windGain.gain.value = 0;
      wind.connect(band).connect(windGain).connect(a.destination);
      wind.start();
      this.car = { hum, humGain, band, windGain };
    }
    const s = Math.max(0, Math.min(1, speed)), c = this.car;
    c.hum.frequency.setTargetAtTime(38 + 46 * s, t, 0.08);
    c.humGain.gain.setTargetAtTime(s ? (0.012 + 0.02 * s) * MASTER : 0, t, 0.12);
    c.band.frequency.setTargetAtTime(300 + 1500 * s, t, 0.1);
    c.windGain.gain.setTargetAtTime(0.05 * s * s * MASTER, t, 0.12);
  }

  // A chord of sines, each voice gliding from from × its pitch to its pitch,
  // a little detuned against its neighbours so the chord shimmers.
  chord(steps, { root = 196, duration = 1, from = 1, attack = 0.06, volume = 0.012, stagger = 0.03, at = 0 } = {}) {
    if (!this.ready) return;
    const a = this.audio;
    steps.forEach((step, i) => {
      const t = a.currentTime + at + i * stagger,
        f = root * 2 ** (step / 12) * 2 ** (((i % 2 ? 1 : -1) * 4) / 1200),
        o = a.createOscillator(),
        g = a.createGain();
      o.type = 'sine';
      o.frequency.setValueAtTime(f * from, t);
      o.frequency.exponentialRampToValueAtTime(f, t + duration * 0.55);
      g.gain.setValueAtTime(0.0001, t);
      g.gain.exponentialRampToValueAtTime(volume * MASTER, t + attack);
      g.gain.setValueAtTime(volume * MASTER, t + duration * 0.45);
      g.gain.exponentialRampToValueAtTime(0.0001, t + duration);
      o.connect(g).connect(a.destination);
      o.start(t);
      o.stop(t + duration + 0.02);
    });
  }
  // Into the room from the prompt: a wide chord sliding up into place as the
  // paper drops; back to the paper: the chord sinks and gathers (2026-11-08).
  enter() {
    this.chord([0, 7, 14, 16, 23], { duration: 1.5, from: 0.66, attack: 0.12, stagger: 0.045 });
  }
  exit() {
    this.chord([23, 16, 14, 7, 0], { root: 196, duration: 0.8, from: 1.5, attack: 0.03, stagger: 0.02, volume: 0.011 });
  }

  // Game.
  // 🌀 A drone warps home: a tone falling away, a breath of hiss, and one rising where it lands.
  warp() {
    this.voice(880, 0.3, { slide: 0.2, volume: 0.03, type: 'square' });
    this.noise(0.6, { volume: 0.025, from: 3200, to: 200 });
    this.voice(140, 0.3, { slide: 5, volume: 0.03, type: 'square', at: 0.35 });
  }
  // 🐇 The jump's hop, as it is pressed (2026-11-29, @jeffrey: "maybe we should have a jump hop"): a springy sine that leaps up a little over an octave and is gone in a sixth of a second, with a soft click of the push off. It was a square blip, near silent.
  jump() {
    if (!this.ready) return;
    const a = this.audio, t = a.currentTime + (this.lead || 0), o = a.createOscillator(), g = a.createGain(), f = 190 * (0.96 + Math.random() * 0.08);
    o.type = 'sine'; o.frequency.setValueAtTime(f, t); o.frequency.exponentialRampToValueAtTime(f * 2.7, t + 0.12);
    g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(0.08 * MASTER, t + 0.008); g.gain.exponentialRampToValueAtTime(0.0001, t + 0.17);
    o.connect(g).connect(a.destination); o.start(t); o.stop(t + 0.19);
    this.noise(0.03, { volume: 0.02, from: 2600, to: 900 });
  }
  // 🦶 Coming down from a jump or a drop: a low thud and a scuff, heavier the harder the landing (`hard`, 0 to 1).
  land(hard = 0) {
    this.voice(118, 0.11, { slide: 0.45, volume: 0.02 + 0.02 * hard });
    this.noise(0.07, { from: 900 + 700 * hard, to: 220, volume: 0.01 + 0.012 * hard });
  }
  launch() {
    this.voice(65, 0.12, { volume: 0.04 });
    this.noise(0.12, { volume: 0.02 });
  }
  // (null until smash-sfx.mjs has come and the page has made a sound)
  smash() {
    if (!Smash || this.audio?.state !== 'running') return null;
    return (this.smashed ||= new Smash.SmashSfx(this.audio, { output: (at, refDistance) => this.positionedOutput(at, refDistance), most: 20, perBlow: 4, master: 0.1 * MASTER }));
  }
  blast() {
    this.noise(0.35, { volume: 0.05, from: 2400, to: 120 });
    this.smash()?.blast({ kg: 0.4, metres: 8 }); // 💥 a rocket's charge, heard across the room
  }
  frag(mine) {
    if (mine) [0, 2, 4].forEach((s, i) => this.voice(note(s + 5), 0.18, { at: i * 0.06 }));
    else this.voice(110, 0.3, { slide: 0.5 });
  }

  // Items.
  // (`arp`: an SMG's round, counted from the trigger's pull: the pistol's crack a step further up a minor seventh, two octaves and down again, shorter and with less of a blast, so a held trigger plays a run.)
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
  // 🔥 A run of kills: as many notes as there are kills in it, going up a major chord and over, each a little louder, and a held one at the top.
  streak(n = 2) {
    const steps = [0, 4, 7, 12, 16, 19, 24], count = Math.min(steps.length, Math.max(2, n));
    for (let i = 0; i < count; i++) this.voice(330 * 2 ** (steps[i] / 12), i === count - 1 ? 0.42 : 0.1, { at: i * 0.07, volume: 0.05 + i * 0.008, type: i === count - 1 ? 'square' : 'triangle' });
  }
  // (`scatter`: a shotgun's: a bigger charge and a lower, longer report, with the slide worked after it.)
  // (`at`: the muzzle, for a shot that is not this page's own: its blast is heard from there.)
  // (The report itself is the charge's, by smash-sfx.mjs `report`: the shock, the jet behind it, the hollow of the space and its slaps. Over it only a little of the old chip voice, so the three guns still have their own notes; they were the whole of the sound and the blast a tick under them, until 2026-11-29.)
  // (`dyn`: how this page's own trigger was pulled, { speed, press }: the report's attack, level and tail go by it. smash-sfx.mjs shot.)
  shot(arp = null, scatter = false, at = null, dyn = null) {
    this.shotAt = this.audio?.currentTime; // 🌫️ (the bed bows out under it: ambient)
    const soft = dyn ? 0.45 + 0.55 * Math.max(0, Math.min(1, dyn.speed ?? 1)) : 1; // (the chip note over it is quieter for a slow pull too)
    if (scatter) {
      this.voice(120, 0.2, { slide: 0.3, volume: 0.02 * soft, type: 'square' });
      this.noise(0.16, { volume: 0.02, from: 2400, to: 200 });
      this.smash()?.shot({ grams: 7, metres: 1.5, level: 0.8, dyn }, at);
      this.noise(0.05, { volume: 0.02, from: 1800, to: 900, at: 0.34 }); this.noise(0.05, { volume: 0.024, from: 900, to: 2200, at: 0.46 }); // (back, and forward)
      return;
    }
    if (Number.isFinite(arp)) {
      const steps = [0, 3, 7, 10, 12, 15, 19, 22, 24, 22, 19, 15, 12, 10, 7, 3];
      const f = 450 * 2 ** (steps[arp % steps.length] / 12);
      this.voice(f, 0.085, { slide: 0.5, volume: 0.02 * soft, type: 'square' });
      this.voice(f * 2, 0.05, { volume: 0.006, type: 'triangle' });
      this.smash()?.shot({ grams: 1.1, metres: 1.5, level: 0.32, dyn }, at);
      return;
    }
    this.voice(420, 0.1, { slide: 0.25, volume: 0.014 * soft, type: 'square' });
    this.smash()?.shot({ grams: 2.6, metres: 1.5, level: 0.55, dyn }, at); // 🔫 the muzzle's own report
  }
  poke() {
    this.noise(0.14, { volume: 0.035, from: 800, to: 4000 });
  }
  toss() {
    this.noise(0.25, { volume: 0.025, from: 400, to: 2400 });
    this.voice(300, 0.2, { slide: 1.6, volume: 0.015 });
  }
  hit(mine) {
    this.voice(mine ? 120 : 180, 0.16, { slide: 0.6, volume: 0.05, type: 'square' });
    this.noise(0.1, { volume: 0.04, from: 1200, to: 200 });
  }
  // 🍄 A bop: a rubbery boing for the one who landed it, a flat thud under it.
  // Each bop of a chain rings a step higher.
  bop(mine, combo = 1) {
    this.voice((mine ? 330 : 220) * 2 ** (Math.min(12, combo - 1) / 12), 0.16, { slide: 1.9, volume: 0.05, type: 'square' });
    this.noise(0.06, { volume: 0.03, from: 300, to: 1800 });
  }
  // 🔗 A chain landing: its points counted in, a rising run as long as the chain.
  bank(combo = 1) {
    for (let i = 0; i < Math.min(6, combo + 1); i++) this.voice(note(i * 2 + 4), 0.07, { volume: 0.03, at: i * 0.045 });
  }
  pickup(mine) {
    if (!mine) return;
    this.voice(note(4), 0.07, { volume: 0.03 });
    this.voice(note(7), 0.1, { volume: 0.03, at: 0.05 });
  }
  // (`at`: where the round struck. There it is also the thing itself, by smash-sfx.mjs: a steel slug of nine millimetres meeting a concrete slab at the round's own speed, the slab knocking at its own modes and the click of so short a touch, heard from where it happened. The ping is the round singing off.)
  ricochet(up = 1, at = null) {
    // oskiewar's ricochet: a hat tick and a high sine ping.
    this.noise(0.03, { volume: at ? 0.018 : 0.03, from: 9000, to: 5000 });
    this.voice(1550 * up + Math.random() * 400, 0.05, { volume: at ? 0.012 : 0.02, type: 'sine' });
    if (at && Smash) this.smash()?.hit({ body: (this.slug ||= Smash.bodyOf({ material: 'steel', shape: 'block', size: [0.009, 0.009, 0.016], seed: 3 })),
      struck: (this.paving ||= Smash.bodyOf({ material: 'concrete', shape: 'plate', size: [0.6, 0.6, 0.05], thick: 0.05, seed: 5 })), on: 'concrete', speed: 32 }, at);
  }
  headshot() {
    this.voice(1200, 0.06, { volume: 0.04, type: 'square' });
    this.voice(600, 0.25, { slide: 0.5, volume: 0.04, at: 0.04 });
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
    const out = this.positionedOutput(at);
    // (Heard across a roof: it falls away with distance more gently than a held tone does. A drop's tick is not worth HRTF.)
    if (out !== a.destination) { out.refDistance = 4; out.rolloffFactor = 1; if (cheap) out.panningModel = 'equalpower'; }
    return out;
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
    src.start(t, Math.random() * 0.8); src.stop(t + seconds + 0.03);
  }
  // A thump: one oscillator that falls (or, a bubble, rises) from `from` to `to`.
  thump(out, t, seconds, from, to, volume, type = 'sine') {
    const a = this.audio, o = a.createOscillator(), g = a.createGain();
    o.type = type;
    o.frequency.setValueAtTime(from, t);
    o.frequency.exponentialRampToValueAtTime(Math.max(20, to), t + seconds);
    g.gain.setValueAtTime(0.0001, t);
    g.gain.exponentialRampToValueAtTime(Math.max(0.0002, volume * MASTER), t + 0.005);
    g.gain.exponentialRampToValueAtTime(0.0001, t + seconds);
    o.connect(g).connect(out);
    o.start(t); o.stop(t + seconds + 0.03);
  }
  // 💥 A body (or a head) comes apart: a low thump, a squelch over it (two bands of noise, shaken, falling), and two bubbles after. `size`: 1 a body, less a head.
  gibBurst(at, size = 1, { delay = 0, always = false } = {}) {
    if (!this.ready) return;
    const out = this.goreOut(at, 0.4 + delay, { always });
    if (!out) return;
    const t = this.audio.currentTime + delay, k = Math.sqrt(Math.max(0.2, size));
    this.thump(out, t, 0.24, 96 / k, 36, 0.13 * k);
    this.wet(out, t, 0.3, { type: 'lowpass', from: 1900, to: 190, q: 0.7, volume: 0.085 * k, wobble: 23 });
    this.wet(out, t + 0.012, 0.34, { from: 760, to: 230, q: 4, volume: 0.11 * k, wobble: 31 });
    this.thump(out, t + 0.06, 0.04, 230, 610, 0.03 * k);
    this.thump(out, t + 0.13, 0.05, 170, 480, 0.022 * k);
  }
  // 🥩 A piece meets a surface: a wet slap over a thud. Lower and longer the bigger the piece (`size`: a hand 0.5, a torso 1.6), louder and brighter the faster it came (`speed`, m/s), quieter each `bounce`.
  gibLand(at, { size = 1, speed = 5, bounce = 0 } = {}) {
    if (!this.ready) return;
    const k = Math.max(0.15, Math.min(1, speed / 10)) * 0.6 ** bounce;
    if (k < 0.04) return;
    const big = Math.sqrt(Math.max(0.1, size)), long = 0.05 + 0.035 * big, out = this.goreOut(at, long + 0.03);
    if (!out) return;
    const t = this.audio.currentTime, f = (175 / big) * (0.9 + Math.random() * 0.2);
    this.thump(out, t, long + 0.02, f, f * 0.45, 0.08 * k * big);
    this.wet(out, t, long, { type: 'lowpass', from: 900 + 1700 * k, to: 240, q: 0.8, volume: 0.06 * k * big });
    this.wet(out, t + 0.006, long * 0.8, { from: 1300, to: 520, q: 3.5, volume: 0.045 * k, wobble: 40 });
    // 🦴 …and the piece itself, as what it is made of: a small one is mostly bone and knocks, a big one is flesh and slaps
    this.smash()?.gib({ bone: size < 0.8, size: 0.16 * big, speed: speed * 0.6 ** bounce, on: 'concrete', seed: Math.round(size * 97) + 1 }, at);
  }
  // 🩸 Blood sprays: a short soft hiss, shaken (`strength` 0..1).
  bloodSpurt(at, strength = 1) {
    if (!this.ready || strength < 0.1) return;
    const out = this.goreOut(at, 0.2, { cheap: true });
    if (!out) return;
    this.wet(out, this.audio.currentTime, 0.19, { from: 3600 + Math.random() * 800, to: 1700, q: 1.2, volume: 0.03 * Math.min(1, strength), attack: 0.03, wobble: 13 });
  }
  // 💧 A drop lands: a tick, each a little different.
  bloodPatter(at, size = 1) {
    if (!this.ready) return;
    const out = this.goreOut(at, 0.045, { cheap: true });
    if (!out) return;
    this.wet(out, this.audio.currentTime, 0.035, { from: 2200 + Math.random() * 2000, to: 800, q: 5, volume: 0.028 * Math.min(1.4, size) });
  }
  // 🏙️ A body meets the street after the whole fall: a hard, heavy blow (a deep thump, a knock over it, a crack and a wide slam of noise), and the body comes apart on it.
  streetHit(at) {
    if (!this.ready) return;
    const out = this.goreOut(at, 0.6, { always: true }), t = this.audio.currentTime;
    this.thump(out, t, 0.55, 82, 24, 0.2);
    this.thump(out, t, 0.12, 170, 52, 0.12, 'triangle');
    this.wet(out, t, 0.022, { type: 'highpass', from: 2600, to: 1800, q: 0.7, volume: 0.09, attack: 0.001 });
    this.wet(out, t, 0.45, { type: 'lowpass', from: 4200, to: 80, q: 0.6, volume: 0.17 });
    this.gibBurst(at, 1.7, { delay: 0.035, always: true });
  }

  // Build ring.
  ringOpen() {
    this.voice(note(0), 0.08, { volume: 0.03 });
    this.voice(note(2), 0.12, { volume: 0.03, at: 0.05 });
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

// Objects that sing: each (tone ...) is an oscillator placed in the room,
// panned and attenuated from where you stand. Only the nearest few play.
export class SpatialTones {
  constructor(sfx, { voices = 8 } = {}) {
    this.sfx = sfx;
    this.max = voices;
    this.voices = new Map();
  }
  update(sources, listener, time, beat = 0) {
    const a = this.sfx.audio;
    if (!a || a.state !== 'running') return;
    if (!this.out) {
      this.out = a.createGain();
      this.out.gain.value = 0.5;
      this.out.connect(a.destination);
    }
    const L = a.listener,
      t = a.currentTime;
    // Every frame touches ~30 params. Skip what has not moved and clear what
    // was queued before, so automation timelines never pile up (WebKit keeps
    // them, and a long timeline costs on every frame) (2026-11-08).
    const glide = (param, value, k, eps) => {
      if (!param || Math.abs(param.value - value) < eps) return;
      param.cancelScheduledValues(t);
      param.setTargetAtTime(value, t, k);
    };
    const set = (param, value) => glide(param, value, 0.05, 0.01);
    // 🛡️ The ear's facing, made fit to be one: three numbers, of length one, and never within a few degrees of straight up or down (its level part is then the last heading it had).
    let fx = listener.fx, fy = listener.fy, fz = listener.fz;
    if (!(fx - fx === 0 && fy - fy === 0 && fz - fz === 0 && listener.x - listener.x === 0 && listener.y - listener.y === 0 && listener.z - listener.z === 0)) return;
    const level = Math.hypot(fx, fz), heading = level > 1e-3 ? [fx / level, fz / level] : this.heading || [0, -1];
    this.heading = heading;
    const tip = Math.max(-0.96, Math.min(0.96, fy / (Math.hypot(fx, fy, fz) || 1))), flat = Math.sqrt(1 - tip * tip);
    fx = heading[0] * flat; fy = tip; fz = heading[1] * flat;
    if (L.positionX) {
      set(L.positionX, listener.x);
      set(L.positionY, listener.y);
      set(L.positionZ, listener.z);
      // 🛡️ (The way the ear faces is set whole and at once, never slid to: each of its three numbers slid on its own, so in a quick turn the three passed through nothing at all, and looking straight down, as at a wrist, they lay along `up`. Either leaves the ear with no left and right, and WebKit's panner then puts out NaN, which silences the Mac's speaker for every app.)
      const put = (param, value) => { if (param && Math.abs(param.value - value) > 0.002) { param.cancelScheduledValues(t); param.setValueAtTime(value, t); } };
      put(L.forwardX, fx); put(L.forwardY, fy); put(L.forwardZ, fz);
      put(L.upX, 0); put(L.upY, 1); put(L.upZ, 0);
    } else {
      L.setPosition?.(listener.x, listener.y, listener.z);
      L.setOrientation?.(fx, fy, fz, 0, 1, 0);
    }
    const nearest = sources
      .map((s) => ({ ...s, d: Math.hypot(s.x - listener.x, s.y - listener.y, s.z - listener.z) }))
      .filter((s) => s.d < 45)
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
        if (v) v.osc.stop(t + 0.05);
        const osc = a.createOscillator(),
          gain = a.createGain(),
          pan = a.createPanner();
        osc.type = s.wave;
        pan.panningModel = 'HRTF';
        pan.distanceModel = 'inverse';
        pan.refDistance = 2;
        pan.maxDistance = 45;
        pan.rolloffFactor = 1.3;
        gain.gain.value = 0;
        osc.connect(gain).connect(pan).connect(this.out);
        osc.start();
        v = { osc, gain, pan, wave: s.wave };
        this.voices.set(s.key, v);
      }
      // Square and saw are loud for their amplitude; even them out.
      const level = s.gain(time, beat) * (s.wave === 'sine' || s.wave === 'triangle' ? 0.25 : 0.1);
      // Short time constants so strikes and steps land crisply on the beat.
      glide(v.gain.gain, level, 0.008, 0.0005);
      glide(v.osc.frequency, Math.max(20, Math.min(4000, s.frequency(time, beat))), 0.004, 0.25);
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
