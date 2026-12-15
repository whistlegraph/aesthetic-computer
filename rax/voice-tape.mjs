// 🎙️ The recording of a spoken ask (2026-12-14, @jeffrey: "keep audio too", "we should put our audio on
// spaces"). While /voice is on, the last KEEP_S seconds the microphone heard are held here, in memory only,
// as 16 kHz mono. When "aesel" is heard the place is marked (LEAD_S earlier, as the name is recognised a
// moment after it is said); at the pause what was heard since is taken as a WAV for the room to keep
// (ask-audio.mjs). Nothing else is kept or sent.
import { meterStep } from './mic-meter.mjs';

export const RATE = 16000, KEEP_S = 40, LEAD_S = 1;
const METER_WINDOW = RATE * 0.04; // (the meter's 40 ms)

// 16-bit PCM mono WAV of `samples` (floats, -1 to 1).
export function encodeWav(samples, rate = RATE) {
  const out = new DataView(new ArrayBuffer(44 + samples.length * 2));
  const word = (at, s) => { for (let i = 0; i < s.length; i++) out.setUint8(at + i, s.charCodeAt(i)); };
  word(0, 'RIFF'); out.setUint32(4, 36 + samples.length * 2, true); word(8, 'WAVE');
  word(12, 'fmt '); out.setUint32(16, 16, true); out.setUint16(20, 1, true); out.setUint16(22, 1, true);
  out.setUint32(24, rate, true); out.setUint32(28, rate * 2, true); out.setUint16(32, 2, true); out.setUint16(34, 16, true);
  word(36, 'data'); out.setUint32(40, samples.length * 2, true);
  for (let i = 0; i < samples.length; i++) {
    const v = Number.isFinite(samples[i]) ? Math.max(-1, Math.min(1, samples[i])) : 0;
    out.setInt16(44 + i * 2, v < 0 ? v * 0x8000 : v * 0x7fff, true);
  }
  return new Uint8Array(out.buffer);
}

export class VoiceTape {
  // stream: () → a microphone stream already open (the Mac app's meter), else one is asked for.
  constructor({ stream = () => null } = {}) {
    this.stream = stream;
    this.ring = new Float32Array(RATE * KEEP_S);
    this.written = 0; // (samples ever written: the ring holds the last ring.length of them)
    this.from = null;
    this.step = 0;
    this.session = null;
    this.meter = { ceiling: -30, level: 0, power: 0, count: 0 }; // (the level, from the samples the tape keeps anyway)
  }

  // Samples at the context's rate in, kept at RATE (each kept sample the mean of those it stands for).
  write(input, rate) {
    const ratio = rate / RATE;
    for (const v of input) {
      this.sum = (this.sum || 0) + v; this.count = (this.count || 0) + 1;
      if ((this.step += 1) < ratio) continue;
      this.step -= ratio;
      const kept = this.ring[this.written++ % this.ring.length] = this.sum / this.count;
      this.sum = this.count = 0;
      const m = this.meter;
      m.power += kept * kept;
      if (++m.count >= METER_WINDOW) { meterStep(m, m.power / m.count); m.power = m.count = 0; }
    }
  }

  // The mic's level, 0–8 on the meter's scale (mic-meter.mjs), or null while the tape is shut.
  get level() { return this.session?.context ? this.meter.level : null; }

  mark() { this.from = Math.max(0, this.written - LEAD_S * RATE, this.written - this.ring.length); }

  // What was heard since the mark, as a WAV, or null (no mark, or under half a second).
  take() {
    const from = this.from === null ? null : Math.max(this.from, this.written - this.ring.length);
    this.from = null;
    if (from === null || this.written - from < RATE / 2) return null;
    const samples = new Float32Array(this.written - from);
    for (let i = 0; i < samples.length; i++) samples[i] = this.ring[(from + i) % this.ring.length];
    return { wav: encodeWav(samples), seconds: samples.length / RATE };
  }

  async open() {
    if (this.session) return;
    const session = this.session = {};
    try {
      const shared = this.stream();
      const stream = shared || await navigator.mediaDevices.getUserMedia({ audio: true });
      if (this.session !== session) { if (!shared) for (const t of stream.getTracks()) t.stop(); return; }
      const context = new AudioContext(), source = context.createMediaStreamSource(stream);
      const node = context.createScriptProcessor(4096, 1, 1), mute = context.createGain();
      mute.gain.value = 0;
      node.onaudioprocess = (e) => {
        if (this.session === session) this.write(e.inputBuffer.getChannelData(0), context.sampleRate);
      };
      source.connect(node).connect(mute).connect(context.destination);
      Object.assign(session, { own: !shared && stream, context, source, node });
      if (context.state !== 'running') await context.resume().catch(() => {});
    } catch { if (this.session === session) this.session = null; } // (no microphone: the ask goes without its recording)
  }

  close() {
    const s = this.session;
    this.session = null;
    this.from = null;
    this.ring.fill(0);
    this.written = this.step = this.sum = this.count = 0;
    this.meter = { ceiling: -30, level: 0, power: 0, count: 0 };
    s?.source?.disconnect();
    s?.node?.disconnect();
    if (s?.context) void s.context.close().catch(() => {});
    for (const t of s?.own?.getTracks?.() || []) t.stop();
  }
}
