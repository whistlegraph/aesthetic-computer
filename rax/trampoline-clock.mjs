// All stamps here use the browser's monotonic time origin. Only room ticks cross the wire.
import {HZ} from './world.mjs';
export class MatClock {
  constructor() { this.reset(); }
  reset() { this.anchor = null; this.samples = []; this.hz = HZ; this.lastEcho = -Infinity; }
  tick(ms) { return this.anchor === null ? null : this.anchor + ms*this.hz/1000; }
  hear(tick, at, rtt, hz, echo=false) {
    if (!Number.isFinite(tick) || !Number.isFinite(at) || !(hz>0)) return;
    if (hz!==this.hz) this.reset();
    this.hz=hz;
    const trip=Math.max(0,Math.min(500,rtt || 0));
    // Tick is the most recently completed server step. Add the midpoint of
    // its 16.7ms quantization interval at the estimated instant of the sample.
    const offset=tick+.5-(at-trip/2)*hz/1000;
    if (this.anchor===null || Math.abs(offset-this.anchor)>12) {
      this.anchor=offset; this.samples=[]; this.lastEcho=-Infinity;
    }
    if (echo) {
      this.samples.push({trip,offset}); if(this.samples.length>5) this.samples.shift();
      const best=this.samples.reduce((a,b)=>a.trip<b.trip?a:b);
      this.anchor+=(best.offset-this.anchor)*.55;
      this.lastEcho=at;
    } else if(at-this.lastEcho>2500) this.anchor+=(offset-this.anchor)*.16;
  }
}

// Keep the sung number clear underneath a growing, increasingly ragged choir.
// The extra voices enter on a fifth, an octave and a fourth. Their timing and
// vibrato vary by count so even the top two notes of a long run keep changing.
export function bounceChoir(samples, rate, count) {
  const heat = Math.min(1, (count - 1) / 15);
  const out = new Float32Array(samples.length);
  const drive = 1 + 4 * heat;
  for (let i = 0; i < samples.length; i++) {
    const x = samples[i];
    out[i] = x * (1 - .55 * heat) + .38 * heat * Math.tanh(x * drive);
  }
  for (const [entry, semitones, gain] of [[2, 7, .32], [5, 12, .25], [9, 5, .2]]) {
    if (count < entry) continue;
    const strength = Math.min(1, (count - entry + 1) / 8);
    const delay = Math.round(rate * (.012 * entry + .004 * ((count * entry) % 5)));
    const ratio = 2 ** (semitones / 12);
    const wobble = 2 * Math.PI * (5 + (count + entry) % 9) / rate;
    let pos = 0;
    for (let i = delay; i < out.length && pos < samples.length - 1; i++) {
      const j = Math.floor(pos);
      const x = samples[j] + (samples[j + 1] - samples[j]) * (pos - j);
      out[i] += gain * strength * x;
      pos += ratio * (1 + .085 * heat * Math.sin(i * wobble));
    }
  }
  for (let i = 0; i < out.length; i++) out[i] = Math.max(-1, Math.min(1, out[i]));
  return out;
}

// Wrap only this queued take. The bank's shared clips also serve flip counts.
// Follow both asynchronous versions so the plain fallback still works.
export function bounceClip(call, key, clip, sfx) {
  const n = call?.count;
  if (call?.game !== 'bounce' || call.kind !== 'count' || !Number.isInteger(n) || n < 2 || n > 999 || key !== 'n-' + n) return clip;
  let source, mixed;
  function render(buffer) {
    if (!buffer || !sfx.audio?.createBuffer) return buffer;
    if (buffer === source) return mixed;
    mixed = sfx.audio.createBuffer(buffer.numberOfChannels, buffer.length, buffer.sampleRate);
    for (let c = 0; c < buffer.numberOfChannels; c++) {
      mixed.getChannelData(c).set(bounceChoir(buffer.getChannelData(c), buffer.sampleRate, n));
    }
    source = buffer;
    return mixed;
  }
  return {
    get buffer() { return render(clip.buffer); },
    get decoded() { return render(clip.decoded); },
    get failed() { return clip.failed; },
    get decoding() { return clip.decoding; },
    get ready() { return clip.ready; },
  };
}

// Each listener controls the mat's voice independently. Its separate queue
// lets the switch stop a run without interrupting tricks elsewhere.
export function trampolineSpeaker(voice, enabled = true, listener = () => null) {
  let main = null, alphabet = null;
  const onMat = p => p?.trampolineBeat || p?.trampoline;
  // Keep a separate source for each grille so two riders in the same
  // room can be heard from their own mats. Both obey the same switch.
  function grille(mat) {
    if (!mat) return null;
    const at = { x: mat.x, y: mat.height + (mat.flush ? .01 : .32), z: mat.z - mat.half - (mat.ring ?? .22) / 2 };
    function source() {
      if (!mat.flush) return at;
      const ear = listener();
      if (!Number.isFinite(ear?.x) || !Number.isFinite(ear?.z)) return at;
      const dx = ear.x - mat.x, dz = ear.z - mat.z;
      // Blend across the centre so a crossing cannot flip the pan in one frame.
      const scale = (mat.half + mat.ring/2) / Math.max(1.2, Math.hypot(dx,dz));
      return { x:mat.x + dx*scale, y:at.y, z:mat.z + dz*scale };
    }
    function near(p) {
      if (onMat(p)) return true;
      if (mat.flush) {
        const r = Math.hypot(p.x - mat.x, p.z - mat.z);
        return Math.hypot(r - mat.half - mat.ring/2, p.y - at.y) < 3;
      }
      return Math.hypot(p.x - at.x, p.y - at.y, p.z - at.z) < 3;
    }
    return { mat, at, source, near };
  }
  return {
    get enabled() { return enabled; },
    get at() { return main?.at ?? null; },
    setMat(next, second = null) {
      if (next === (main?.mat ?? null) && second === (alphabet?.mat ?? null)) return;
      voice.clear();
      main = grille(next);
      alphabet = grille(second);
    },
    near(p) {
      return !!(p?.alive && (main?.near(p) || alphabet?.near(p)));
    },
    toggle() {
      enabled = !enabled;
      if (!enabled) voice.clear();
    },
    hear(call, now, body) {
      // A bounce run can end after its rider has already left the bed.
      if (call.game !== 'bounce' && call.game !== 'alphabet' && !onMat(body)) return false;
      const bed = call.game === 'alphabet' || (call.game !== 'bounce' && body?.trampolineBeat?.letters != null) ? alphabet : main;
      if (enabled && bed) voice.hear(call, now, bed.source);
      return true;
    },
    bounce(now, rider, side, rate) {
      if (!enabled || !(main || alphabet)) return;
      const bed = rider?.trampolineBeat?.letters != null ? alphabet : main;
      voice.bounce(now, bed ? rider : null, side, rate, bed?.source, bed?.mat.release);
    },
    frame(now) { if (enabled && (main || alphabet)) voice.frame(now); },
  };
}

// Sound each stroke of the bed once, including when snapshots repeat.
export function soundMat(previous, contact, beat, sfx) {
  const phase = contact && beat?.phase === 'compress' ? 'load' : beat?.phase === 'rise' ? 'rebound' : null;
  if (phase && phase !== previous && sfx.ready) {
    if (phase === 'load') sfx.matLoad(contact.impact);
    else sfx.matRebound(beat.launch, beat.load || 0);
  }
  return phase;
}
