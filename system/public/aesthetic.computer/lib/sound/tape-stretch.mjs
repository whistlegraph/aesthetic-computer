// Waveform-similarity overlap-add for a looping mono tape. The transport
// chooses where each grain begins; pitch chooses how fast it reads the PCM.
function sample(data, position) {
  let i = Math.floor(position);
  const fraction = position - i, length = data.length;
  if (i < 0 || i >= length) i = ((i % length) + length) % length;
  return data[i] + fraction * (data[i + 1 === length ? 0 : i + 1] - data[i]);
}

function score(data, head, previous, step, spacing, offset) {
  let dot = 0, energy = 1e-10;
  for (let k = 0; k < 16; k++) {
    const delta = k * spacing * step;
    const incoming = sample(data, head + offset + delta);
    dot += sample(data, previous + delta) * incoming;
    energy += incoming * incoming;
  }
  return dot / Math.sqrt(energy) - Math.abs(offset) * 1e-7;
}

export class TapeStretch {
  constructor(outputHz, sourceHz) {
    this.ratio = sourceHz / outputHz;
    this.hop = Math.max(1, Math.round(outputHz * 0.018));
    this.radius = Math.max(1, Math.round(sourceHz * 0.009));
    this.window = Float32Array.from({length:this.hop}, (_, i) =>
      0.5 - 0.5 * Math.cos(Math.PI * i / this.hop));
    this.reset();
  }

  reset() { this.active = false; }

  align(data, head, previous, step) {
    // Match the incoming grain to the tail already playing. Bound this search
    // independently of buffer length and allocate nothing on the render thread.
    const stride = Math.max(1, Math.floor(this.radius / 48));
    const spacing = this.hop / 24;
    let best = head, bestScore = -Infinity;

    for (let n = -this.radius; n <= this.radius; n += stride) {
      const s = score(data, head, previous, step, spacing, n);
      if (s > bestScore) { bestScore = s; best = head + n; }
    }
    const coarse = best - head;
    for (let n = coarse - stride + 1; n < coarse + stride; n++) {
      const s = score(data, head, previous, step, spacing, n);
      if (s > bestScore) { bestScore = s; best = head + n; }
    }
    return best;
  }

  read(data, head, speed, pitch) {
    const step = (speed < 0 ? -1 : 1) * this.ratio * pitch;
    const direct = speed === step;
    const gain = Math.min(1, Math.abs(speed) / (0.035 * this.ratio));
    if (!this.active) {
      if (direct || speed === 0) return speed === 0 ? 0 : sample(data, head) * gain;
      this.old = this.young = head;
      this.active = true;
      this.age = 0;
      this.settling = false;
    }
    if (this.age === this.hop) {
      if (this.settling && direct) {
        this.reset();
        return sample(data, head) * gain;
      }
      this.age = 0;
      this.old = this.young;
      this.young = direct ? head : this.align(data, head, this.old, step);
      this.settling = direct;
    }
    if (!direct) this.settling = false;
    const a = sample(data, this.old), b = sample(data, this.young);
    const blend = this.window[this.age++];
    this.old += step;
    this.young += step;
    // A held platter fades to silence as its velocity approaches zero.
    return (a + (b - a) * blend) * gain;
  }
}
