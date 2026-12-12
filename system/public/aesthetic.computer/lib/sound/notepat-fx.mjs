// Notepat speaker effects. Each instance owns the history for one stereo bus.
export class NotepatGlitch {
  holdCounter = 0;
  heldLeft = 0;
  heldRight = 0;
  process(left, right, holdSamplesBase, glitchCrush, glitchJitter, glitchMix) {
    if (this.holdCounter <= 0) {
      const jitter = glitchJitter ? (Math.random() - 0.5) * glitchJitter * 0.6 : 0;
      const rateSwing = (Math.random() * 0.3 - 0.15) * (0.4 + glitchJitter); // gentle wobble
      const holdSamples = Math.max(
        1,
        Math.floor(holdSamplesBase * (1 + jitter + rateSwing)),
      );
      this.holdCounter = holdSamples;
      // Occasionally refresh the held sample for a soft flutter
      if (Math.random() < 0.08 + glitchJitter * 0.15) {
        this.heldLeft = left;
        this.heldRight = right;
      }
    }
    this.holdCounter -= 1;

    const crushLevels = 2 ** Math.max(4, glitchCrush);
    const crushedLeft = Math.round(this.heldLeft * crushLevels) / crushLevels;
    const crushedRight = Math.round(this.heldRight * crushLevels) / crushLevels;

    // Mild flutter only; avoid crunchy skips
    const skipChance = 0.001 + glitchJitter * 0.01;
    const skipMix = Math.random() < skipChance ? 0.2 : 0;
    const wetMix = glitchMix * (0.15 + Math.random() * 0.25);

    left = left * (1 - wetMix) + crushedLeft * wetMix;
    right = right * (1 - wetMix) + crushedRight * wetMix;
    left *= 1 - skipMix;
    right *= 1 - skipMix;
    this.left = left;
    this.right = right;
  }
}

export class Reverb {
  constructor(sampleRate, delayTime, feedback, mix) {
    this.sampleRate = sampleRate;
    this.delayTime = delayTime;
    this.feedback = feedback;
    this.mix = mix;

    // Multiple delay taps for big hall reverb sound
    this.tapDelays = [
      Math.floor(delayTime * 0.23 * sampleRate),  // ~28ms - first reflection
      Math.floor(delayTime * 0.41 * sampleRate),  // ~49ms - early reflection
      Math.floor(delayTime * 0.67 * sampleRate),  // ~80ms - early reflection
      Math.floor(delayTime * sampleRate),          // ~120ms - main delay
      Math.floor(delayTime * 1.43 * sampleRate),  // ~172ms - late reflection
      Math.floor(delayTime * 1.97 * sampleRate),  // ~236ms - reverb tail
      Math.floor(delayTime * 2.71 * sampleRate),  // ~325ms - long tail
      Math.floor(delayTime * 3.47 * sampleRate),  // ~416ms - very long tail
    ];

    // Tap gains (decreasing for natural decay, but still loud)
    this.tapGains = [0.9, 0.8, 0.7, 0.6, 0.5, 0.4, 0.3, 0.2];

    // Create delay buffers for each tap
    const maxDelay = Math.max(...this.tapDelays);
    this.delayBuffer = new Float32Array(maxDelay + 1);
    this.bufferIndex = 0;
    this.bufferSize = maxDelay + 1;
  }

  processSample(inputSample) {
    // Sum contributions from all delay taps
    let wetSample = 0;
    for (let i = 0; i < this.tapDelays.length; i++) {
      const readIndex = (this.bufferIndex - this.tapDelays[i] + this.bufferSize) % this.bufferSize;
      wetSample += this.delayBuffer[readIndex] * this.tapGains[i];
    }

    // Normalize wet signal
    wetSample *= 0.25;

    // ADDITIVE mix: keep dry at full volume, ADD wet reverb on top
    // mix controls how much reverb is added (0 = no reverb, 1 = full reverb added)
    let outputSample = inputSample + wetSample * this.mix;

    // Soft limiter to prevent clipping/peaking
    // Using tanh-style soft clip for musical compression
    if (outputSample > 0.95) {
      outputSample = 0.95 + 0.05 * Math.tanh((outputSample - 0.95) * 10);
    } else if (outputSample < -0.95) {
      outputSample = -0.95 + 0.05 * Math.tanh((outputSample + 0.95) * 10);
    }

    // Write input + feedback to buffer (more feedback = longer decay)
    this.delayBuffer[this.bufferIndex] = inputSample + wetSample * this.feedback;

    // Advance buffer index
    this.bufferIndex = (this.bufferIndex + 1) % this.bufferSize;

    return outputSample;
  }
}
