// A spare 120 BPM bell pattern. No microphone, chat or desktop capture.
export function soundtrack() {
  const rate = 48000,
    beat = rate / 2;
  const pcm = new Int16Array(beat * 64);
  function note(at, midi, level, decay) {
    const step = (Math.PI * 2 * 440 * 2 ** ((midi - 69) / 12)) / rate;
    for (let i = 0; i < rate * decay * 7; i++) {
      const t = i / rate,
        phase = i * step;
      const amp = level * Math.min(t * 75, 1) * Math.exp(-t / decay);
      const tone =
        Math.sin(phase + 0.6 * Math.exp(-9 * t) * Math.sin(phase * 2.01)) +
        0.14 * Math.sin(phase * 3);
      pcm[(at * beat + i) % pcm.length] += Math.round(amp * tone * 32767);
    }
  }
  for (let bar = 0; bar < 16; bar++) {
    const start = bar * 4;
    note(start, [45, 41, 48, 43, 45, 41, 38, 43][bar % 8], 0.114, 0.52);
    const keys = [
      [72, 76, 79],
      [69, 72, 76],
      [67, 71, 74],
      [62, 69, 71],
    ][bar % 4];
    note(start + 0.5, keys[bar % 3], 0.071, 0.31);
    if (bar % 4 !== 3) note(start + 2, keys[(bar + 1) % 3], 0.056, 0.36);
    if (bar % 2) note(start + 3.5, keys[2] + 12, 0.031, 0.21);
  }
  return Buffer.from(pcm.buffer);
}
