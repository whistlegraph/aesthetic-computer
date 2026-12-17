// A quiet, telephone-band harmony for typed speech. Like the recorded Rax
// calls, it uses G and a sixteenth-note grid at 120 BPM. No time stretching:
// each note borrows nearby pulses from the same word, under the original.
const periods = [55, 59, 62, 67, 64, 62, 59, 62].map(m => 1 / (440 * 2 ** ((m - 69) / 12)));

export function voxArp(samples, rate, midi, mix = .58) {
  const period = midi == null ? null : 1 / (440 * 2 ** ((midi - 69) / 12));
  if (!(rate >= 8000 && rate <= 192000) || samples.length < rate * .02) return samples;
  const n = samples.length, band = new Float32Array(n);
  const low = 1 - Math.exp(-2 * Math.PI * 310 / rate);
  const high = 1 - Math.exp(-2 * Math.PI * 3400 / rate);
  let bass = 0, treble = 0;
  for (let i = 0; i < n; i++) {
    bass += low * (samples[i] - bass);
    treble += high * (samples[i] - bass - treble);
    band[i] = treble;
  }

  // Align each grain to a positive crest. Fade between adjacent grains
  // over exactly one output period, even across a change of note.
  const radius = Math.round(rate * .006);
  function crest(at) {
    let best = at;
    for (let i = Math.max(0, at - radius), end = Math.min(n, at + radius); i < end; i++)
      if (band[i] > band[best]) best = i;
    return best;
  }
  let cursor = 0, a = crest(0), dc = 0;
  const dcCut = 1 - Math.exp(-2 * Math.PI * 90 / rate);
  for (let start = 0; start < n;) {
    cursor += rate * (period ?? periods[Math.floor(start * 8 / rate) % periods.length]);
    const end = Math.round(cursor), b = end < n ? crest(end) : n;
    for (let i = start; i < end && i < n; i++) {
      const t = (i - start) / (end - start), fade = t * t * (3 - 2 * t);
      const left = a + i - start, right = b + i - end;
      const harmony = (left < n ? band[left] * (1 - fade) : 0) + (right >= 0 ? band[right] * fade : 0);
      // Aligning positive crests biases the waveform. Remove that offset
      // and leave headroom for the broadcast mixer's voice gain.
      dc += dcCut * (harmony - dc);
      const y = .84 * samples[i] + .16 * band[i] + mix * (harmony - dc);
      samples[i] = Math.abs(y) < .75 ? y : Math.sign(y) * (.75 + .14 * Math.tanh((Math.abs(y) - .75) / .14));
    }
    start = end;
    a = b;
  }
  return samples;
}
