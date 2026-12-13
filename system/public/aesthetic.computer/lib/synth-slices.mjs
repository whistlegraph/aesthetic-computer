// One second per tape: two beats at 120 BPM. Each pair completes a bar.
// A zero rests the lead for a sixteenth; consecutive notes retrigger the chop.
export const sliceScore = {
  // Six half-bars per lane. The downbeat lives in the kit, the harmony in the keys.
  thud: {part:"kit", bass:38, drums:0},
  rim:  {part:"kit", bass:38, drums:1},
  dust: {part:"kit", bass:38, drums:2},
  tick: {part:"kit", bass:38, drums:4},
  drag: {part:"kit", bass:38, drums:5},
  roll: {part:"kit", bass:38, drums:3},
  reed: {part:"keys", bass:38, notes:[0, 74, 0, 77, 0, 81, 0, 79]},
  pool: {part:"keys", bass:43, notes:[79, 0, 0, 77, 0, 74, 0, 0]},
  iris: {part:"keys", bass:34, notes:[0, 77, 0, 81, 0, 84, 81, 0]},
  mist: {part:"keys", bass:41, notes:[0, 72, 0, 77, 0, 0, 81, 0]},
  rune: {part:"keys", bass:43, notes:[79, 0, 82, 0, 0, 77, 74, 0]},
  veil: {part:"keys", bass:36, notes:[79, 0, 76, 0, 72, 0, 0, 0]},
  nick: {bass: 38, notes: [74, 0, 0, 77, 0, 81, 79, 0], drums: 0},
  skip: {bass: 38, notes: [0, 77, 74, 0, 72, 0, 69, 72], drums: 1},
  glow: {bass: 43, notes: [79, 0, 82, 0, 0, 81, 79, 77], drums: 2},
  curl: {bass: 43, notes: [74, 77, 0, 0, 72, 0, 74, 0], drums: 3},
  snap: {bass: 34, notes: [77, 0, 81, 84, 0, 81, 0, 77], drums: 0},
  slip: {bass: 34, notes: [0, 74, 77, 0, 82, 81, 77, 0], drums: 3},
  dusk: {bass: 36, notes: [72, 0, 0, 79, 0, 76, 74, 0], drums: 2},
  turn: {bass: 36, notes: [67, 0, 72, 74, 76, 0, 79, 81], drums: 1},
  lift: {bass: 43, notes: [82, 0, 81, 79, 0, 86, 0, 82], drums: 0},
  chop: {bass: 41, notes: [81, 81, 0, 77, 79, 77, 74, 0], drums: 3},
  hush: {bass: 45, notes: [76, 0, 0, 0, 73, 0, 76, 0], drums: 2},
  flip: {bass: 45, notes: [81, 0, 79, 76, 0, 73, 69, 73], drums: 1},
};

const kicks = [0b01001001, 0b00100001, 0b01000001, 0b10000101, 0b00010001, 0b10100001];
const snares = [0b00010000, 0b10010000, 0b00010000, 0b01010000, 0b01000100, 0b11010000];
const tau = 2 * Math.PI;
const hz = note => 440 * 2 ** ((note - 69) / 12);

export function renderSlice(slice, pcm, rate) {
  const bassHz = hz(slice.bass);
  const swung = n => (n + (n % 2) * 0.09) * rate / 8;
  for (let offset = 0, step = 0; offset < pcm.length; step++) {
    const index = step % 8;
    const end = Math.min(pcm.length, Math.round(swung(step + 1)));
    const length = (end - offset) / rate;
    const note = slice.notes?.[index] || 0;
    const freq = hz(note);
    const kick = kicks[slice.drums] & (1 << index);
    const snare = snares[slice.drums] & (1 << index);
    let noiseState = 43 + 17 * slice.bass + index, lastNoise = 0;
    for (let i = offset; i < end; i++) {
      const t = (i - offset) / rate;
      const attack = Math.min(1, t / 0.002);
      const release = Math.min(1, (length - t) / 0.009);
      noiseState = (Math.imul(noiseState, 1664525) + 1013904223) >>> 0;
      const noise = noiseState / 2147483648 - 1;
      const bright = (noise - lastNoise) * 0.5;
      lastNoise = noise;
      const phase = tau * freq * t;
      // A bright, pitched attack closes into a softer vowel on each chop.
      const lead = note ? 0.44 * Math.exp(-t * 12) *
        Math.sin(phase + (0.6 + 2.3 * Math.exp(-t * 32)) * Math.sin(phase * 2)) : 0;
      const bass = (index % 2 ? 0.09 : 0.31) * Math.exp(-t * 11) * Math.sin(tau * bassHz * i / rate);
      const thump = kick ? 0.78 * Math.exp(-t * 28) *
        Math.sin(tau * (49 * t + 2.3 * (1 - Math.exp(-t * 60)))) : 0;
      const clap = snare ? (index === 4 ? 0.6 : 0.26) * Math.exp(-t * 34) *
        (bright + 0.5 * Math.sin(tau * 183 * t)) : 0;
      const hat = (index % 2 ? 0.17 : 0.08) * bright * Math.exp(-t * (index === 6 ? 28 : 110));
      const signal = slice.part === "kit" ? thump + clap + hat :
        slice.part === "keys" ? lead + bass : lead + bass + thump + clap + hat;
      pcm[i] = Math.tanh(signal * attack * release) * 32767;
    }
    offset = end;
  }
}
