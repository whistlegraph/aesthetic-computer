import { sliceScore, renderSlice } from "./synth-slices.mjs";
// Prepare one loop away from the display thread. The visible player owns playback.
self.onmessage = ({data: {id, duration, style, width}}) => {
  const sampleRate = 48000;
  const sampleCount = Math.floor(duration * sampleRate);
  const pcm = new Int16Array(sampleCount);
  const TAU = Math.PI * 2;
  const BEAT = 0.5; // 120 BPM
  const BAR = BEAT * 4;
  const cueHz = { pip: 375, tok: 750, ting: 1500 }[style];
  // Roots quantized to 0.5Hz — whole cycles per 2s bar: ~E2 C2 G2 D2.
  const bassRoots = [82.5, 65.5, 98, 73.5];
  // Plucks quantized to 4Hz — whole cycles per quarter-beat note.
  const pent = [328, 392, 440, 492, 588];
  let bassPhase = 0;
  let melPhase = 0;
  let ph1 = 0; // Generic per-style phase accumulators
  let ph2 = 0;
  let ph3 = 0;
  let sineF = 164; // Sineline's gliding frequency (~E3 start)
  let acidF = 82; // Acid line's sliding frequency (~E2 start)
  let acidPh = 0; // Acid oscillator phase
  let arpPh = 0; // Arp oscillator phase
  let bellPh1 = 0; // Bell partial phases
  let bellPh2 = 0;
  let bellPh3 = 0;
  let bellLastHit = -10; // Time of the most recent bell strike
  let bellPrevStep = -1;
  const q05 = (f) => Math.round(f * 2) / 2; // Quantize to 0.5Hz — whole cycles per loop
  // 🥁 "break" style: one bar of 16th-note breakbeat, repeated —
  // scratch material with hard transients on a funk grid.
  const STEP = BEAT / 4; // 16ths at 120 BPM
  const BREAK_KICK = [1, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 1, 0];
  const BREAK_SNARE = [0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 1, 0, 0, 1];
  const BREAK_HAT = [1, 0, 1, 0, 1, 0, 1, 1, 1, 0, 1, 0, 1, 1, 0, 1];
  if (Object.hasOwn(sliceScore, style)) {
    renderSlice(sliceScore[style], pcm, sampleRate);
  } else for (let s = 0; s < sampleCount; s++) {
    const tt = s / sampleRate;
    const pos = tt / duration;
    const inBeat = tt % BEAT;
    const beatIdx = Math.floor(tt / BEAT) % 4;
    const nz = Math.sin(s * 12.9898) * 43758.5453;
    const noise = nz - Math.floor(nz) - 0.5;
    let v = 0;

    if (cueHz) {
      // The quiet pilot identifies a cut even between beat accents.
      const accent = beatIdx === 0 ? 0.55 : 0.28;
      v = (0.085 + accent * Math.exp(-inBeat * 32)) * Math.sin(TAU * cueHz * tt);
    } else if (style === "break") {
      const step16 = Math.floor(tt / STEP) % 16;
      const inStep = tt % STEP;
      if (BREAK_KICK[step16]) {
        v +=
          Math.sin(TAU * (50 + 130 * Math.exp(-inStep * 30)) * inStep) *
          Math.exp(-inStep * 16) * 0.75;
      }
      if (BREAK_SNARE[step16]) {
        v += noise * Math.exp(-inStep * 40) * 0.55; // Crack
        v += Math.sin(TAU * 190 * inStep) * Math.exp(-inStep * 30) * 0.3; // Body
      }
      if (BREAK_HAT[step16]) {
        v += noise * Math.exp(-inStep * 220) * 0.3;
      }
    } else if (style === "house") {
      // 🏠 Four-on-the-floor: kick every beat, clap on 2 & 4, open
      // hats and a 55Hz bass stab on the offbeats.
      const step8 = Math.floor(tt / (BEAT / 2)) % 8;
      const inHalf = tt % (BEAT / 2);
      v +=
        Math.sin(TAU * (48 + 110 * Math.exp(-inBeat * 28)) * inBeat) *
        Math.exp(-inBeat * 15) * 0.7;
      if (beatIdx === 1 || beatIdx === 3) {
        v += noise * Math.exp(-inBeat * 30) * 0.4; // Clap
      }
      ph1 += (TAU * 55) / sampleRate; // A1 — whole cycles per bar
      if (step8 % 2 === 1) {
        v += noise * Math.exp(-inHalf * 25) * 0.26; // Open hat
        v +=
          (Math.sin(ph1) + Math.sin(ph1 * 2) * 0.4) *
          Math.exp(-inHalf * 12) * 0.42; // Bass stab
      }
    } else if (style === "acid") {
      // 🧪 Acid line: a 303-ish 16-step bassline — pent-derived low
      // notes with slides, octave jumps, and accented steps whose
      // "filter" opens (more harmonics, brighter). One continuous-
      // phase oscillator; the squelch is all envelope + harmonics.
      const step16 = Math.floor(tt / STEP) % 16;
      const inStep = tt % STEP;
      // Pattern: pent index (0-4), +10 = octave up, -1 = rest.
      const ACID = [0, 0, 12, 0, 3, -1, 0, 13, 0, 10, 3, 0, 14, 0, 1, -1];
      const ACCENT = [1, 0, 1, 0, 0, 0, 1, 0, 0, 1, 0, 0, 1, 0, 0, 0];
      const a = ACID[step16];
      if (a >= 0) {
        const idx = a % 10;
        const oct = a >= 10 ? 2 : 1;
        const target = q05((pent[idx] / 4) * oct);
        acidF += (target - acidF) * 0.0015; // The 303 slide
        acidPh += (TAU * acidF) / sampleRate;
        const acc = ACCENT[step16];
        const env = Math.exp(-inStep * (acc ? 7 : 12));
        const bright = acc ? 1 : 0.35; // Accent opens the filter
        const edge = Math.min(1, tt / 0.01, (duration - tt) / 0.01);
        v +=
          (Math.sin(acidPh) +
            Math.sin(acidPh * 2) * 0.5 * bright +
            Math.sin(acidPh * 3) * 0.33 * bright) *
          env * (acc ? 0.5 : 0.36) * edge;
      }
    } else if (style === "arp") {
      // ✨ Arp: plucky 16th-note arpeggio bouncing up an octave and
      // back — the sparkling top line. Chord root walks per bar.
      const step16 = Math.floor(tt / STEP) % 16;
      const inStep = tt % STEP;
      const bar = Math.floor(tt / BAR) % 4;
      const SHAPE = [0, 2, 4, 12, 14, 12, 4, 2]; // Up-and-over
      const s = SHAPE[step16 % 8];
      const idx = (s % 10) + bar; // Root walks with the bars
      const oct = s >= 10 ? 2 : 1;
      const f = q05(pent[idx % pent.length] * oct);
      arpPh += (TAU * f) / sampleRate;
      const att = Math.min(1, inStep / 0.003);
      const env = Math.exp(-inStep * 20) * att;
      const edge = Math.min(1, tt / 0.01, (duration - tt) / 0.01);
      v += Math.sin(arpPh) * env * 0.42 * edge;
      v += Math.sin(arpPh * 2) * env * env * 0.12 * edge; // Sparkle
    } else if (style === "bell") {
      // 🔔 Bells: sparse gamelan-ish strikes with inharmonic-leaning
      // partials (each quantized to whole cycles), long rings damped
      // by the next strike. Mid-register color for the band.
      const HALFB = BEAT / 2;
      const step = Math.floor(tt / HALFB) % 16;
      const BELLHITS = [0, 3, 6, 10, 13]; // Lilting strike pattern
      if (step !== bellPrevStep) {
        bellPrevStep = step;
        if (BELLHITS.includes(step)) bellLastHit = Math.floor(tt / HALFB) * HALFB;
      }
      const hitNo = Math.floor(tt / HALFB); // For note choice stability
      const noteIdx = (Math.floor(hitNo / 3) * 2 + hitNo) % pent.length;
      const f = pent[noteIdx]; // Already 4Hz-quantized
      bellPh1 += (TAU * q05(f)) / sampleRate;
      bellPh2 += (TAU * q05(f * 2.756)) / sampleRate;
      bellPh3 += (TAU * q05(f * 5.404)) / sampleRate;
      const since = tt - bellLastHit;
      if (since >= 0 && since < 2) {
        const ring = Math.exp(-since * 2.4);
        const edge = Math.min(1, tt / 0.01, (duration - tt) / 0.01);
        v +=
          (Math.sin(bellPh1) * 0.4 +
            Math.sin(bellPh2) * 0.22 * Math.exp(-since * 4) +
            Math.sin(bellPh3) * 0.1 * Math.exp(-since * 7)) *
          ring * edge;
        v += noise * Math.exp(-since * 90) * 0.08; // Mallet tick
      }
    } else if (
      style === "kick" ||
      style === "hat" ||
      style === "snare"
    ) {
      // 🥁 Isolated stems of the break kit — one instrument per
      // tape. For stem-testing a band: scrub ONE voice while its
      // siblings hold the grid, and the ear knows exactly whose
      // hands moved.
      const step16 = Math.floor(tt / STEP) % 16;
      const inStep = tt % STEP;
      if (style === "kick" && BREAK_KICK[step16]) {
        v +=
          Math.sin(TAU * (50 + 130 * Math.exp(-inStep * 30)) * inStep) *
          Math.exp(-inStep * 16) * 0.85;
      }
      if (style === "snare" && BREAK_SNARE[step16]) {
        v += noise * Math.exp(-inStep * 40) * 0.6; // Crack
        v += Math.sin(TAU * 190 * inStep) * Math.exp(-inStep * 30) * 0.35; // Body
      }
      if (style === "hat" && BREAK_HAT[step16]) {
        v += noise * Math.exp(-inStep * 220) * 0.5;
      }
    } else if (style === "sine") {
      // 〰️ Sineline, plucked: one continuous-phase sine walking a
      // 16-step half-beat melody in a lower register, struck with a
      // percussive envelope + a tiny thock — a bass-y kalimba line
      // rather than a drone. Rests and octave dips give it motion.
      // Amplitude makes the pluck; the phase never breaks, and all
      // pitches stay 0.5Hz-quantized, so the seam is still perfect.
      const HALF = BEAT / 2;
      const step = Math.floor(tt / HALF) % 16;
      const inStep = tt % HALF;
      // Pent indices; negative = rest, 10+ = same note an octave down.
      const MELODY = [0, 2, 4, 12, 3, 0, -1, 1, 4, 2, 10, 2, 1, -1, 3, 0];
      const m = MELODY[step];
      const rest = m < 0;
      const idx = rest ? 0 : m % 10;
      const octDown = m >= 10;
      const target = (pent[idx] / 2) * (octDown ? 0.5 : 1);
      sineF += (target - sineF) * 0.002; // Fast settle — pluck pitch
      ph1 += (TAU * sineF) / sampleRate;
      ph2 += (TAU * sineF) / 2 / sampleRate;
      const sineEdge = Math.min(1, tt / 0.015, (duration - tt) / 0.015);
      if (!rest) {
        const att = Math.min(1, inStep / 0.004); // 4ms bite
        const env = Math.exp(-inStep * 7) * att;
        v += Math.sin(ph1) * 0.5 * env * sineEdge;
        v += Math.sin(ph2) * 0.2 * Math.exp(-inStep * 4) * att * sineEdge; // Sub body
        v += noise * Math.exp(-inStep * 160) * 0.1; // Thock
      }
    } else if (style === "dub") {
      // 🌫️ Halftime dub: deep kicks on 1 & 3, rim on 3, a sub line
      // per half-bar, and offbeat skank chords.
      const inHalfBar = tt % (BAR / 2);
      if (beatIdx === 0 || beatIdx === 2) {
        v +=
          Math.sin(TAU * (38 + 90 * Math.exp(-inBeat * 18)) * inBeat) *
          Math.exp(-inBeat * 9) * 0.75;
      }
      if (beatIdx === 2) {
        v += noise * Math.exp(-inBeat * 12) * 0.14; // Airy tail
        v += Math.sin(TAU * 620 * inBeat) * Math.exp(-inBeat * 45) * 0.22; // Rim
      }
      const half = Math.floor(tt / (BAR / 2)) % 2;
      ph1 += (TAU * (half ? 41.5 : 55)) / sampleRate; // A1 ↔ ~E1 sub
      v += Math.sin(ph1) * Math.exp(-inHalfBar * 1.2) * 0.42;
      ph2 += (TAU * 220) / sampleRate; // Skank chord: A3 + ~C4
      ph3 += (TAU * 261.5) / sampleRate;
      const off = (tt + BEAT / 2) % BEAT;
      if (off < 0.12 && (beatIdx === 1 || beatIdx === 3)) {
        v += (Math.sin(ph2) + Math.sin(ph3)) * Math.exp(-off * 30) * 0.16;
      }
    } else {
      // Kick: a 120→45Hz chirp with a fast decay.
      v +=
        Math.sin(TAU * (45 + 120 * Math.exp(-inBeat * 26)) * inBeat) *
        Math.exp(-inBeat * 18) * 0.6;

      // Hat: a short burst of deterministic pseudo-noise on the offbeat.
      const inOff = (tt + BEAT / 2) % BEAT;
      if (inOff < 0.03) {
        const n = Math.sin(s * 12.9898) * 43758.5453;
        v += (n - Math.floor(n) - 0.5) * Math.exp(-inOff * 160) * 0.35;
      }

      // Bass: one root per bar, pulsed per beat.
      const bar = Math.floor(tt / BAR) % bassRoots.length;
      bassPhase += (TAU * bassRoots[bar]) / sampleRate;
      v +=
        (Math.sin(bassPhase) + Math.sin(bassPhase * 2) * 0.3) *
        Math.exp(-inBeat * 4) * 0.25;

      // Melody: a pentatonic pluck every half beat, stepped deterministically.
      const noteIdx = Math.floor(tt / (BEAT / 2));
      const inNote = tt % (BEAT / 2);
      const mf = pent[(noteIdx * 3 + Math.floor(noteIdx / 5)) % pent.length];
      melPhase += (TAU * mf) / sampleRate;
      v += Math.sin(melPhase) * Math.exp(-inNote * 9) * 0.22;
    }

    // (The 220→880Hz position-sweep diagnostic is gone — the tapes
    // are musical material now; position lives in the visuals.)
    pcm[s] = Math.tanh(v) * 32767; // Soft-clip the mix.
  }

  // Min/max waveform envelope per ruler pixel, so the frames can
  // draw the actual soundtrack scrolling by.
  const pxPerSec = width / 2; // One tape-second spans half a frame-width
  const waveCols = Math.ceil(duration * pxPerSec);
  const waveMin = new Float32Array(waveCols);
  const waveMax = new Float32Array(waveCols);
  const waveZc = new Float32Array(waveCols); // Per-column brightness (zero-cross rate)
  const samplesPerCol = sampleCount / waveCols;
  for (let c = 0; c < waveCols; c++) {
    let lo = 1;
    let hi = -1;
    let zc = 0;
    let prevS = 0;
    const colStart = Math.floor(c * samplesPerCol);
    const colEnd = Math.min(sampleCount, Math.ceil((c + 1) * samplesPerCol));
    for (let s = colStart; s < colEnd; s += 4) {
      const vv = pcm[s] / 32767;
      if (vv * prevS < 0) zc++;
      prevS = vv;
      if (vv < lo) lo = vv;
      if (vv > hi) hi = vv;
    }
    waveMin[c] = lo;
    waveMax[c] = hi;
    // Normalized zero-cross rate (0..1-ish): bassy ≈ 0, hissy ≈ 1.
    waveZc[c] = Math.min(1, zc / Math.max(1, (colEnd - colStart) / 4) * 6);
  }

  self.postMessage({id, part:sliceScore[style]?.part, figure:sliceScore[style]?.figure,baked:sliceScore[style]?.baked, pcm,waveMin,waveMax,waveZc}, [pcm.buffer,waveMin.buffer,waveMax.buffer,waveZc.buffer]);
};
