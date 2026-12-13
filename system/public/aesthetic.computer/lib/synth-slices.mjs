import {quartetScore,quartetSolos} from "./quartet-score.mjs";
import {duetScore,singDuet} from "./duet-score.mjs";
import {cityScore,renderCityBreak} from "./city-score.mjs";
import {ferryScore} from "./ferry-score.mjs";
import {birdChoir, renderBirdHats} from "./bird-choir.mjs";
import {groundGlass, renderGroundDrums} from "./ground-glass.mjs";

// One second per tape: two beats at 120 BPM. Each pair completes a bar.
// A zero rests the lead for a sixteenth; consecutive notes retrigger the chop.
export const sliceScore = {
  ...groundGlass,
  ...birdChoir,
  ...ferryScore,
  ...cityScore,
  ...duetScore,
  ...quartetScore,
  ...quartetSolos,
  drummer: {...groundGlass.heel, figure:"drummer"},
  // Answer *p6b6's four-second A–D–E figure. Leave its attacks open,
  // bring the low D in late, then walk F–E into the next A.
  latch: {bars:2, part:"bass", notes:[
    0,0,45,-1, 0,0,38,-1, 0,40,-1,0, 0,0,45,0,
    0,0,38,-1, 0,41,-1,0, 0,0,38,-1, 0,40,-1,0,
  ]},
  // *fap8 strikes C, E, G one second apart. This bass answers on the
  // offbeats and changes inversion on the second trip through the bells.
  pegs: {bars:3, part:"bass", notes:[
    0,0,36,-1, 0,0,43,0, 0,0,40,-1, 0,0,47,0,
    0,0,43,-1, 0,0,38,0, 0,0,48,-1, 0,0,43,0,
    0,0,40,-1, 0,0,36,0, 0,0,43,-1, 0,0,0,0,
  ]},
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
  // Night Relay. -1 carries the preceding note across a subdivision.
  lark: {part:"top", notes:[81,-1,77,74,0,77,81,-1]},
  wisp: {part:"top", notes:[0,81,84,-1,81,0,77,0]},
  fizz: {part:"top", notes:[74,77,81,0,84,-1,81,0]},
  peal: {part:"top", notes:[86,-1,-1,0,84,81,0,77]},
  kite: {part:"top", notes:[0,77,79,-1,81,0,79,77]},
  hymn: {part:"top", notes:[81,-1,0,77,74,-1,-1,0]},
  haze: {part:"top", notes:[84,0,81,79,77,-1,0,74]},
  roost: {part:"top", notes:[77,0,81,77,74,-1,-1,0]},
  silt: {part:"bass", notes:[38,-1,-1,0,38,0,45,0]},
  loam: {part:"bass", notes:[38,0,41,0,43,-1,45,0]},
  mote: {part:"bass", notes:[34,-1,0,41,34,0,36,-1]},
  rill: {part:"bass", notes:[36,0,43,0,45,0,38,-1]},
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

// The three paper players reuse these scores. A figure travels with its own audio.
for (const [name, source, figure] of [
  ["pinion","lark","bells"], ["feather","kite","bells"], ["crest","hymn","bells"],
  ["pluck","latch","bassist"], ["amble","pegs","bassist"], ["stride","root","bassist"],
]) sliceScore[name] = {...sliceScore[source], figure};

export const pitchedStepTime = step => (step + (step % 2 !== 0 ? .09 : 0)) / 8;

export function scoreStepTime(score,step) {
  if (score.stepRate || score.percussion) return step/(score.stepRate || 8);
  return pitchedStepTime(step);
}

const kicks = [0b01001001, 0b00100001, 0b01000001, 0b10000101, 0b00010001, 0b10100001];
const snares = [0b00010000, 0b10010000, 0b00010000, 0b01010000, 0b01000100, 0b11010000];
const tau = 2 * Math.PI;
const hz = note => 440 * 2 ** ((note - 69) / 12);

function renderPitchedLine(slice, pcm, rate) {
  const low = slice.part === "bass";
  const swung = n => Math.round(scoreStepTime(slice,n) * rate);
  for (let step = 0, offset = 0; offset < pcm.length;) {
    const note = slice.notes[step % slice.notes.length];
    let next = step + 1;
    while (next - step < slice.notes.length && slice.notes[next % slice.notes.length] === -1) next++;
    const end = Math.min(pcm.length, swung(next));
    if (note > 0) {
      const omega = tau * hz(note);
      for (let i = offset; i < end; i++) {
        const t = (i - offset) / rate, phase = omega * t;
        const gate = Math.min(1, t / 0.003, (end - i) / (rate * 0.014));
        // Bird syllables slide into the written pitch, settling into a
        // sustained vowel. Phase is continuous throughout a tied note.
        let tone;
        if (slice.timbre==="reese") {
          const bite=.8+.65*Math.cos(tau*(t*3+step/16));
          const lower=Math.sin(phase*.995+bite*Math.sin(phase*2));
          const upper=Math.sin(phase*1.005+bite*Math.sin(phase*2.01));
          tone=.67*Math.sin(phase)+.36*(lower+upper)+.12*Math.sin(3*phase);
        } else if (slice.timbre==="stab") {
          tone=.53*Math.exp(-t*9)*Math.sin(phase+2.1*Math.exp(-t*19)*Math.sin(phase*2))
            + .19*Math.exp(-t*6)*Math.sin(phase*1.5);
        } else if (slice.timbre==="engine") {
          // A half-frequency pedal holds underneath the audible paddle harmonics.
          tone=(.72*Math.sin(phase*.5)+.46*Math.sin(phase)+.13*Math.sin(2*phase))
            * (.68+.32*Math.exp(-t*5));
        } else if (slice.timbre==="bronze") {
          tone=.43*Math.exp(-t*5)*(Math.sin(phase)+.43*Math.sin(2.71*phase)*Math.exp(-t*7));
        } else if (slice.timbre==="reedhorn") {
          const swell=Math.min(1,t*9);
          tone=swell*.30*(Math.sin(phase)+.39*Math.sin(3*phase)+.15*Math.sin(5*phase));
        } else if (slice.voice) {
          const v=slice.voice;
          const sung=phase + omega*(.015/v)*(1-Math.exp(-t*20)) + .18*Math.sin(tau*(5+v)*t);
          tone=(Math.sin(sung)+(.36/v)*Math.sin(2*sung)+.12*Math.sin(3*sung)) *
            (.30 + .22*Math.exp(-t*11)) * Math.min(1,t*65);
        } else tone = low
          ? 0.64 * Math.exp(-t * 3.2) * (Math.sin(phase) + 0.3 * Math.sin(2 * phase) * Math.exp(-t * 9))
          : 0.45 * Math.exp(-t * 5.5) * Math.sin(phase + 1.8 * Math.exp(-t * 21) * Math.sin(2 * phase));
        pcm[i] = Math.tanh(tone) * gate * 32767;
      }
    }
    step = next;
    offset = end;
  }
}

export function renderSlice(slice, pcm, rate) {
  if (slice.timbre==="singer") return singDuet(slice,pcm,rate);
  if (slice.timbre==="breakkit") return renderCityBreak(slice,pcm,rate);
  if (slice.hatBird) return renderBirdHats(slice,pcm,rate,pitchedStepTime);
  if (slice.percussion) return renderGroundDrums(slice.percussion, pcm, rate);
  if (slice.part === "top" || slice.part === "bass") return renderPitchedLine(slice, pcm, rate);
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
